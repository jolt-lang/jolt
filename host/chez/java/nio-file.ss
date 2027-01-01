;; nio-file.ss — java.nio.file shim, part 1: the Path value + Paths / Path / of
;; construction, FileSystems path construction and glob/regex matching, and the
;; File<->Path bridge. babashka.fs is built entirely on java.nio.file, so this
;; is the substrate it runs on.
;;
;; A Path is a jhost tagged "nio-path" whose state is (filesystem . path-string),
;; normalized as the JDK's path parsers do at construction: runs of separators
;; collapse and a trailing one is dropped, and on Windows it is held with "/" and
;; rendered with "\" (java/io.ss jolt-path-normalize, path-native). Like
;; java.nio.file, a Path is just a name until an operation touches disk —
;; resolution against the working directory happens in toAbsolutePath / the Files
;; layer, not at construction.
;;
;; Loaded from rt.ss after java/io.ss (needs make-jfile / jfile? / jfile-abs).

;; Files' member alists, collected in REVERSE and flattened once at the bottom.
;; Eleven chunks are appended over the file; growing the accumulation with
;; (append files-accum chunk) copied everything gathered so far each time. The
;; flush restores source order, which matters: the dedup below is last-wins.
(define files-accum-chunks '())

;; ---- path string algebra ----------------------------------------------------
;; A Path is a name, and a name has a ROOT: a prefix that is not a segment and
;; must be reproduced verbatim. POSIX has one ("/"); Windows has "C:/" (drive),
;; "//srv/sh/" (UNC), "/" (rooted on the process's current drive) and "C:"
;; (rooted on that drive's current directory). This file assumed the POSIX shape
;; everywhere — the root was one leading "/" and nothing else — so on Windows a
;; drive path was a RELATIVE path whose first segment happened to be "C:".
;; (fs/absolute? "C:/Windows/System32") answered false, getRoot answered nil,
;; getParent walked off the drive letter and normalize could fold a path above
;; its own root (jolt-lang/jolt#1074).
;;
;; java/io.ss already owns this split for getCanonicalPath — path-root,
;; path-segments and path-rebuild, with the platform a parameter so
;; win-path-test.ss can pin the Windows rows from a Linux runner — so the Path
;; shim asks IT rather than keeping a second, POSIX-only answer. Two hand-kept
;; copies is how java.io and java.nio.file start disagreeing about a path, which
;; is the same reason the access(2) predicate there is one function for all six
;; of its callers.
(define (nio-windows?) (eq? (sa-os-family) 'windows))

;; isAbsolute is NOT "has a root". On Windows "\x" is rooted on whichever drive
;; the process is on and "C:x" on that drive's current directory; the JVM calls
;; neither absolute, because neither names a file by itself. getRoot answers for
;; both, which is why the two questions stay separate here.
(define (npath-absolute-for? windows? s) (jfile-path-absolute-for? windows? s))

(define (npath-root-for windows? s) (path-root windows? s))

(define (npath-segs-for windows? s) (path-segments windows? s))

;; path-rebuild answers "." for a rootless path with no segments, which is what
;; a canonical path wants; java.nio.file's empty path is "".
(define (npath-rebuild root segs)
  (if (and (null? segs) (string=? root "")) "" (path-rebuild root segs)))
;; The same over a path parsed by java/io.ss's path-parse, which is how the
;; getters below read a root and its segments from one scan rather than three.
(define (npath-render pp segs) (npath-rebuild (ppath-root pp) segs))

;; java.nio.file normalize: drop ".", resolve ".." against the preceding
;; segment. A ".." that reaches past a ROOT is dropped — a rooted path stays
;; rooted — while one that reaches past a relative path survives, because
;; "../x" is a real name. (io.ss's fold-dot-segments drops it either way, which
;; is right for a canonical path, since a canonical path is always rooted.)
(define (npath-fold-dots rooted? segs)
  (let loop ((ss segs) (stack '()))
    (if (null? ss)
        (reverse stack)
        (let ((seg (car ss)))
          (cond
            ((string=? seg ".") (loop (cdr ss) stack))
            ((string=? seg "..")
             (cond
               ((and (pair? stack) (not (string=? (car stack) "..")))
                (loop (cdr ss) (cdr stack)))
               (rooted? (loop (cdr ss) stack))
               (else (loop (cdr ss) (cons ".." stack)))))
            (else (loop (cdr ss) (cons seg stack))))))))

(define (npath-normalize-for windows? s)
  (let ((pp (path-parse windows? s)))
    (npath-render pp (npath-fold-dots (ppath-rooted? pp) (ppath-segs pp)))))

;; Paths.get(first, more...) — join with the separator, no normalization. The
;; varargs `more` arrives as a jolt String[] (from into-array); spread it.
(define (npath-spread-args args)
  (cond ((null? args) '())
        ;; Paths/get's usual shape: one varargs array, most often empty
        ((and (null? (cdr args)) (jolt-array? (car args))) (ja->list (car args)))
        (else (apply append (map (lambda (x) (if (jolt-array? x) (ja->list x) (list x))) args)))))
;; A joined path keeps the separator the left side is already spelled with
;; (java/io.ss path-join-sep), so a native "C:\\Users\\x" gains "\\" and everything
;; else gains "/"; a separator the caller already wrote — either kind, on
;; Windows — is not doubled.
(define (npath-join-for windows? parts)
  (if (and (pair? parts) (null? (cdr parts)))
      (car parts)                       ; one part is itself, as the fold answers
      (npath-join-parts windows? parts)))
(define (npath-join-parts windows? parts)
  (fold-left (lambda (acc p)
               (cond ((string=? p "") acc)
                     ((string=? acc "") p)
                     ((path-sep-for? windows? (string-ref acc (- (string-length acc) 1)))
                      (string-append acc p))
                     (else (string-append acc (path-join-sep windows? acc) p))))
             "" parts))
(define (npath-get first . more)
  (if (and (null? more) (uri-jhost? first))
      (nio-uri-path first)
      (npath-get-strings first more)))
;; The URI the default filesystem goes by, "file:///"
;; (UnixFileSystemProvider.checkUri).
(define (nio-check-file-system-uri uri)
  (define (check ok? msg) (unless ok? (throw-jvm 'IllegalArgumentException msg)))
  (define (absent? field) (jolt-nil? (uri-field uri field)))
  (let ((scheme (uri-field uri 'scheme)) (path (uri-field uri 'path)))
    (check (and (string? scheme) (string-ci=? scheme "file")) "URI does not match this provider")
    (check (absent? 'authority) "Authority component present")
    (check (string? path) "Path component is undefined")
    (check (string=? path "/") "Path component should be '/'")
    (check (absent? 'query) "Query component present")
    (check (absent? 'fragment) "Fragment component present")))
;; Path.of(URI): the provider installed for the URI's scheme answers it, as
;; FileSystemProvider.getPath(URI) does on the JDK; "file" is the host's own.
(define (nio-uri-path uri)
  (let* ((scheme (uri-field uri 'scheme))
         (provider (and (string? scheme) (nio-scheme-provider scheme))))
    (if provider
        ((nio-provider-uri->path provider) uri)
        (make-nio-path (npath-join-for (nio-windows?) (list (nio-uri->path uri)))))))
(define (npath-get-strings first more)
  (npath-get-strings-on default-nio-filesystem first more))
(define (npath-get-strings-on fs first more)
  (make-nio-path-on fs (npath-join-for (nio-fs-windows? fs)
                                       (cons (npath-string-of first)
                                             (map npath-string-of (npath-spread-args more))))))

;; Path.resolve(other): an absolute other replaces this; else concatenate.
;; A Windows other that is ROOTED but not absolute ("\b") is neither: it names
;; the current drive, so the JVM resolves it against THIS path's root — "C:/a"
;; resolve "\b" is "C:/b", not "C:/a/\b".
(define (npath-resolve-for windows? a b)
  (cond
    ((string=? b "") a)
    ((npath-absolute-for? windows? b) b)
    (else
     ;; b's root, read once and kept. This asked "is b rooted", which rendered
     ;; the root and dropped it, and the rooted branch below then read b again.
     ;; b is NOT split into segments here: the branch taken by almost every
     ;; caller concatenates and never needs them.
     (let ((broot (npath-root-for windows? b)))
       (cond
         ((not (string=? broot ""))
          (let ((aroot (npath-root-for windows? a)))
            (if (string=? aroot "")
                b
                (npath-rebuild aroot (npath-segs-for windows? b)))))
         ((string=? a "") b)
         ((path-sep-for? windows? (string-ref a (- (string-length a) 1))) (string-append a b))
         (else (string-append a (path-join-sep windows? a) b)))))))
(define (npath-same-provider! self other)
  (unless (nio-path? other)
    (throw-jvm 'ClassCastException "argument is not java.nio.file.Path"))
  (unless (eq? (nio-path-filesystem self) (nio-path-filesystem other))
    (throw-jvm 'ProviderMismatchException "paths belong to different filesystems")))
(define (npath-resolve self other)
  (when (nio-path? other) (npath-same-provider! self other))
  (let ((windows? (nio-path-windows? self)) (other (npath-string-of other)))
    ;; here, so that the refusal names OTHER and not the path it would have made
    (when (string-has-char? other #\nul) (npath-refuse-nul windows? other))
    (npath-like self (npath-resolve-for windows? (nio-path-str self) other))))

;; Path.relativize(other): the path from self to other. The JVM demands both be
;; rooted the same way and throws IllegalArgumentException otherwise; this
;; answers a best-effort path instead, as it always has — callers here (glob and
;; walk in babashka.fs) pass two paths from the same walk.
(define (npath-relativize-for windows? a b)
  (let loop ((x (npath-segs-for windows? a)) (y (npath-segs-for windows? b)))
    (if (and (pair? x) (pair? y) (string=? (car x) (car y)))
        (loop (cdr x) (cdr y))
        (npath-rebuild "" (append (map (lambda (_) "..") x) y)))))
(define (npath-relativize self other)
  (npath-same-provider! self other)
  (npath-like self (npath-relativize-for (nio-path-windows? self)
                                         (nio-path-str self) (npath-string-of other))))

;; The parent of the last segment under a root is the ROOT ("C:/a" -> "C:/"),
;; and a root has no parent. This answered "/" for every rooted path, so on
;; Windows the parent of "C:/a" was "/" — a directory on another drive.
(define (npath-parent-for windows? s)
  (let* ((pp (path-parse windows? s)) (segs (ppath-segs pp)))
    (cond
      ((null? segs) jolt-nil)
      ((null? (cdr segs)) (if (ppath-rooted? pp) (ppath-root pp) jolt-nil))
      (else (npath-render pp (reverse (cdr (reverse segs))))))))
(define (npath-parent-on fs s)
  (let ((r (npath-parent-for (nio-fs-windows? fs) s)))
    (if (string? r) (make-nio-path-on fs r) r)))

;; A path's names, its root left out. The empty path has one name, which is empty;
;; a root alone has none.
(define (npath-names self)
  (let ((s (nio-path-str self)))
    (if (string=? s "") '("") (npath-segs-for (nio-path-windows? self) s))))
;; The last name. The default filesystem's empty path is its own; an empty path in a
;; zip, like a root, has none.
(define (npath-file-name-on fs s)
  (let ((segs (npath-segs-for (nio-fs-windows? fs) s)))
    (cond ((pair? segs) (make-nio-path-on fs (car (reverse segs))))
          ((and (string=? s "") (eq? fs default-nio-filesystem)) (make-nio-path-on fs ""))
          (else jolt-nil))))
(define (npath-file-name s) (npath-file-name-on default-nio-filesystem s))

;; ---- the Path jhost ---------------------------------------------------------
;; Paths.get("a//b/") is "a/b" on the JDK, as new File("a//b/") already was here;
;; the Path kept the string as given, so the two disagreed about one name, and a
;; Path built from a tmpdir ending in "/" rendered "T//x".
;;
;; One place Path and File normalize differently, and it is the JDK's: a UNC root
;; alone keeps its trailing separator as a Path ("\\\\srv\\sh\\", what
;; WindowsPathParser answers) where java.io.File drops it ("\\\\srv\\sh").
(define (npath-held-for windows? s) (npath-held-from windows? (jolt-path-normalize-for windows? s)))
;; …refusing a NUL, as a path the default filesystem parses does
(define (npath-held-for/nul windows? s)
  (let ((n (jolt-path-normalize-for/nul windows? s)))
    (when (eq? n 'nul) (npath-refuse-nul windows? s))
    (npath-held-from windows? n)))
(define (npath-held-from windows? n)
  (if (and windows? (fx>? (string-length n) 2) (string=? (substring n 0 2) "//"))
      (let ((pp (path-parse #t n)))
        (if (null? (ppath-segs pp)) (ppath-root pp) n))
      n))
(define default-nio-filesystem (make-jhost "nio-filesystem" #f))

;; ---- filesystem providers ------------------------------------------------------
;; A Path carries its FileSystem, and every FileSystem answers to one provider:
;; the record of operations that Files calls and the filesystem-specific Path
;; methods dispatch through, as java.nio.file.spi.FileSystemProvider is on the
;; JDK. The default provider is the host's own filesystem, assembled from the
;; Files chunks below; another filesystem (the embedded-resource archive,
;; embedded-archive.ss) registers its own. Nothing outside a provider asks which
;; filesystem a path is on.
;;
;;   name      the URI scheme it serves ("file", "jar")
;;   windows?  thunk: does it parse and render paths the Windows way
;;   render    path string -> what toString answers
;;   files     Files member name -> procedure taking the Files arguments
;;   path-ops  Path member name -> procedure (path . args): toUri, toFile,
;;             toAbsolutePath, toRealPath, register
;;   uri->path a URI of this scheme -> its Path (Path.of(URI))
;;   new-file-system / get-file-system  FileSystems.newFileSystem(URI, env) and
;;             getFileSystem(URI) for this scheme
;;   read-bytes  path -> its contents as a bytevector, what the text and
;;             comparison operations every provider shares read
(define-record-type nio-provider
  (fields name windows? render files path-ops uri->path new-file-system get-file-system read-bytes)
  (nongenerative jolt-nio-provider-v1))
(define (nio-alist->table alist)
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (p) (hashtable-set! t (car p) (cdr p))) alist)
    t))
;; The host filesystem's provider. Its Files table is filled once, from the
;; accumulated chunks, at the bottom of this file; its Path members a few lines
;; below the Path methods.
(define default-nio-provider
  ;; nio-fs-windows? and nio-path-render answer the default filesystem with
  ;; these two directly, without the lookup: change them there too
  (make-nio-provider "file" nio-windows? (lambda (s) (path-native s))
                     (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
                     #f
                     (lambda (uri . env)
                       (nio-check-file-system-uri uri)
                       (zip-throw "java.nio.file.FileSystemAlreadyExistsException" jolt-nil))
                     (lambda (uri) (nio-check-file-system-uri uri) default-nio-filesystem)
                     (lambda (p) (nio-read-bv (nfp p) (nio-shown p)))))
(define nio-fs-providers (make-hashtable string-hash string=?))      ; FileSystem tag -> provider
(define nio-scheme-providers (make-hashtable string-ci-hash string-ci=?)) ; URI scheme -> provider
(hashtable-set! nio-scheme-providers "file" default-nio-provider)
(define (register-nio-provider! fs-tag provider)
  (hashtable-set! nio-fs-providers fs-tag provider)
  (hashtable-set! nio-scheme-providers (nio-provider-name provider) provider))
(define (nio-scheme-provider scheme)
  (let ((p (hashtable-ref nio-scheme-providers scheme #f)))
    (and p (not (eq? p default-nio-provider)) p)))
(define (nio-fs-provider fs)
  (if (eq? fs default-nio-filesystem)
      default-nio-provider
      (hashtable-ref nio-fs-providers (jhost-tag fs) default-nio-provider)))
(define (nio-fs-windows? fs)
  ;; the host filesystem's provider answers nio-windows?: every Path made and
  ;; parsed asks this, so the default filesystem skips the provider lookup
  (if (eq? fs default-nio-filesystem)
      (nio-windows?)
      ((nio-provider-windows? (nio-fs-provider fs)))))

;; A path string with a NUL names no file: the JDK's UnixPath (and WindowsPath,
;; in its own words) refuses it as it parses, so Paths/get, Path/of, File.toPath
;; and resolve all raise rather than hand the C layer a path it would truncate
;; at the NUL, acting on another file. The normalizing scan finds it, so a
;; well-formed path pays no second pass.
(define (npath-refuse-nul windows? s)
  (if windows?
      (let loop ((i 0))
        (if (char=? (string-ref s i) #\nul)
            (throw-exc "java.nio.file.InvalidPathException"
                       s (string-append "Illegal char <" (string #\nul) ">") i)
            (loop (fx+ i 1))))
      (throw-exc "java.nio.file.InvalidPathException" s "Nul character not allowed")))
(define (make-nio-path-on fs s)
  (make-jhost "nio-path"
              (cons fs (let ((w? (nio-fs-windows? fs)) (str (if (string? s) s (npath-string-of s))))
                         (if (eq? fs default-nio-filesystem)
                             (npath-held-for/nul w? str)
                             (npath-held-for w? str))))))
(define (make-nio-path s) (make-nio-path-on default-nio-filesystem s))
(define-jhost-tag-pred (nio-path? t) (string=? t "nio-path"))
(define (nio-path-str p) (cdr (jhost-state p)))
(define (nio-path-filesystem p) (car (jhost-state p)))
(define (nio-path-provider p) (nio-fs-provider (nio-path-filesystem p)))
(define (nio-path-windows? p) (nio-fs-windows? (nio-path-filesystem p)))
(define (nio-path-render p)
  (if (eq? (nio-path-filesystem p) default-nio-filesystem)
      (path-native (nio-path-str p))              ; the host provider's render
      ((nio-provider-render (nio-path-provider p)) (nio-path-str p))))
(define (npath-like self s) (make-nio-path-on (nio-path-filesystem self) s))
;; A Path member only some filesystems answer differently: the provider's own, or
;; the host filesystem's.
(define (nio-path-op p name)
  (or (hashtable-ref (nio-provider-path-ops (nio-path-provider p)) name #f)
      (hashtable-ref (nio-provider-path-ops default-nio-provider) name #f)))

;; A path string of any value: a Path -> its string, a File -> its path, else str.
(define (npath-string-of x)
  (cond ((nio-path? x) (nio-path-str x))
        ((jfile? x) (jfile-path x))
        (else (jolt-str-piece x))))

;; The ROOTS must match, not merely the absoluteness: "C:/a" does not start with
;; "D:/", and both are rooted. Comparing the roots also makes the answer
;; independent of how the caller spelled its separators, since path-root renders
;; both kinds as "/".
(define (npath-starts-with-for windows? a b)
  ;; the empty path is a single empty component: only another empty path starts with it
  (if (string=? b "") (string=? a "")
      (let ((pa (path-parse windows? a)) (pb (path-parse windows? b)))
        (and (string=? (ppath-root pa) (ppath-root pb))
             (let loop ((sa (ppath-segs pa)) (sb (ppath-segs pb)))
               (cond ((null? sb) #t)
                     ((null? sa) #f)
                     ((string=? (car sa) (car sb)) (loop (cdr sa) (cdr sb)))
                     (else #f)))))))
(define (npath-starts-with self other)
  (and (or (not (nio-path? other))
           (eq? (nio-path-filesystem self) (nio-path-filesystem other)))
       (npath-starts-with-for (nio-path-windows? self) (nio-path-str self) (npath-string-of other))))

(define (npath-ends-with-for windows? a b)
  ;; b is parsed once and serves both branches -- the rooted one normalizes it
  ;; from the parse in hand rather than handing the string back to be re-read.
  (let ((pb (path-parse windows? b)))
    (if (ppath-rooted? pb)
        (string=? (npath-normalize-for windows? a)
                  (npath-render pb (npath-fold-dots #t (ppath-segs pb))))
        (let loop ((sa (reverse (npath-segs-for windows? a)))
                   (sb (reverse (ppath-segs pb))))
          (cond ((null? sb) #t)
                ((null? sa) #f)
                ((string=? (car sa) (car sb)) (loop (cdr sa) (cdr sb)))
                (else #f))))))
(define (npath-ends-with self other)
  (and (or (not (nio-path? other))
           (eq? (nio-path-filesystem self) (nio-path-filesystem other)))
       (npath-ends-with-for (nio-path-windows? self) (nio-path-str self) (npath-string-of other))))

;; Path.compareTo. UnixPath compares the paths' bytes, unsigned: the first
;; difference, else the length difference -- a magnitude, not a sign. WindowsPath
;; ignores case, as the file system does. Its argument is cast to a Path, so a
;; File (or a string) is a ClassCastException, not a comparison.
(define (npath-compare-for windows? s o)
  (if windows?
      (jvm-string-ci-compare s o)
      (let* ((x (string->utf8 s)) (y (string->utf8 o))
             (nx (bytevector-length x)) (ny (bytevector-length y)))
        (let loop ((i 0))
          (cond ((or (fx=? i nx) (fx=? i ny)) (fx- nx ny))
                ((fx=? (bytevector-u8-ref x i) (bytevector-u8-ref y i)) (loop (fx+ i 1)))
                (else (fx- (bytevector-u8-ref x i) (bytevector-u8-ref y i))))))))

;; Path's members, a host method table under the "nio-path" tag, so an
;; unhinted (.toString p) is served by the call site's cache (host-static.ss
;; jolt-host-site-call*) as every other shim's members are. They were a method
;; arm that matched the name against each member in turn, which every call
;; reached through the arms ahead of it with its arguments in a fresh vector:
;; ~100 ns before the member ran.
(define (npath-w self) (nio-path-windows? self))
(register-host-methods! "nio-path"
  (list
   (cons "toString"       (lambda (self) (nio-path-render self)))
   (cons "getFileName"    (lambda (self) (npath-file-name-on (nio-path-filesystem self) (nio-path-str self))))
   (cons "getParent"      (lambda (self) (npath-parent-on (nio-path-filesystem self) (nio-path-str self))))
   (cons "getName"        (lambda (self i)
                            (let ((names (npath-names self)) (i (exact (truncate i))))
                              (unless (< -1 i (length names)) (throw-jvm 'IllegalArgumentException jolt-nil))
                              (npath-like self (list-ref names i)))))
   (cons "getNameCount"   (lambda (self) (length (npath-names self))))
   (cons "getRoot"        (lambda (self)
                            (let ((r (npath-root-for (npath-w self) (nio-path-str self))))
                              (if (string=? r "") jolt-nil (npath-like self r)))))
   (cons "getFileSystem"  (lambda (self) (nio-path-filesystem self)))
   (cons "normalize"      (lambda (self) (npath-like self (npath-normalize-for (npath-w self) (nio-path-str self)))))
   ;; resolve(other) and resolve(first, more...): each name in turn, a String[]
   ;; spread as its elements
   (cons "resolve"        (case-lambda
                            ((self other) (if (jolt-array? other)
                                              (fold-left npath-resolve self (ja->list other))
                                              (npath-resolve self other)))
                            ((self . rest) (fold-left npath-resolve self (npath-spread-args rest)))))
   (cons "resolveSibling" (lambda (self other)
                            (let ((par (npath-parent-on (nio-path-filesystem self) (nio-path-str self))))
                              (npath-resolve (if (jolt-nil? par) (npath-like self "") par) other))))
   (cons "relativize"     (lambda (self other) (npath-relativize self other)))
   (cons "toAbsolutePath" (lambda (self) ((nio-path-op self "toAbsolutePath") self)))
   (cons "toRealPath"     (lambda (self . opts) (apply (nio-path-op self "toRealPath") self opts)))
   (cons "toFile"         (lambda (self) ((nio-path-op self "toFile") self)))
   (cons "toUri"          (lambda (self) ((nio-path-op self "toUri") self)))
   (cons "register"       (lambda (self . args) (apply (nio-path-op self "register") self args)))
   (cons "startsWith"     (lambda (self other) (npath-starts-with self other)))
   (cons "endsWith"       (lambda (self other) (npath-ends-with self other)))
   (cons "isAbsolute"     (lambda (self) (npath-absolute-for? (npath-w self) (nio-path-str self))))
   (cons "subpath"        (lambda (self b0 e0)
                            (let ((names (npath-names self))
                                  (b (exact (truncate b0))) (e (exact (truncate e0))))
                              (unless (and (<= 0 b) (< b e) (<= e (length names)))
                                (throw-jvm 'IllegalArgumentException jolt-nil))
                              (npath-like self (npath-rebuild "" (list-head (list-tail names b) (- e b)))))))
   (cons "compareTo"      (lambda (self other)
                            (npath-same-provider! self other)
                            (npath-compare-for (npath-w self) (nio-path-str self) (nio-path-str other))))
   (cons "equals"         (lambda (self other)
                            (and (nio-path? other)
                                 (eq? (nio-path-filesystem self) (nio-path-filesystem other))
                                 (string=? (nio-path-str self) (nio-path-str other)))))
   (cons "hashCode"       (lambda (self) (equal-hash (jhost-state self))))
   (cons "iterator"       (lambda (self)
                            (list->cseq (map (lambda (name) (npath-like self name)) (npath-names self)))))))

;; The absolute path ABS without "." and "..", its links kept, as toRealPath answers
;; under NOFOLLOW_LINKS. A ".." after a link stays: it leaves where the link leads.
(define (nio-path-with-links windows? abs)
  (let* ((parsed (path-parse windows? abs))
         (upto (lambda (names) (npath-render parsed (reverse names))))
         (look (lambda (names)
                 (let ((s (upto names))) (nio-snapshot (project-relative s) #f s #f))))
         (names (fold-left
                  (lambda (names name)
                    (cond ((string=? name ".") names)
                          ((not (string=? name "..")) (cons name names))
                          ((null? names) names)
                          ((nio-snap-ref (look names) "isSymbolicLink") (cons name names))
                          (else (cdr names))))
                  '() (ppath-segs parsed))))
    (look names)                         ; raises for a path that is not there
    (upto names)))
;; The host filesystem's answers to the Path members a provider owns.
(for-each
 (lambda (p) (hashtable-set! (nio-provider-path-ops default-nio-provider) (car p) (cdr p)))
 (list
  (cons "toAbsolutePath"
        (lambda (self)
          (let ((s (nio-path-str self)))
            (npath-like self (if (npath-absolute-for? (nio-path-windows? self) s) s (jfile-abs s))))))
  (cons "toRealPath"
        (lambda (self . opts)
          (let* ((s (nio-path-str self))
                 (windows? (nio-path-windows? self))
                 (abs (if (npath-absolute-for? windows? s) s (jfile-abs s)))
                 (fp (project-relative abs))
                 (rp (if (nio-opts-nofollow? opts) (nio-path-with-links windows? abs) (nio-realpath fp))))
            (cond (rp (npath-like self rp))
                  ((file-exists? fp) (npath-like self (npath-normalize-for windows? abs)))
                  (else (nio-no-such-file s))))))
  (cons "toFile" (lambda (self) (make-jfile (nio-path-str self))))
  ;; a java.net.URI in the default filesystem's own form, not File.toURI's
  ;; (io.ss nio-path->uri)
  (cons "toUri" (lambda (self) (nio-path->uri (nio-path-windows? self) (nio-path-str self))))
  (cons "register" (lambda (self . args)
                     (throw-jvm 'UnsupportedOperationException "watch service is not supported")))))

;; ---- glob / regex PathMatcher -----------------------------------------------
;; Translate a "glob:" pattern to a Java-style regex string. ** crosses a
;; separator, * and ? stay within a segment, {a,b} alternates, [..] is a char
;; class, \ escapes.
;;
;; WHICH characters separate is a platform parameter, the way jfile-fold-dots-for's
;; root shape is (io.ss) — and for the same reason: the Windows rows are
;; unreachable from the host that runs CI, so they are driven from a table.
;; jolt renders every path with "/" on every platform, but the vendored
;; babashka.fs/match derives win? from os.name rather than File/separator and
;; there rewrites every "/" in the CALLER's pattern to "\\" before handing it
;; over. That arrives here as an escaped backslash — a literal character no
;; "/"-rendered path can hold — so on Windows every pattern that spelled a
;; separator at all matched nothing, while the separator-free spelling of the
;; same query matched: (fs/glob "src" "**/*.clj") answered () where
;; (fs/glob "src" "**.clj") answered 152 files (jolt-lang/jolt#1086). "**/*.ext"
;; being the common spelling, Windows globbing silently saw an empty tree.
;;
;; So on Windows both "/" and "\" separate, which is also how the JDK's Globs
;; reads a Windows pattern. On POSIX "\" stays an ordinary filename character:
;; a file really named a\b is matched by "a\\b" and not by "a/b".
;;
;; A glob the JDK's Globs refuses is its PatternSyntaxException, with the glob
;; itself as the pattern and the index the JDK names.
(define (nio-bad-glob desc idx pattern)
  (throw-exc "java.util.regex.PatternSyntaxException" desc pattern idx))
(define (npath-glob->regex-for windows? pattern)
  (define n (string-length pattern))
  (define (at i) (and (< i n) (string-ref pattern i)))
  (define (regex-meta? c) (memv c '(#\. #\^ #\$ #\+ #\{ #\[ #\] #\| #\( #\))))
  (define (glob-meta? c) (memv c '(#\\ #\* #\? #\[ #\{)))
  ;; one segment's worth of any character: everything but a separator
  (define not-sep (if windows? "[^/\\\\]" "[^/]"))
  ;; an escaped "\" — the separator babashka.fs wrote on Windows, and a
  ;; literal backslash everywhere else
  (define esc-backslash (if windows? "[/\\\\]" "\\\\"))
  (define (class-separator? c) (or (char=? c #\/) (and windows? (char=? c #\\))))
  ;; [...] from I, the character after the "[". It never matches a separator, so it
  ;; is intersected with not-sep, and naming one is an error. "\" is an ordinary
  ;; character here. START is the character a "-" would make a range from, or #f.
  (define (char-class i out brace)
    (let*-values (((i out) (cond ((eqv? (at i) #\^) (values (+ i 1) (string-append out "\\^")))
                                 ((eqv? (at i) #\!) (values (+ i 1) (string-append out "^")))
                                 (else (values i out))))
                  ;; a leading "-", which cannot follow a literal "^"
                  ((i out) (if (and (eqv? (at i) #\-) (not (eqv? (at (- i 1)) #\^)))
                               (values (+ i 1) (string-append out "-"))
                               (values i out))))
      (let member ((i i) (out out) (start #f))
        (let ((c (at i)))
          (cond
            ((not c) (nio-bad-glob "Missing ']" (- i 1) pattern))
            ((char=? c #\]) (loop (+ i 1) (string-append out "]]") brace))
            ((class-separator? c) (nio-bad-glob "Explicit 'name separator' in class" i pattern))
            ((char=? c #\-)
             (let ((end (at (+ i 1))))
               (cond
                 ((not start) (nio-bad-glob "Invalid range" i pattern))
                 ((not end) (nio-bad-glob "Missing ']" (+ i 1) pattern))
                 ((char=? end #\]) (loop (+ i 2) (string-append out "-]]") brace))
                 ((char<? end start) (nio-bad-glob "Invalid range" (- i 1) pattern))
                 (else (member (+ i 2) (string-append out "-" (string end)) #f)))))
            (else
             (member (+ i 1)
                     (string-append out
                                    (if (or (memv c '(#\\ #\[))
                                            (and (char=? c #\&) (eqv? (at (+ i 1)) #\&)))
                                        "\\" "")
                                    (string c))
                     c)))))))
  (define (loop i out brace)                    ; brace = inside {}
    (let ((c (at i)))
      (cond
        ((not c)
         (when brace (nio-bad-glob "Missing '}" (- i 1) pattern))
         (string-append out "$"))
        ((char=? c #\\)
         (let ((next (at (+ i 1))))
           (unless next (nio-bad-glob "No character to escape" i pattern))
           (loop (+ i 2)
                 (string-append out (cond ((char=? next #\\) esc-backslash)
                                          ((or (glob-meta? next) (regex-meta? next))
                                           (string #\\ next))
                                          (else (string next))))
                 brace)))
        ((char=? c #\*)
         (if (eqv? (at (+ i 1)) #\*)
             (loop (+ i 2) (string-append out ".*") brace)
             (loop (+ i 1) (string-append out not-sep "*") brace)))
        ((char=? c #\?) (loop (+ i 1) (string-append out not-sep) brace))
        ((char=? c #\[) (char-class (+ i 1) (string-append out "[" not-sep "&&[") brace))
        ((char=? c #\{)
         (when brace (nio-bad-glob "Cannot nest groups" i pattern))
         (loop (+ i 1) (string-append out "(?:(?:") #t))
        ((and brace (char=? c #\})) (loop (+ i 1) (string-append out "))") #f))
        ((and brace (char=? c #\,)) (loop (+ i 1) (string-append out ")|(?:") #t))
        ;; a "/" in a Windows pattern is a separator, as the JDK's
        ;; Windows glob reads it, and the path it meets renders "\\"
        ((and windows? (char=? c #\/)) (loop (+ i 1) (string-append out esc-backslash) brace))
        ((regex-meta? c) (loop (+ i 1) (string-append out "\\" (string c)) brace))
        (else (loop (+ i 1) (string-append out (string c)) brace)))))
  (loop 0 "^" #f))

;; The regex a filesystem matches names with, from SOURCE. A Windows one ignores
;; case, as the JDK's compiles it CASE_INSENSITIVE | UNICODE_CASE; SOURCE compiles
;; alone first, so a syntax error names it and not the flags. On macOS an accent matches
;; whether it is composed or not, as with CANON_EQ.
(define (npath-name-pattern windows? source)
  (let* ((source (composed-name source)) (rx (jolt-re-pattern source)))
    (if windows? (jolt-re-pattern (string-append "(?iu)" source)) rx)))
(define (npath-name-matches? rx name)
  (jolt-truthy? (jolt-re-matches rx (composed-name name))))

;; getPathMatcher("glob:..."|"regex:...") -> a matcher jhost; .matches(path) is
;; a whole-string match of the compiled pattern against the path's string form.
(define (npath-make-matcher-on windows? spec)
  (when (jolt-nil? spec) (throw-jvm 'NullPointerException jolt-nil))
  (let* ((s (npath-string-of spec))
         (n (string-length s))
         (idx (let loop ((i 0)) (cond ((>= i n) #f)
                                      ((char=? (string-ref s i) #\:) i)
                                      (else (loop (+ i 1)))))))
    ;; no syntax, or an empty one
    (unless (and idx (> idx 0)) (throw-jvm 'IllegalArgumentException jolt-nil))
    (let ((syntax (substring s 0 idx)) (pat (substring s (+ idx 1) n)))
      (make-jhost "nio-path-matcher"
        (npath-name-pattern windows?
         (cond ((string-ci=? syntax "glob") (npath-glob->regex-for windows? pat))
               ((string-ci=? syntax "regex") pat)
               (else (throw-jvm 'UnsupportedOperationException
                                (string-append "Syntax '" syntax "' not recognized")))))))))
(define (npath-make-matcher spec) (npath-make-matcher-on (nio-windows?) spec))

(register-host-methods! "nio-path-matcher"
  (list (cons "matches" (lambda (self p)
                          (when (jolt-nil? p) (throw-jvm 'NullPointerException jolt-nil))
                          (unless (nio-path? p) (jolt-checkcast-fail p "java.nio.file.Path"))
                          (npath-name-matches? (jhost-state self) (nio-path-render p))))))

(register-host-methods! "nio-filesystem"
  (list (cons "getPathMatcher" (lambda (self spec) (npath-make-matcher spec)))
        (cons "getPath" (lambda (self first . more) (apply npath-get first more)))
        (cons "getSeparator" (lambda (self) (file-separator)))))

;; ---- construction statics + File bridge -------------------------------------
;; FileSystems.newFileSystem / getFileSystem(URI) go to the provider installed
;; for the URI's scheme, and a scheme nobody serves is ProviderNotFoundException.
(define (nio-uri-provider uri)
  (let* ((scheme (if (uri-jhost? uri) (uri-field uri 'scheme) jolt-nil))
         (provider (and (string? scheme) (hashtable-ref nio-scheme-providers scheme #f))))
    (or provider
        (zip-throw "java.nio.file.ProviderNotFoundException"
                   (string-append "Provider \"" (if (string? scheme) scheme (jolt-str-piece uri))
                                  "\" not found")))))
;; newFileSystem(Path ...): the zip filesystem's, once zipfs.ss is loaded; no
;; provider here opens a file as a filesystem.
(define nio-new-file-system-from-path
  (lambda (p . env) (zip-throw "java.nio.file.ProviderNotFoundException" "Provider not found")))
(let ((paths-statics (list (cons "get" npath-get)))
      (path-statics  (list (cons "of" npath-get)))
      (fs-statics    (list (cons "getDefault" (lambda () default-nio-filesystem))
                           (cons "newFileSystem"
                                 (lambda (uri . env)
                                   (if (nio-path? uri)
                                       (apply nio-new-file-system-from-path uri env)
                                       (apply (nio-provider-new-file-system (nio-uri-provider uri)) uri env))))
                           (cons "getFileSystem"
                                 (lambda (uri)
                                   (when (jolt-nil? uri)
                                     (throw-jvm 'NullPointerException
                                                (jolt-null-invoke "java.net.URI.getScheme()" "uri")))
                                   (when (and (uri-jhost? uri) (jolt-nil? (uri-field uri 'scheme)))
                                     (throw-jvm 'IllegalArgumentException (jolt-str-piece uri)))
                                   ((nio-provider-get-file-system (nio-uri-provider uri)) uri))))))
  (register-class-statics! "Paths" paths-statics)
  (register-class-statics! "java.nio.file.Paths" paths-statics)
  (register-class-statics! "Path" path-statics)
  (register-class-statics! "java.nio.file.Path" path-statics)
  (register-class-statics! "FileSystems" fs-statics)
  (register-class-statics! "java.nio.file.FileSystems" fs-statics))


;; (str p), value equality + hashing. instance? and (class p) come from the
;; jhost-tag->fqn rows for these three tags (class-hierarchy.ss) — the same
;; registry that gives every other shim its class, so extend-protocol on
;; java.nio.file.Path dispatches on a Path too. A tag-local arm here answered
;; instance? and class but NOT value-host-tags, which is exactly the drift the
;; registry exists to prevent: (extend-protocol P java.nio.file.Path …) then
;; threw "No method" on a value whose (class …) said java.nio.file.Path.
(register-str-render! nio-path? nio-path-render)
(register-eq-arm! (lambda (a b) (and (nio-path? a) (nio-path? b)))
                  (lambda (a b) (and (eq? (nio-path-filesystem a) (nio-path-filesystem b))
                                     (string=? (nio-path-str a) (nio-path-str b)))))
(register-hash-arm! nio-path? (lambda (p) (equal-hash (jhost-state p))))

;; ---- Files statics ----------------------------------------------------------
;; Each Files op takes Path / File / String args plus trailing varargs (options /
;; attributes) it ignores here; the on-disk path resolves against JOLT_PWD the
;; same way java.io.File does (project-relative), so File and Path see one tree.
(define (nfp x)                                ; on-disk path; "" is the cwd, nil is nothing
  (if (jolt-nil? x) ""
      (let ((s (npath-string-of x))) (project-relative (if (string=? s "") "." s)))))
(define (->path x) (if (nio-path? x) x (make-nio-path (npath-string-of x))))

;; ---- error reporting: java.nio.file's exception family, not java.io's -------
;; Chez's filesystem primitives raise &i/o-filename conditions. Left to escape,
;; they reach jolt through host-faults' generic fallback, which names them with
;; java.io classes -- FileNotFoundException for a missing path -- and renders the
;; Chez primitive's own message. java.nio.file.Files answers a different family,
;; per UnixException.translateToIOException, so every Files entry point that
;; touches the filesystem translates its own failure here.
;;
;; Two facts about the raise shape this:
;;
;;   - Only open-file-input-port / open-file-output-port attach the R6RS
;;     subconditions (&i/o-file-already-exists, &i/o-file-does-not-exist,
;;     &i/o-file-protection). mkdir, rename-file and directory-list raise a bare
;;     &i/o-filename whose only clue to the errno is the strerror text sitting in
;;     the irritants.
;;   - Reading a class off that text would tie it to libc's wording, and to the
;;     locale the process happens to run under.
;;
;; So the entry points needing a class Chez does not type stat first and name the
;; error themselves. That is a race for the error's NAME only, never for
;; correctness: no pre-check here gates a mutation. createFile, where losing the
;; race would cost data, and createDirectory, where the name IS the answer (a
;; directory made as a lock), stat nothing: they call libc and read its errno
;; (io-create-exclusive, io-mkdir), on every platform but Windows.
;; A message names the path AS THE CALLER GAVE IT, as the JDK's does: Files ops
;; resolve a relative path against user.dir before touching disk (nfp), and the
;; message used that resolved string, so (Files/delete (Paths/get "nope/x"))
;; reported "/home/me/proj/nope/x" where the JDK says "nope/x". The helpers
;; below take the resolved path to act on and an optional SHOWN one to report,
;; which each Files entry point passes as (nio-shown its-argument).
(define (nio-shown x) (if (jolt-nil? x) "" (npath-string-of x)))
;; FileSystemException's (file, other, reason) are kept apart until the message
;; is built (io.ss fs-exception-message), so only the paths render with "\" on
;; Windows and the reason text is left as the OS wrote it.
(define (nio-fs-exception cls fp . other+reason)    ; the throwable, not thrown
  (let ((other  (and (pair? other+reason) (car other+reason)))
        (reason (and (pair? other+reason) (pair? (cdr other+reason)) (cadr other+reason))))
    (jolt-host-throwable/detail cls (or (fs-exception-message fp other reason) jolt-nil)
      (vector (and fp (path-native fp)) (and other (path-native other)) reason))))
(define (nio-fs-throw cls fp . other+reason)
  (jolt-throw (apply nio-fs-exception cls fp other+reason)))
(define (nio-no-such-file fp . other)
  (nio-fs-throw "java.nio.file.NoSuchFileException" fp (and (pair? other) (car other))))
(define (nio-already-exists fp . other)
  (nio-fs-throw "java.nio.file.FileAlreadyExistsException" fp (and (pair? other) (car other))))
;; "<path>: <reason>" is the JDK's rendering for every errno without a class.
(define (nio-fs-detail fp reason)
  (nio-fs-throw "java.nio.file.FileSystemException" fp #f reason))

;; The strerror text is the LAST string irritant: an open raises (path reason),
;; rename-file raises (src dst reason). Any other shape degrades to a bare path
;; rather than promoting some other irritant into the reason slot.
(define (nio-fs-error-reason e fp)
  (and (irritants-condition? e)
       (let loop ((xs (condition-irritants e)) (last #f))
         (cond ((null? xs) (and (string? last) (not (string=? last fp)) last))
               ((string? (car xs)) (loop (cdr xs) (car xs)))
               (else (loop (cdr xs) last))))))

;; Run a Chez filesystem primitive, translating whatever it raises.
(define (nio-fs-call fp thunk . shown)
  (let ((m (if (pair? shown) (car shown) fp)))
    (guard (e
            ((i/o-file-already-exists-error? e) (nio-already-exists m))
            ((i/o-file-does-not-exist-error? e) (nio-no-such-file m))
            ((i/o-file-protection-error? e)
             (nio-fs-throw "java.nio.file.AccessDeniedException" m))
            ((i/o-filename-error? e) (nio-fs-detail m (nio-fs-error-reason e fp)))
            (else (raise e)))
      (thunk))))

;; A directory opens for reading and fails at the first read, on the JVM as in
;; POSIX: newInputStream and newByteChannel hand back a stream, and reading it --
;; readAllBytes, readString, a reader's first line -- is java.io.IOException
;; "Is a directory", read(2)'s EISDIR, with no path in it. Chez reports that
;; read as its own i/o error, so the directory never reaches it: its port raises
;; the JVM's exception instead. A channel on the directory starts at position 0
;; and keeps whatever position it is set to, as lseek on a directory descriptor
;; does, since no read ever moves it.
(define (nio-directory-input-port)
  (let ((pos 0))
    (make-custom-binary-input-port "directory"
      (lambda (bv start count) (throw-jvm 'java.io.IOException "Is a directory"))
      (lambda () pos)
      (lambda (p) (set! pos p))
      #f)))
(define (nio-open-input-port fp . shown)
  (let ((m (if (pair? shown) (car shown) fp)))
    (if (file-directory? fp)
        (nio-directory-input-port)
        (nio-fs-call fp (lambda () (open-file-input-port fp)) m))))

(define (nio-size fp . shown)
  (if (not (or (file-exists? fp) (nio-is-symlink? fp)))
      (nio-no-such-file (if (pair? shown) (car shown) fp))
      ;; A directory opens for reading and fstats fine even though READING one
      ;; fails, and Files.size reports a directory's st_size like any other
      ;; entry -- so open it directly here rather than through
      ;; nio-open-input-port, which is the read path and stands a directory in
      ;; for a port that refuses to be read.
      ;;
      ;; Chez's file-length is fstat(2).st_size (S_get_fd_length in new-io.c),
      ;; which is the number the JVM answers, so this needs none of the struct
      ;; stat offsets below -- the fd carries the layout question for us.
      (let ((port (apply nio-fs-call fp (lambda () (open-file-input-port fp)) shown)))
        (let ((n (file-length port))) (close-port port) n))))

(define (nio-read-bv fp . shown)
  (io-note-file-read! fp)          ; a compile-time read belongs in the AOT key (io.ss)
  (let ((port (apply nio-open-input-port fp shown)))
    (let ((bv (get-bytevector-all port)))
      (close-port port)
      (if (eof-object? bv) (make-bytevector 0) bv))))

;; Files.write's Iterable<CharSequence>: each line and the line separator ("\n"
;; on every platform, known-divergences.edn), built in one pass.
(define (nio-lines-text data)
  (call-with-string-output-port
    (lambda (out)
      (let loop ((s (jolt-seq data)))
        (unless (jolt-nil? s)
          (put-string out (jolt-str-piece (jolt-first s)))
          (put-char out #\newline)
          (loop (jolt-next s)))))))
(define (nio-output-data->bv data)
  (cond
    ((jolt-array? data) (na-bytearray->bv data))
    ((string? data) (string->utf8 data))
    (else (string->utf8 (nio-lines-text data)))))

(define nio-ENOTEMPTY (if (eq? (sa-os-family) 'macos) 66 39))
;; A failed unlink/rmdir named the JDK's way (UnixFileSystemProvider.implDelete):
;; EEXIST or ENOTEMPTY on a directory is DirectoryNotEmpty, then EACCES
;; AccessDenied, ENOENT NoSuchFile, and any other errno a FileSystemException
;; carrying strerror's text. Windows sets no errno, so a refused delete there
;; reads as AccessDenied, which is what the JDK reports for its usual causes
;; (read-only attribute, sharing violation on an open file).
(define (nio-delete-failed fp m err dir?)
  (cond ((not (and err (> err 0)))
         (if (and dir? (pair? (guard (e (#t '())) (directory-list fp))))
             (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" m)
             (nio-fs-throw "java.nio.file.AccessDeniedException" m)))
        ((and dir? (or (= err nio-ENOTEMPTY) (= err nio-EEXIST)))
         (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" m))
        ((= err nio-EACCES) (nio-fs-throw "java.nio.file.AccessDeniedException" m))
        ((= err nio-ENOENT) (nio-no-such-file m))
        (else (nio-fs-detail m (and c-strerror (c-strerror err))))))

;; delete-file and delete-directory answer #f on failure rather than raising,
;; so the answer is checked here and the errno read straight after it.
(define c-unlink (and (not (nio-windows?)) (jolt-foreign-proc-collect-safe "unlink" '(cstring) 'int)))
(define c-rmdir  (and (not (nio-windows?)) (jolt-foreign-proc-collect-safe "rmdir" '(cstring) 'int)))
(define (nio-delete1 fp missing-ok? . shown)
  (let ((m (if (pair? shown) (car shown) fp)))
    ;; libc's own call where it is bound: Chez's answers #f having built its
    ;; failure's message, and that is after errno was set
    (define (attempt c-del del dir?)
      (if c-del
          (let-values (((r err) (io-call+errno (c-del fp))))
            (or (= r 0) (nio-delete-failed fp m err dir?)))
          (or (del fp) (nio-delete-failed fp m 0 dir?))))
    (cond ((nio-is-symlink? fp)                                      ; the link itself, even if dangling
           (if (nio-directory-link? fp)
               (attempt c-rmdir delete-directory #t)
               (attempt c-unlink delete-file #f)))
          ((not (file-exists? fp))
           (if missing-ok? #f (nio-no-such-file m)))
          ((file-directory? fp) (attempt c-rmdir delete-directory #t))
          (else (attempt c-unlink delete-file #f)))))

(define (nio-tmp-dir) (host-temp-dir))
;; ---- Files/isHidden ---------------------------------------------------------
;; Files.isHidden is implementation-specific, and the JDK answers it per
;; platform: UnixFileSystemProvider.isHidden tests the NAME's first character for
;; ".", while WindowsFileSystemProvider.isHidden reads the file's DOS attribute
;; word and asks for FILE_ATTRIBUTE_HIDDEN, ignoring the name entirely. So on
;; Windows a dot-prefixed file is NOT hidden unless `attrib +h` says so, and a
;; plainly-named one IS when it does.
;;
;; This tested the leading dot on every platform, which inverted the answer in
;; both directions on Windows and took everything built on it along:
;; babashka.fs/hidden? delegates straight to Files/isHidden, and fs/glob skips
;; hidden entries by asking it — so a glob over the same tree selected a
;; different set of files under jolt than under babashka (jolt-lang/jolt#1110).
;;
;; Neither side has a directory exception: a hidden DIRECTORY is hidden on
;; Windows, and a dot-prefixed one is hidden on Unix.
;;
;; The platform is a parameter, like every other Windows-shaped answer in this
;; file, so the rows are pinned from a POSIX runner (test/chez/win-platform-test.ss).
(define (nio-hidden-for? windows? attrs name)
  (if windows?
      (and attrs (not (= 0 (bitwise-and attrs win32-FILE-ATTRIBUTE-HIDDEN))) #t)
      (and (> (string-length name) 0) (char=? (string-ref name 0) #\.))))

(define (nio-hidden? p)
  (let ((windows? (nio-windows?)))
    (nio-hidden-for? windows?
                     (and windows? (win32-file-attributes (nfp p)))
                     (npath-string-of (npath-file-name (npath-string-of p))))))

;; #t for a path that is known not to be there. One that cannot be looked at, in a
;; directory that may not be searched or under a file, is neither there nor not.
(define (nio-not-exists? p . opts)
  (jolt-catch-when (e ((raised-io-exception e)
                       (jch-isa? (ex-info-class (raised-io-exception e)) "java.nio.file.NoSuchFileException")))
    (nio-snapshot (nfp p) (not (nio-opts-nofollow? opts)) (nio-shown p) #f)
    #f))
(let ((files-statics
       (list
        (cons "notExists"     nio-not-exists?)
        ;; the effective user's permission, from the one predicate java.io.File's
        ;; canRead/canWrite/canExecute uses (io.ss) — these are the same question
        ;; and must not drift into two answers for one path.
        (cons "isReadable"    (lambda (p . _) (file-accessible? (nfp p) access-r-ok)))
        (cons "isWritable"    (lambda (p . _) (file-accessible? (nfp p) access-w-ok)))
        (cons "isExecutable"  (lambda (p . _) (file-accessible? (nfp p) access-x-ok)))
        (cons "isHidden"      (lambda (p . _) (nio-hidden? p)))
        ;; readAttributes(p, BasicFileAttributes).size(), as the JDK's is: st_size
        ;; from the one stat, which needs no read permission on the file
        (cons "size"          (lambda (p . _) (nio-snap-ref (nio-snapshot (nfp p) #t (nio-shown p) #f) "size")))
        (cons "delete"        (lambda (p) (nio-delete1 (nfp p) #f (nio-shown p)) jolt-nil))
        (cons "deleteIfExists"(lambda (p) (nio-delete1 (nfp p) #t (nio-shown p))))
        (cons "readAllBytes"  (lambda (p) (na-bv->bytearray (nio-read-bv (nfp p) (nio-shown p)))))
        (cons "newInputStream"(lambda (p . opts)
                                (let ((fp (nfp p)))
                                  ;; a read stream refuses the two write options
                                  (for-each (lambda (o)
                                              (when (memq (oopt-sym o) '(write append))
                                                (throw-jvm 'UnsupportedOperationException
                                                           (string-append "'" (enum-name o) "' not allowed"))))
                                            (npath-spread-args opts))
                                  (io-note-file-read! fp)
                                  (let ((port (if (nio-channel-open? opts)
                                                  (vector-ref (nio-native-port fp (nio-shown p)
                                                                               (nio-channel-syms opts) 'input)
                                                              0)
                                                  (nio-open-input-port fp (nio-shown p)))))
                                    (stream-classed! (make-in-stream port) "sun.nio.ch.ChannelInputStream")))))
        (cons "createTempFile"      (lambda args (nio-files-create-temp args #f)))
        (cons "createTempDirectory" (lambda args (nio-files-create-temp args #t))))))
  (set! files-accum-chunks (cons files-statics files-accum-chunks)))

;; createTempFile(prefix, suffix, attrs*) | createTempFile(dir, prefix, suffix, attrs*)
;; createTempDirectory(prefix, attrs*)    | createTempDirectory(dir, prefix, attrs*)
(define (nio-files-create-temp args dir?)
  (let* ((attrs (npath-spread-args args))
         (args (filter (lambda (x) (not (jolt-array? x))) args))
         (has-dir (and (pair? args) (or (nio-path? (car args)) (jfile? (car args)))))
         (base (if has-dir (npath-string-of (car args)) #f))
         (rest (if has-dir (cdr args) args))
         (prefix (if (and (pair? rest) (string? (car rest))) (car rest) ""))
         (suffix (cond (dir? "")
                       ((and (pair? rest) (pair? (cdr rest)) (string? (cadr rest))) (cadr rest))
                       (else ".tmp")))
         (d (let ((d (or base (nio-tmp-dir))))
              (if (char=? (string-ref d (- (string-length d) 1)) #\/) d (string-append d "/")))))
    (when (exists file-attr? attrs)
      (nio-posix-view! "'posix:permissions' not supported as initial attribute"))
    ;; the JDK asks the same of the generated name, so "../x" cannot put the entry
    ;; outside the directory it was asked for
    (unless (jolt-nil? (npath-parent-for (nio-windows?) (string-append prefix "0" suffix)))
      (throw-jvm 'IllegalArgumentException "Invalid prefix or suffix"))
    ;; owner-only unless told otherwise, in the create itself: a chmod after it
    ;; leaves a window to open the entry through, and a descriptor opened in it
    ;; goes on reading whatever the caller writes
    (let ((mode (nio-attrs-mode attrs (if dir? #o700 #o600))))
      (make-nio-path
       (io-create-temp d prefix suffix
                       (lambda (full)
                         (let ((fp (project-relative full)))
                           (if dir? (io-mkdir fp mode) (io-create-exclusive fp mode))))
                       (lambda (full err) (nio-errno-throw full #f err)))))))

;; ---- walkFileTree + FileVisitor ---------------------------------------------
;; FileVisitResult values — distinct tokens; babashka.fs maps :continue etc. to
;; these and hands them back to walkFileTree, which reads them for control flow.
(define (make-fvr sym) (make-jhost "fvr" sym))
(define (fvr? x) (and (jhost? x) (string=? (jhost-tag x) "fvr")))
(define fvr-continue      (make-fvr 'continue))
(define fvr-skip-subtree  (make-fvr 'skip-subtree))
(define fvr-skip-siblings (make-fvr 'skip-siblings))
(define fvr-terminate     (make-fvr 'terminate))
(define (fvr-sym r)
  (cond ((fvr? r) (jhost-state r))
        ((jolt-nil? r) (throw-jvm 'NullPointerException jolt-nil))
        (else (jolt-checkcast-fail r "java.nio.file.FileVisitResult"))))
(define fvo-follow-links  (make-jhost "fvo" 'follow-links))

;; A visitor is any value with the interface's methods: a reify, a deftype or
;; record, or a proxy inheriting SimpleFileVisitor's.
(define (nio-call-visitor visitor name path arg)
  (fvr-sym (record-method-dispatch visitor name (list->cseq (list path arg)))))
(define (nio-visit-continue self path arg) fvr-continue)
(define (nio-visit-rethrow self path e) (jolt-throw e))
(register-abstract-methods! "java.nio.file.SimpleFileVisitor"
  (list (cons "preVisitDirectory" nio-visit-continue)
        (cons "visitFile" nio-visit-continue)
        (cons "visitFileFailed" nio-visit-rethrow)
        (cons "postVisitDirectory"
              (lambda (self path e) (if (jolt-nil? e) fvr-continue (jolt-throw e))))))

;; Files/walkFileTree(start, opts, max-depth, visitor): pre-order directory walk
;; calling the visitor and honoring CONTINUE / SKIP_SUBTREE / SKIP_SIBLINGS /
;; TERMINATE. Returns the start path. A symbolic link is visited as itself, or as
;; what it leads to under FOLLOW_LINKS.
(define (nio-path-join base name)
  (if (char=? (string-ref base (- (string-length base) 1)) #\/)
      (string-append base name) (string-append base "/" name)))
(define (nio-opts-follow? opts)   ; does the opts set carry FileVisitOption/FOLLOW_LINKS?
  (and opts (not (jolt-nil? opts))
       (guard (e (#t #f))
         (exists (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "fvo")))
                 (seq->list (jolt-seq opts))))))
;; The java.io.IOException that E was raised as, thrown or a port's own failure, or #f.
(define (raised-io-exception e)
  (let ((v (jolt-unwrap-throw e)))
    (and (ex-info-map? v) (jch-isa? (ex-info-class v) "java.io.IOException") v)))
;; What THUNK answers, or the IOException it throws, as a value.
(define (or-io-exception thunk)
  (jolt-catch-when (e ((raised-io-exception e) (raised-io-exception e)))
    (thunk)))
;; The attributes the walk visits PATH-OBJ with, as FileTreeWalker.getAttributes
;; reads them: one snapshot, through links when following and of the link itself
;; when that fails (a link whose target is gone is still visited), or the
;; IOException it raised, which the visitor gets in visitFileFailed -- an entry
;; deleted between its listing and its visit is NoSuchFileException there.
(define (nio-walk-attrs fp shown follow?)
  (define (read follow?)
    (or-io-exception (lambda () (make-basic-attrs (nio-snapshot fp follow? shown #t)))))
  (let ((a (read follow?)))
    (if (and follow? (not (jhost? a)))
        (let ((b (read #f))) (if (jhost? b) b a))
        a)))
;; What tells a directory from any other while links are followed: its fileKey, or #f
;; for one that has none.
(define (nio-walk-key attrs)
  (let ((k (record-method-dispatch attrs "fileKey" jolt-nil))) (and (jhost? k) (jhost-state k))))
;; A link back to a directory the walk is in would make it endless; the JDK reports it
;; instead. KEYS are those of the directories above.
(define (nio-walk-loops? key keys) (and key (member key keys) #t))
(define (nio-walk-loop-exception path)
  (nio-fs-exception "java.nio.file.FileSystemLoopException" (nio-shown path)))
;; How many levels below its start a walk goes.
(define (nio-walk-depth n)
  (let ((depth (jnum->exact n)))
    (when (< depth 0) (throw-jvm 'IllegalArgumentException "'maxDepth' is negative"))
    depth))
;; walkFileTree(start, visitor) | walkFileTree(start, options, maxDepth, visitor)
(define (nio-walk-tree-depth args)
  (if (= (length args) 3) (nio-walk-depth (cadr args)) 2147483647))
(define (nio-walk-file-tree start . args)
  (let* ((visitor (list-ref args (- (length args) 1)))
         (md (nio-walk-tree-depth args))
         (follow? (and (= (length args) 3) (nio-opts-follow? (car args)))))
    (call/cc
     (lambda (stop)
       (define (failed path-obj e)
         (let ((r (nio-call-visitor visitor "visitFileFailed" path-obj e)))
           (if (eq? r 'terminate) (stop #t) r)))
       (define (walk path-obj depth ancestors)
         (let* ((fp (nfp path-obj))
                (attrs (nio-walk-attrs fp (nio-shown path-obj) follow?))
                (enter? (and (jhost? attrs) (< depth md) (nio-snap-ref (jhost-state attrs) "isDirectory"))))
           ;; a symlink is a leaf unless following (never descend its target): not
           ;; following, the snapshot is the link's own and is no directory. A
           ;; directory at max depth is visited as a file, like java.nio.file.
           (cond
             ((not (jhost? attrs))
              (failed path-obj attrs))
             ((and enter? (not (file-accessible? fp access-r-ok)))
              ;; a directory that will not open is never entered
              (failed path-obj (nio-fs-exception "java.nio.file.AccessDeniedException" (nio-shown path-obj))))
             (enter?
               (let ((key (and follow? (nio-walk-key attrs))))
                 (if (nio-walk-loops? key ancestors)
                     (failed path-obj (nio-walk-loop-exception path-obj))
                     (let ((r (nio-call-visitor visitor "preVisitDirectory" path-obj attrs)))
                       (cond
                         ((eq? r 'terminate) (stop #t))
                         ((eq? r 'skip-subtree) 'continue)
                         ((eq? r 'skip-siblings) 'skip-siblings)
                         (else
                          (let ((anc (if key (cons key ancestors) ancestors)))
                            (when (< depth md)
                              (let loop ((names (os-directory-list fp)))
                                (unless (null? names)
                                  (let ((cr (walk (make-nio-path (nio-path-join (nio-path-str path-obj) (car names)))
                                                  (+ depth 1) anc)))
                                    (unless (eq? cr 'skip-siblings) (loop (cdr names))))))))
                          (let ((pr (nio-call-visitor visitor "postVisitDirectory" path-obj jolt-nil)))
                            (if (eq? pr 'terminate) (stop #t) 'continue))))))))
             (else
              (let ((r (nio-call-visitor visitor "visitFile" path-obj attrs)))
                (if (eq? r 'terminate) (stop #t) r))))))
       (walk (->path start) 0 '())))
    (->path start)))

;; ---- newDirectoryStream: a closeable, seqable listing of a directory's kids --
;; state #(paths iterated? closed? keep?). Like the JDK's, it hands out ONE iterator:
;; a second, or one after close, is IllegalStateException, and an iterator whose
;; stream was closed has nothing more. seq goes through the iterator, as it does
;; over any Iterable. The iterator asks the filter, KEEP?, about a path as it comes
;; to it, and an IOException of the filter's is a DirectoryIteratorException there.
(define (make-dir-stream paths keep?) (make-jhost "dir-stream" (vector paths #f #f keep?)))
(define-jhost-tag-pred (dir-stream? t) (string=? t "dir-stream"))
(define (dir-stream-closed? ds) (vector-ref (jhost-state ds) 2))
(define (dir-stream-keeps? ds path)
  (jolt-catch-when (e ((raised-io-exception e)
                       (throw-exc "java.nio.file.DirectoryIteratorException" (raised-io-exception e))))
    ((vector-ref (jhost-state ds) 3) path)))
(define (dir-stream-iterator ds)
  (let ((st (jhost-state ds)))
    (cond ((vector-ref st 2) (throw-jvm 'IllegalStateException "Directory stream is closed"))
          ((vector-ref st 1) (throw-jvm 'IllegalStateException "Iterator already obtained"))
          (else (vector-set! st 1 #t)
                (make-jhost "dir-stream-iterator" (vector ds (vector-ref st 0) #f))))))
;; state #(stream paths kept?): KEPT? once the filter has kept the first of PATHS
(define (dir-stream-iterator-more? it)
  (let* ((st (jhost-state it)) (ds (vector-ref st 0)))
    (let loop ()
      (let ((paths (vector-ref st 1)))
        (cond ((or (null? paths) (dir-stream-closed? ds)) #f)
              ((vector-ref st 2))
              ((dir-stream-keeps? ds (car paths)) (vector-set! st 2 #t) #t)
              (else (vector-set! st 1 (cdr paths)) (loop)))))))
(register-host-methods! "dir-stream"
  (list (cons "iterator" dir-stream-iterator)
        (cons "close" (lambda (self) (vector-set! (jhost-state self) 2 #t) jolt-nil))))
(register-host-methods! "dir-stream-iterator"
  (list (cons "hasNext" dir-stream-iterator-more?)
        (cons "next" (lambda (self)
                       (unless (dir-stream-iterator-more? self) (throw-jvm 'NoSuchElementException jolt-nil))
                       (let* ((st (jhost-state self)) (paths (vector-ref st 1)))
                         (vector-set! st 1 (cdr paths))
                         (vector-set! st 2 #f)
                         (car paths))))
        (cons "remove" (lambda (self) (throw-jvm 'UnsupportedOperationException jolt-nil)))))
(hashtable-set! jhost-tag->fqn "dir-stream" "java.nio.file.DirectoryStream")
(hashtable-set! jhost-tag->fqn "dir-stream-iterator" "java.util.Iterator")
;; Whether a directory stream keeps a child path, from newDirectoryStream's
;; second argument: a glob its file name matches, or a DirectoryStream.Filter --
;; a reify, a deftype, or the fn Clojure 1.12 adapts to one. Made before the
;; directory is opened, so a bad glob is reported ahead of a missing directory.
;; Every filesystem's stream filters with it.
(define (nio-child-filter windows? args)
  (let ((arg (if (pair? args) (car args) #f)))
    (cond
      ((not (pair? args)) (lambda (child) #t))
      ((jolt-nil? arg) (throw-jvm 'NullPointerException jolt-nil))
      ((string? arg)
       (let ((rx (npath-name-pattern windows? (npath-glob->regex-for windows? arg))))
         (lambda (child)
           (npath-name-matches? rx (npath-string-of (npath-file-name-on (nio-path-filesystem child)
                                                                        (nio-path-str child)))))))
      ((or (rd-ifn? arg) (rd-instance-of? "java.nio.file.DirectoryStream$Filter" arg))
       (lambda (child) (jolt-truthy? (jolt-fi-call arg "accept" child))))
      (else (host-nil-prim-refuse "newDirectoryStream" 2)))))
;; The names in the directory FP, or the errno's exception naming SHOWN. Chez's
;; listing fails with strerror's text and no errno, so a directory that may not be
;; read is told by access(2).
(define (nio-directory-names fp shown)
  (guard (e (#t (let ((err (nio-access-errno fp access-r-ok)))
                  (if (eqv? err 0)
                      (nio-fs-detail shown (nio-fs-error-reason e fp))
                      (nio-errno-throw shown #f err)))))
    (os-directory-list fp)))
(define (nio-new-directory-stream dir . rest)
  (let* ((keep? (nio-child-filter (nio-windows?) rest))
         (base (npath-string-of dir))
         (fp (project-relative base))
         (_ (cond ((not (file-exists? fp)) (nio-no-such-file base))
                  ((not (file-directory? fp))
                   (nio-fs-throw "java.nio.file.NotDirectoryException" base))))
         (names (nio-directory-names fp base))
         (paths (map (lambda (nm) (make-nio-path (nio-path-join base nm))) names)))
    (make-dir-stream paths keep?)))

;; dir-stream is seqable (its child Paths) and closeable (a no-op) so
;; (with-open [s (newDirectoryStream d)] (mapv f s)) works.
;; seq arms, not a set!-wrap of jolt-seq: a wrapper put two record tests in
;; front of EVERY seq in the program (a vector's included); an arm is consulted
;; only after jolt-seq's own types have missed.
(register-seq-arm! dir-stream?
  (lambda (x)
    ;; takes the stream's one iterator, and with it every path
    (dir-stream-iterator x)
    (list->cseq (filter (lambda (path) (dir-stream-keeps? x path)) (vector-ref (jhost-state x) 0)))))
(register-seq-arm! nio-path?
  (lambda (x)
    (let ((names (npath-names x)))
      (if (null? names)
          jolt-nil
          (list->cseq (map (lambda (name) (npath-like x name)) names))))))
(let ((prev jolt-close))
  (set! jolt-close (lambda (x) (if (dir-stream? x) (begin (vector-set! (jhost-state x) 2 #t) jolt-nil) (prev x))))
  (def-var! "clojure.core" "__close" jolt-close))

;; register the Files walk/stream ops + the FileVisitResult / FileVisitOption enums.
(let ((files-walk (list (cons "walkFileTree" nio-walk-file-tree)
                        (cons "newDirectoryStream" nio-new-directory-stream))))
  (set! files-accum-chunks (cons files-walk files-accum-chunks)))
(register-enum-class! "java.nio.file.FileVisitResult"
  (list (cons "CONTINUE" fvr-continue) (cons "TERMINATE" fvr-terminate)
        (cons "SKIP_SUBTREE" fvr-skip-subtree) (cons "SKIP_SIBLINGS" fvr-skip-siblings)))
(register-enum-class! "java.nio.file.FileVisitOption" (list (cons "FOLLOW_LINKS" fvo-follow-links)))

;; ---- FileTime + attributes + POSIX permissions + symlinks -------------------
;; A FileTime is the JDK's (value, unit) pair: state (VALUE . SCALE), SCALE the
;; unit's size in nanoseconds, or SCALE 0 for one made from an Instant, whose
;; VALUE is then its epoch nanoseconds. It was epoch milliseconds, so a file's
;; time lost its sub-millisecond digits on the way in: str showed ".123Z" where
;; the JDK shows ".123456789Z", and two times a microsecond apart were equal.
;; The pair is kept rather than a nanosecond count because the JDK converts from
;; it: to(unit)/toMillis truncate toward zero from the unit held, but floor from
;; an Instant. A bare integer state is a millisecond FileTime from before this.
(define (make-file-time-in value scale) (make-jhost "file-time" (cons value scale)))
(define (make-file-time ms) (make-file-time-in ms 1000000))
(define (make-file-time-ns ns) (make-file-time-in ns 1))
(define-jhost-tag-pred (file-time? t) (string=? t "file-time"))
(define (file-time-parts x)
  (let ((st (jhost-state x))) (if (pair? st) st (cons st 1000000))))
;; epoch nanoseconds, exact
(define (file-time-ns x)
  (if (file-time? x)
      (let ((p (file-time-parts x)))
        (if (eqv? (cdr p) 0) (car p) (* (car p) (cdr p))))
      0))
(define ft-long-min (- (expt 2 63)))
(define ft-long-max (- (expt 2 63) 1))
(define (ft-saturate n) (max ft-long-min (min ft-long-max n)))
;; FileTime.to(unit), USCALE the unit's nanoseconds: TimeUnit.convert from the
;; unit held (truncating, saturating at Long's range), or seconds and nanos
;; converted apart for an Instant-made one.
(define (file-time-to x uscale)
  (let* ((p (file-time-parts x)) (v (car p)) (sc (cdr p)))
    (if (eqv? sc 0)
        (let* ((secs (floor (/ v 1000000000))) (nanos (- v (* secs 1000000000)))
               (s (ft-saturate (quotient (* secs 1000000000) uscale))))
          (if (or (= s ft-long-min) (= s ft-long-max))
              s
              (ft-saturate (+ s (quotient nanos uscale)))))
        (ft-saturate (quotient (* v sc) uscale)))))
(define (file-time-ms x) (if (file-time? x) (file-time-to x 1000000) 0))
(define (file-time-compare a b)
  (let ((x (file-time-ns a)) (y (file-time-ns b)))
    (cond ((< x y) -1) ((> x y) 1) (else 0))))
;; hashCode is toInstant().hashCode(), which equals needs: (int)(s ^ s>>>32) +
;; 51 * nanos over the instant's seconds and nanos, in int arithmetic.
(define (file-time-hash x)
  (let* ((ns (file-time-ns x))
         (secs (floor (/ ns 1000000000)))
         (nanos (- ns (* secs 1000000000)))
         (s64 (bitwise-and secs #xFFFFFFFFFFFFFFFF))
         (h (bitwise-and (+ (bitwise-and (bitwise-xor s64 (bitwise-arithmetic-shift-right s64 32))
                                         #xFFFFFFFF)
                            (* 51 nanos))
                         #xFFFFFFFF)))
    (if (>= h #x80000000) (- h #x100000000) h)))
;; A TimeUnit argument's scale; tu->ms's rule for anything else (milliseconds).
(define (file-time-unit-scale u) (if (time-unit? u) (time-unit-scale u) 1000000))
(register-host-methods! "file-time"
  (list (cons "toMillis"   (lambda (self) (file-time-ms self)))
        (cons "to"         (lambda (self unit) (file-time-to self (file-time-unit-scale unit))))
        (cons "toInstant"  (lambda (self) (mk-instant-ns (file-time-ns self))))
        (cons "compareTo"  (lambda (self o) (file-time-compare self o)))
        (cons "equals"     (lambda (self o) (and (file-time? o) (= 0 (file-time-compare self o)))))
        (cons "hashCode"   (lambda (self) (file-time-hash self)))
        (cons "toString"   (lambda (self) (file-time->string (file-time-ns self))))))
;; FileTime.toString: ISO-8601 in UTC, the fraction (to the nanosecond) only when
;; there is one and with its trailing zeros dropped, no "+" on a five-digit year,
;; and a year at or before 0 written as "-" and 1 - year ("-0001" is year 0).
;; That is FileTime's own rendering, not Instant's.
(define (file-time->string ns)
  (let* ((secs (floor (/ ns 1000000000)))
         (frac (- ns (* secs 1000000000)))
         (f (inst-fields (* secs 1000))) (y (list-ref f 0)))
    (string-append (if (> y 0) (pad4 y) (string-append "-" (pad4 (- 1 y))))
                   "-" (pad2 (list-ref f 1)) "-" (pad2 (list-ref f 2))
                   "T" (pad2 (list-ref f 3)) ":" (pad2 (list-ref f 4)) ":" (pad2 (list-ref f 5))
                   (if (= frac 0)
                       ""
                       (let loop ((s (let ((d (number->string frac)))
                                       (string-append (make-string (- 9 (string-length d)) #\0) d))))
                         (if (char=? (string-ref s (- (string-length s) 1)) #\0)
                             (loop (substring s 0 (- (string-length s) 1)))
                             (string-append "." s))))
                   "Z")))
(register-str-render! file-time? (lambda (t) (file-time->string (file-time-ns t))))
(register-eq-arm! (lambda (a b) (and (file-time? a) (file-time? b)))
                  (lambda (a b) (= 0 (file-time-compare a b))))
(register-hash-arm! file-time? file-time-hash)
;; FileTime is Comparable, so compare / sort take two of them.
(register-compare-arm! (lambda (a b) (and (file-time? a) (file-time? b))) file-time-compare)
;; An Instant's epoch nanoseconds: the jolt.time base's own count when it is one,
;; else clojure.core/inst-ms's milliseconds, both looked up when called — a bare
;; Scheme inst-ms here named nothing, and every (fs/set-last-modified-time p
;; instant) raised "variable inst-ms is not bound" (jolt-lang/jolt#1119).
(define (instant-epoch-nanos x)
  (or (guard (e (#t #f))
        (and (jolt-truthy? (jolt-invoke (var-deref "jolt.time.instant" "inst?") x))
             (jnum->exact (jolt-invoke (var-deref "jolt.time.instant" "inst-nanos") x))))
      (* (jnum->exact (jolt-invoke (var-deref "clojure.core" "inst-ms") x)) 1000000)))
(let ((ft-statics (list (cons "fromMillis" (lambda (ms) (make-file-time (jnum->exact ms))))
                        ;; from(long, TimeUnit) keeps the pair; from(Instant) the
                        ;; instant's nanoseconds
                        (cons "from" (lambda (x . unit)
                                       (if (pair? unit)
                                           (make-file-time-in (jnum->exact x) (file-time-unit-scale (car unit)))
                                           (make-file-time-in (instant-epoch-nanos x) 0)))))))
  (register-class-statics! "FileTime" ft-statics)
  (register-class-statics! "java.nio.file.attribute.FileTime" ft-statics))

;; Files/getAttribute / setAttribute / readAttributes.
(define (nio-attr-name a)                      ; strip a "view:" prefix
  (let ((i (let loop ((j 0)) (cond ((>= j (string-length a)) #f)
                                   ((char=? (string-ref a j) #\:) j) (else (loop (+ j 1)))))))
    (if i (substring a (+ i 1) (string-length a)) a)))
(define (nio-split-commas s)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((= i (string-length s)) (reverse (cons (substring s start i) acc)))
          ((char=? (string-ref s i) #\,) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc)))
          (else (loop (+ i 1) start acc)))))
;; readAttributes(path, Class | "view:names", LinkOption...). Both forms take
;; one snapshot (nio-snapshot, below); NOFOLLOW_LINKS describes a symbolic link
;; as itself. The Class form IS the snapshot, so its getters answer what was
;; there at this call; the String form is a map of the names the spec asks for.
(define (nio-read-attributes path what . opts)
  (let ((fp (nfp path)) (follow? (not (nio-opts-nofollow? opts))))
    (if (jclass? what)
        (let ((class (jclass-name what)))
          (cond ((string=? class "java.nio.file.attribute.BasicFileAttributes")
                 (make-basic-attrs (nio-snapshot fp follow? (nio-shown path) #t)))
                ((string=? class "java.nio.file.attribute.PosixFileAttributes")
                 (nio-posix-view!)
                 (make-jhost "posix-attrs" (nio-snapshot fp follow? (nio-shown path) #t)))
                ((and (string=? class "java.nio.file.attribute.DosFileAttributes") (nio-dos-view?))
                 (make-jhost "dos-attrs" (nio-dos-snapshot path follow? #t)))
                ;; a view this host has not, or no attributes at all
                (else (throw-jvm 'UnsupportedOperationException jolt-nil))))
        (let ((spec (npath-string-of what)))
          (cond
            ((nio-special-view-read path spec opts)
             => (lambda (alist) (fold-left (lambda (m e) (jolt-assoc m (car e) (cdr e))) empty-pmap alist)))
            (else
             (let* ((snap #f)
                    (take! (lambda () (unless snap (set! snap (nio-snapshot fp follow? (nio-shown path) #f)))))
                    (names (nio-attr-spec-names spec take!)))
               (unless snap (set! snap (nio-snapshot fp follow? (nio-shown path) (and (member "creationTime" names) #t))))
               (fold-left (lambda (m nm) (jolt-assoc m nm (nio-snap-ref snap nm))) empty-pmap names))))))))
;; getAttribute(path, "view:name", LinkOption...): Files.getAttribute refuses a
;; spec naming more than one attribute, then reads that one from a snapshot.
(define (nio-get-attribute path attr . opts)
  (let ((spec (npath-string-of attr)))
    (when (or (memv #\* (string->list spec)) (memv #\, (string->list spec)))
      (throw-jvm 'IllegalArgumentException spec))
    (cond
      ((nio-special-view-read path spec opts)
       => (lambda (alist) (let ((e (assoc (cdr (nio-spec-parts spec)) alist))) (if e (cdr e) jolt-nil))))
      (else
    (let* ((take (lambda (btime?) (nio-snapshot (nfp path) (not (nio-opts-nofollow? opts)) (nio-shown path) btime?)))
           (snap #f)
           (names (nio-attr-spec-names spec (lambda () (set! snap (take #f))))))
      (nio-snap-ref (or snap (take (and (member "creationTime" names) #t))) (car names)))))))

;; PosixFilePermissions <-> "rwxr-xr-x" strings, and chmod-based set.
(define posix-order '("OWNER_READ" "OWNER_WRITE" "OWNER_EXECUTE"
                      "GROUP_READ" "GROUP_WRITE" "GROUP_EXECUTE"
                      "OTHERS_READ" "OTHERS_WRITE" "OTHERS_EXECUTE"))
(define posix-bits '(#o400 #o200 #o100 #o40 #o20 #o10 #o4 #o2 #o1))
(define pfp-constants (map (lambda (nm) (cons nm (make-jhost "posix-perm" nm))) posix-order))
(define (make-pfp name) (cdr (assoc name pfp-constants)))
(define-jhost-tag-pred (pfp? t) (string=? t "posix-perm"))
;; A permission set is a mutable java.util.Set (like the JVM): callers do
;; (.add perms OWNER_WRITE) before setPosixFilePermissions.
(define (make-perm-set elems)
  (make-hs "hashset" elems))
;; the mode bit of a PosixFilePermission
(define (pfp-bit p)
  (let loop ((os posix-order) (bs posix-bits))
    (if (string=? (car os) (jhost-state p)) (car bs) (loop (cdr os) (cdr bs)))))
;; The mode the permissions in S stand for, whatever else S holds: toString asks
;; the set for each of the nine.
(define (posix-set->mode s)
  (fold-left (lambda (mode p) (if (pfp? p) (bitwise-ior mode (pfp-bit p)) mode)) 0 (seq->list (jolt-seq s))))
;; The permissions of a call that sets a mode, every one of them cast before
;; anything is changed: a nil among them is a NullPointerException, and any other
;; value a ClassCastException. NIL-MESSAGE is what the JDK says of a nil set.
(define (posix-perm-set-arg s nil-message)
  (when (jolt-nil? s) (throw-jvm 'NullPointerException nil-message))
  (jolt-checkcast "java.util.Set" s)
  (let ((xs (seq->list (jolt-seq s))))
    (for-each (lambda (p)
                (when (jolt-nil? p) (throw-jvm 'NullPointerException jolt-nil))
                (jolt-checkcast "java.nio.file.attribute.PosixFilePermission" p))
              xs)
    xs))
(define (posix-set->str s)
  (let ((mode (posix-set->mode s)))
    (list->string
     (let loop ((bs posix-bits) (ch '(#\r #\w #\x #\r #\w #\x #\r #\w #\x)) (acc '()))
       (if (null? bs) (reverse acc)
           (loop (cdr bs) (cdr ch) (cons (if (> (bitwise-and mode (car bs)) 0) (car ch) #\-) acc)))))))
;; PosixFilePermissions.fromString lives in enum-colls.ss: it answers an
;; EnumSet, and EnumSet is a lazy shim the runtime may not name.
(let ((pfp-statics (list (cons "toString" (lambda (s)
                                            (when (jolt-nil? s)
                                              (throw-jvm 'NullPointerException
                                                         "Cannot invoke \"java.util.Set.contains(Object)\" because \"perms\" is null"))
                                            (posix-set->str s))))))
  (register-class-statics! "PosixFilePermissions" pfp-statics)
  (register-class-statics! "java.nio.file.attribute.PosixFilePermissions" pfp-statics))

;; symlinks + hard links + chmod, via libc (jolt-foreign-proc-safe resolves the
;; already-loaded process symbol; a literal foreign-procedure would be a fasl
;; relocation that aborts the boot where the symbol is absent).
(define c-symlink  (jolt-foreign-proc-collect-safe "symlink"  '(cstring cstring) 'int))
(define c-link     (jolt-foreign-proc-collect-safe "link"     '(cstring cstring) 'int))
(define c-readlink (jolt-foreign-proc-collect-safe "readlink" '(cstring buf unsigned-long) 'long))
(define c-chmod    (jolt-foreign-proc-collect-safe "chmod"    '(cstring int) 'int))
;; The JDK's Windows filesystem provider has no PosixFileAttributeView, so
;; getPosixFilePermissions / setPosixFilePermissions raise
;; UnsupportedOperationException there, and so does a create given a
;; "posix:permissions" attribute. The shim answered #o755 for the get and did
;; nothing for the set — chmod is not bound on Windows — so a caller asking
;; whether a file was read-only was told it was writable.
(define (nio-posix-view! . msg)
  (when (win32?)
    (jolt-throw (jolt-host-throwable "java.lang.UnsupportedOperationException"
                                     (if (pair? msg) (car msg) jolt-nil)))))
(define (nio-is-symlink? fp)
  (if (nio-windows?)
      (and (win32-readlink fp) #t)
      (and c-readlink (> (c-readlink fp (make-bytevector 1 0) 1) 0))))   ; readlink succeeds only on a link
;; Windows: a symbolic link is a reparse point tagged IO_REPARSE_TAG_SYMLINK (a
;; junction is not one, as WindowsFileAttributes.isSymbolicLink has it), and its
;; target is the reparse data's print name, else its substitute name without
;; the \??\ prefix (WindowsLinkSupport.readLink). The link itself is opened,
;; FILE_FLAG_OPEN_REPARSE_POINT, with no access, so this reads a dangling link
;; too. #f for anything that is not a symbolic link.
(define-win32-proc win32-device-io-control-out
  "kernel32.dll" "DeviceIoControl" (iptr unsigned-32 void* unsigned-32 u8* unsigned-32 u8* void*) int)
(define win32-FSCTL-GET-REPARSE-POINT #x900A8)
(define (win32-readlink fp)
  (let ((a (win32-file-attributes fp))
        (create (win32-create-file-w)) (close (win32-close-handle)) (ioctl (win32-device-io-control-out)))
    (and a (not (= 0 (bitwise-and a win32-FILE-ATTRIBUTE-REPARSE-POINT))) create close ioctl
         (let ((h (win32-with-path-wstr fp
                    (lambda (w) (create w 0 win32-FILE-SHARE-ALL 0 win32-OPEN-EXISTING
                                        (bitwise-ior win32-FILE-FLAG-BACKUP-SEMANTICS
                                                     win32-FILE-FLAG-OPEN-REPARSE-POINT)
                                        0)))))
           (and (not (= h win32-INVALID-HANDLE-VALUE))
                (let* ((buf (make-bytevector 16384 0))
                       (ok (guard (_ (#t 0))
                             (ioctl h win32-FSCTL-GET-REPARSE-POINT 0 0 buf 16384 (make-bytevector 4 0) 0))))
                  (close h)
                  (and (not (= ok 0))
                       (= (bytevector-u32-ref buf 0 (endianness little)) win32-IO-REPARSE-TAG-SYMLINK)
                       (let* ((u16 (lambda (i) (bytevector-u16-ref buf i (endianness little))))
                              (str (lambda (off len)
                                     (let ((b (make-bytevector len)))
                                       (bytevector-copy! buf (+ 20 off) b 0 len)
                                       (utf16->string b (endianness little)))))
                              (print (str (u16 12) (u16 14)))
                              (subst (str (u16 8) (u16 10))))
                         (cond ((> (string-length print) 0) print)
                               ((and (>= (string-length subst) 8) (string=? (substring subst 0 8) "\\??\\UNC\\"))
                                (string-append "\\\\" (substring subst 8 (string-length subst))))
                               ((and (>= (string-length subst) 4) (string=? (substring subst 0 4) "\\??\\"))
                                (substring subst 4 (string-length subst)))
                               (else subst))))))))))
;; A link to a directory is removed with RemoveDirectoryW on Windows, as the
;; JDK's implDelete does for a directory link.
(define (nio-directory-link? fp)
  (and (nio-windows?)
       (let ((a (win32-file-attributes fp)))
         (and a (not (= 0 (bitwise-and a win32-FILE-ATTRIBUTE-DIRECTORY)))))))
(define (nio-readlink fp)
  (if (nio-windows?) (win32-readlink fp) (nio-posix-readlink fp)))
(define (nio-posix-readlink fp)
  (and c-readlink
       (let* ((buf (make-bytevector 4096 0)) (n (c-readlink fp buf 4096)))
         (and (> n 0)
              (let ((bv (make-bytevector n)))
                (bytevector-copy! buf 0 bv 0 n)
                (utf8-bytes->string bv))))))
;; A link that was not made raises, named the JDK's way (UnixException
;; .translateToIOException): EEXIST is FileAlreadyExists, ENOENT NoSuchFile,
;; EACCES AccessDenied, and any other errno a FileSystemException whose reason is
;; strerror's text — "l -> e: Operation not permitted" for a hard link to a
;; directory. A hard link's message names both paths, "link -> existing". ERR is
;; the errno read straight after the failed call; without one (Windows, whose
;; CreateHardLinkW sets no errno) the class is named by looking after the
;; failure, and the reason is unknown.
(define nio-EEXIST 17)
(define nio-ENOENT 2)
(define nio-EACCES 13)
(define c-strerror (jolt-foreign-proc-safe "strerror" '(int) 'string))
;; Throw for errno ERR the way UnixException.translateToIOException does. SHOWN
;; and OTHER are the message's paths, OTHER #f for a one-path operation.
(define (nio-errno-throw shown other err)
  (cond ((= err nio-EEXIST) (nio-already-exists shown other))
        ((= err nio-ENOENT) (nio-no-such-file shown other))
        ((= err nio-EACCES)
         (nio-fs-throw "java.nio.file.AccessDeniedException" shown other))
        (else
         (let ((reason (and (> err 0) c-strerror (c-strerror err))))
           (nio-fs-throw "java.nio.file.FileSystemException" shown other
                         (if (and reason (= err io-ELOOP))
                             (string-append reason " or unable to access attributes of symbolic link")
                             reason))))))
(define (nio-link-failed link existing shown-link shown-existing err)
  (let ((other (and existing shown-existing)))
    (cond ((and err (> err 0)) (nio-errno-throw shown-link other err))
          ((or (file-exists? link) (nio-is-symlink? link)) (nio-already-exists shown-link other))
          ((or (and existing (not (file-exists? existing)))
               (let ((parent (npath-parent-for (nio-windows?) link)))
                 (and (string? parent) (not (file-directory? parent)))))
           (nio-no-such-file shown-link other))
          (else (nio-fs-throw "java.nio.file.FileSystemException" shown-link other)))))
;; Files.createSymbolicLink on Windows, as WindowsFileSystemProvider makes one:
;; CreateSymbolicLinkW with the target in backslashes, SYMBOLIC_LINK_FLAG_DIRECTORY
;; when the target (resolved against the link's directory) is a directory, and
;; SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE, dropped and retried when the
;; system answers ERROR_INVALID_PARAMETER (one too old to know it), as the JDK's
;; native CreateSymbolicLink does. A drive-relative target ("C:x") is refused, as
;; there. Only the link is a path Win32 opens: the target is stored as written,
;; and read back the same way, so it is passed as it is.
(define-win32-proc win32-create-symbolic-link-w
  "kernel32.dll" "CreateSymbolicLinkW" (void* void* unsigned-32) unsigned-8)
(define (nio-win32-create-symlink! l target shown)
  (let* ((create (win32-create-symbolic-link-w))
         (t (list->string (map (lambda (c) (if (char=? c #\/) #\\ c)) (string->list target))))
         (n (string-length t))
         (drive? (and (>= n 2) (char=? (string-ref t 1) #\:)))
         (rooted? (and (>= n 1) (char=? (string-ref t 0) #\\))))
    (unless create
      (throw-jvm 'UnsupportedOperationException "Symbolic links not supported on this operating system"))
    (when (and drive? (not (and (>= n 3) (char=? (string-ref t 2) #\\))))
      (throw-jvm 'IOException "Cannot create symbolic link to working directory relative target"))
    (let* ((parent (npath-parent-for #t l))
           (resolved (if (or drive? rooted? (not (string? parent))) t (string-append parent "\\" t)))
           (flags (if (file-directory? resolved) 1 0))
           (call (lambda (fl)
                   (win32-with-path-wstr l
                     (lambda (wl)
                       (win32-with-wstr t
                         (lambda (wt)
                           (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (create wl wt fl))))))))))
      (let-values (((r err) (call (bitwise-ior flags 2))))
        (let-values (((r err) (if (and (= r 0) (= err 87)) (call flags) (values r err))))
          (when (= r 0) (fc-win32-throw shown err)))))))
(define (nio-make-symlink! l t shown)
  (cond ((nio-windows?) (nio-win32-create-symlink! l t shown))
        (c-symlink
         (let-values (((r err) (io-call+errno (c-symlink t l))))
           (unless (= 0 r)
             (nio-link-failed l #f shown #f err))))
        (else
         (throw-jvm 'UnsupportedOperationException
                    "Symbolic links not supported on this operating system"))))
;; chmod(2) of the path P; its failure is the errno's exception, naming the path.
(define (nio-chmod! p mode)
  (when c-chmod
    (let-values (((r err) (io-call+errno (c-chmod (nfp p) mode))))
      (unless (= r 0) (nio-errno-throw (nio-shown p) #f err)))))
(define fvo-nofollow (make-jhost "link-option" 'nofollow-links))
(let ((files-attr
       (list (cons "readAttributes" nio-read-attributes)
             (cons "isSymbolicLink" (lambda (p . _) (if (nio-is-symlink? (nfp p)) #t #f)))
             (cons "createSymbolicLink" (lambda (link target . _)
                                          (nio-make-symlink! (nfp link) (npath-string-of target) (nio-shown link))
                                          (->path link)))
             (cons "createLink" (lambda (link existing . _)
                                  (let* ((l (nfp link)) (e (nfp existing))
                                         (err (cond ((nio-windows?) (and (win32-create-hard-link! l e) 0))
                                                    ((not c-link) #f)
                                                    (else (let-values (((r err) (io-call+errno (c-link e l))))
                                                            (if (= 0 r) 0 err))))))
                                    (unless (eqv? err 0)
                                      (nio-link-failed l e (nio-shown link) (nio-shown existing) err)))
                                  (->path link)))
             (cons "readSymbolicLink" (lambda (p) (let* ((fp (nfp p)) (t (nio-readlink fp)))
                                                    (cond (t (make-nio-path t))
                                                          ((not (file-exists? fp)) (nio-no-such-file (nio-shown p)))
                                                          (else (nio-fs-throw "java.nio.file.NotLinkException" (nio-shown p)))))))
             (cons "setPosixFilePermissions" (lambda (p perms . _)
                                               (nio-posix-view!)
                                               (nio-chmod! p (posix-set->mode
                                                              (list->cseq
                                                               (posix-perm-set-arg perms
                                                                "Cannot invoke \"java.util.Set.iterator()\" because \"perms\" is null"))))
                                               (->path p))))))
  (set! files-accum-chunks (cons files-attr files-accum-chunks)))
(register-enum-class! "java.nio.file.LinkOption" (list (cons "NOFOLLOW_LINKS" fvo-nofollow)))

;; ---- option enums (CopyOption / OpenOption / PosixFilePermission) -----------
;; The constants carry a symbol the Files ops inspect; an op receives them as a
;; trailing CopyOption[] / OpenOption[] (from into-array), which is spread here.
(define (make-copt sym) (make-jhost "copy-option" sym))
(define (copt-sym x) (and (jhost? x) (string=? (jhost-tag x) "copy-option") (jhost-state x)))
(define (make-oopt sym) (make-jhost "open-option" sym))
(define (oopt-sym x) (and (jhost? x) (string=? (jhost-tag x) "open-option") (jhost-state x)))
(define (nio-opts-have? args sym-of want)
  (exists (lambda (x) (eq? (sym-of x) want)) (npath-spread-args args)))

(register-enum-class! "java.nio.file.StandardCopyOption"
  (list (cons "REPLACE_EXISTING" (make-copt 'replace-existing))
        (cons "COPY_ATTRIBUTES"  (make-copt 'copy-attributes))
        (cons "ATOMIC_MOVE"      (make-copt 'atomic-move))))
(register-enum-class! "java.nio.file.StandardOpenOption"
  (list (cons "READ"              (make-oopt 'read))
        (cons "WRITE"             (make-oopt 'write))
        (cons "APPEND"            (make-oopt 'append))
        (cons "TRUNCATE_EXISTING" (make-oopt 'truncate-existing))
        (cons "CREATE"            (make-oopt 'create))
        (cons "CREATE_NEW"        (make-oopt 'create-new))
        (cons "DELETE_ON_CLOSE"   (make-oopt 'delete-on-close))
        (cons "SPARSE"            (make-oopt 'sparse))
        (cons "SYNC"              (make-oopt 'sync))
        (cons "DSYNC"             (make-oopt 'dsync))))
(register-enum-class! "java.nio.file.attribute.PosixFilePermission" pfp-constants)
;; java.net.StandardProtocolFamily, which ServerSocketChannel/open and
;; SocketChannel/open take (jolt.socket). Declared here rather than in jolt.socket
;; because an enum is a host model; jolt.socket reads a constant by its name.
(register-enum-class! "java.net.StandardProtocolFamily"
  (list (cons "INET"  (make-jhost "protocol-family" 'inet))
        (cons "INET6" (make-jhost "protocol-family" 'inet6))
        (cons "UNIX"  (make-jhost "protocol-family" 'unix))))

;; copy / move honor REPLACE_EXISTING; write honors APPEND. newOutputStream's
;; options need a fuller mapping because CREATE_NEW is an atomic filesystem
;; operation, not a pre-open existence check: the port returned by
;; open-file-output-port with no `no-fail` option owns the O_EXCL-style create
;; handle itself.
(define (nio-output-file-options args)
  (let* ((opts (filter (lambda (o) (not (link-option? o))) (npath-spread-args args)))
         (syms (map oopt-sym opts)))
    (for-each
     (lambda (sym)
       (cond
         ((eq? sym 'read)
          (throw-jvm (quote IllegalArgumentException) "READ not allowed"))
         ((not (memq sym '(write append create create-new truncate-existing
                           delete-on-close sparse sync dsync)))
          (throw-jvm (quote UnsupportedOperationException)
                     "unsupported output option"))))
     syms)
    ;; SPARSE is a hint the JDK may ignore, and does on most filesystems; the
    ;; three others act on the port (nio-open-output-port). Any option at all,
    ;; one of these four included, replaces the CREATE + TRUNCATE_EXISTING +
    ;; WRITE default.
    (let* ((defaults? (null? syms))
           (syms (filter (lambda (s) (not (memq s '(delete-on-close sparse sync dsync)))) syms))
           (append? (memq 'append syms))
           (truncate? (or defaults? (memq 'truncate-existing syms)))
           (create-new? (memq 'create-new syms))
           (create? (or defaults? create-new? (memq 'create syms))))
      (when (and append? truncate?)
        (throw-jvm (quote IllegalArgumentException)
                   "APPEND + TRUNCATE_EXISTING not allowed"))
      (cond
        ;; No `no-fail`: Chez creates the entry and atomically fails if any
        ;; entry (including a symlink) already occupies the path.
        (create-new? (if append?
                         (file-options no-truncate append)
                         (file-options)))
        (append? (if create?
                     (file-options no-fail no-truncate append)
                     (file-options no-create no-fail no-truncate append)))
        (create? (if truncate?
                     (file-options no-fail)
                     (file-options no-fail no-truncate)))
        (truncate? (file-options no-create no-fail))
        (else (file-options no-create no-fail no-truncate))))))

;; SYNC / DSYNC: every write reaches the device before it returns, as the JDK
;; opens with O_SYNC / O_DSYNC — here an unbuffered port whose writes fsync.
;; Collect-safe: an fsync can take hundreds of milliseconds, and a thread in a
;; plain foreign call stays active for the stop-the-world collector, so a collect
;; asked for anywhere else waited for the fsync to return -- every thread stalled
;; behind it, the offloaded force's helper (fc-force-offloaded) included. It takes
;; only a descriptor, so nothing can move under it while the thread is out, and
;; the macro hands io-call+errno fsync's own errno.
(define c-fsync (jolt-foreign-proc-collect-safe "fsync" '(int) 'int))
(define (nio-sync-port port fp opt)
  (let ((fd (and c-fsync (guard (_ (#t #f)) (port-file-descriptor port)))))
    (unless fd
      (close-port port)
      (throw-jvm 'UnsupportedOperationException (string-append opt " not supported")))
    (parameterize ((custom-port-buffer-size 1))
      (make-custom-binary-output-port fp
        (lambda (bv start n)
          (put-bytevector port bv start n)
          (flush-output-port port)
          (when (fx<? (c-fsync fd) 0)
            (throw-jvm 'IOException (string-append fp ": fsync failed")))
          n)
        #f #f
        (lambda () (close-port port))))))
;; DELETE_ON_CLOSE and NOFOLLOW_LINKS open through the channel's ops
;; (nio-native-port, nio-channel-open?): unlinked once open on Unix,
;; FILE_FLAG_DELETE_ON_CLOSE on Windows, and a symbolic link refused on both, as
;; the JDK's channel factories do. newOutputStream adds WRITE
;; to the options before it opens, which is what keeps the channel's
;; read-by-default out.
(define (nio-open-output-port fp options opts . shown)
  (if (nio-channel-open? opts)
      (vector-ref (nio-native-port fp (if (pair? shown) (car shown) fp)
                                   (nio-channel-syms opts (make-oopt 'write)) 'output)
                  0)
      (let ((port (apply nio-fs-call fp (lambda () (open-file-output-port fp options (buffer-mode none))) shown)))
        (cond ((nio-opts-have? opts oopt-sym 'sync) (nio-sync-port port fp "SYNC"))
              ((nio-opts-have? opts oopt-sym 'dsync) (nio-sync-port port fp "DSYNC"))
              (else port)))))

(let ((files-opt
       (list (cons "write" (lambda (p data . opts)
                             (let* ((fp (nfp p))
                                    ;; not named `file-options`: that is the Chez
                                    ;; macro this scope still needs to mean itself
                                    (fopts (nio-output-file-options opts))
                                    (bytes (nio-output-data->bv data))
                                    (port (nio-open-output-port fp fopts opts (nio-shown p))))
                               (put-bytevector port bytes)
                               (close-port port)
                               (->path p))))
             (cons "newOutputStream" (lambda (p . opts)
                                      (stream-classed!
                                       (make-out-stream
                                        (nio-open-output-port
                                         (nfp p) (nio-output-file-options opts) opts (nio-shown p)))
                                       "sun.nio.ch.ChannelOutputStream"))))))
  (set! files-accum-chunks (cons files-opt files-accum-chunks)))

;; ---- stat-backed perms + real path (increment: what the fs suite exercises) --
;; st_mode lives at a platform-specific offset in struct stat; read only that.
(define nio-macos? (eq? (sa-os-family) 'macos))
;; struct stat field offsets are platform ABIs, not portable. Only two fields
;; move: st_mode and st_uid. st_ino@8 is identical everywhere we run, and
;; st_mtim@88 is identical on both Linux ABIs, so those readers stay unguarded.
;;
;; #(name st_mode-offset st_mode-width st_uid-offset
;;   st_atim-offset st_mtim-offset st_birthtim-offset|#f st_dev-width):
;;   darwin        mode@4  (16-bit) uid@16   -- all arches
;;   linux-x86-64  mode@24 (32-bit) uid@28   -- glibc, offsetof-measured
;;   linux-arm64   mode@16 (32-bit) uid@24   -- glibc, offsetof-measured under
;;                                              qemu-aarch64 against the arm64
;;                                              cross headers. st_mode precedes
;;                                              st_nlink here instead of
;;                                              following it, which is the only
;;                                              difference from the row above --
;;                                              and it is why aarch64 Linux is a
;;                                              row rather than sharing one.
;;
;; sizeof(struct stat) is 144 on x86-64 and 128 on aarch64. st_ino@8 and
;; st_mtim@88 were measured identical on both, which is what lets those two
;; readers stay unguarded.
;;
;; The times are timespecs (a 64-bit second, then a 64-bit nanosecond): darwin
;; has atime@32 mtime@48 birthtime@80 with a 32-bit st_dev, and both Linux ABIs
;; atime@72 mtime@88 with a 64-bit st_dev and no birth time in struct stat —
;; that comes from statx(2), which is what the JDK asks too. offsetof-measured:
;; darwin with cc for arm64 and x86_64, Linux with gcc 13 under podman for amd64
;; and arm64.
;;
;; The attribute snapshots (below) read the rest of the struct from the same
;; buffer, so the row goes on with
;;   st_size-offset st_gid-offset st_ctim-offset st_nlink-offset st_nlink-width
;;   st_rdev-offset st_rdev-width
;; offsetof-measured the same way (cc on darwin arm64 and x86_64, gcc 12 in
;; debian:bookworm under podman for linux amd64 and arm64):
;;   darwin        size@96 gid@20 ctime@64  nlink@6/2  rdev@24/4
;;   linux-x86-64  size@48 gid@32 ctime@104 nlink@16/8 rdev@40/8
;;   linux-arm64   size@48 gid@28 ctime@104 nlink@20/4 rdev@32/8
(define nio-stat-layouts
  (list (vector 'darwin        4 2 16 32 48 80 4 96 20  64  6 2 24 4)
        (vector 'linux-x86-64 24 4 28 72 88 #f 8 48 32 104 16 8 40 8)
        (vector 'linux-arm64  16 4 24 72 88 #f 8 48 28 104 20 4 32 8)))
(define (nio-layout-size-off l) (vector-ref l 8))
(define (nio-layout-gid-off l) (vector-ref l 9))
(define (nio-layout-ctime-off l) (vector-ref l 10))
;; an unsigned field WIDTH bytes wide at OFF
(define (nio-buf-uint buf off width)
  (case width
    ((2) (bytevector-u16-ref buf off (native-endianness)))
    ((4) (bytevector-u32-ref buf off (native-endianness)))
    (else (bytevector-u64-ref buf off (native-endianness)))))
(define (nio-layout-nlink-ref l buf) (nio-buf-uint buf (vector-ref l 11) (vector-ref l 12)))
;; st_dev and st_rdev as the JDK's long: darwin's dev_t is a signed 32-bit int,
;; Linux's an unsigned 64-bit one that Java reads back as signed.
(define (nio-layout-rdev-ref l buf)
  (if (= 4 (vector-ref l 14))
      (bytevector-s32-ref buf (vector-ref l 13) (native-endianness))
      (bytevector-s64-ref buf (vector-ref l 13) (native-endianness))))
(define (nio-layout-dev-long l buf)
  (if (= 4 (vector-ref l 7))
      (bytevector-s32-ref buf 0 (native-endianness))
      (bytevector-s64-ref buf 0 (native-endianness))))
(define (nio-layout-name l) (vector-ref l 0))
(define (nio-layout-atime-off l) (vector-ref l 4))
(define (nio-layout-mtime-off l) (vector-ref l 5))
(define (nio-layout-birth-off l) (vector-ref l 6))
(define (nio-layout-dev-ref l buf)
  (if (= 4 (vector-ref l 7))
      (bytevector-s32-ref buf 0 (native-endianness))
      (bytevector-u64-ref buf 0 (native-endianness))))
(define (nio-layout-mode-ref l buf)
  (if (= 2 (vector-ref l 2))
      (bytevector-u16-ref buf (vector-ref l 1) (native-endianness))
      (bytevector-u32-ref buf (vector-ref l 1) (native-endianness))))
(define (nio-layout-uid-ref l buf)
  (bytevector-u32-ref buf (vector-ref l 3) (native-endianness)))
(define (nio-layout-named n)
  (let loop ((ls nio-stat-layouts))
    (cond ((null? ls) #f)
          ((eq? (nio-layout-name (car ls)) n) (car ls))
          (else (loop (cdr ls))))))

;; The row the host's IDENTITY proposes. A proposal only -- it is what gets
;; measured below, never what gets trusted.
(define (nio-proposed-stat-layout)
  (case (sa-os-family)
    ((macos) (nio-layout-named 'darwin))
    ((linux) (case (sa-arch)
               ((x86-64) (nio-layout-named 'linux-x86-64))
               ((arm64)  (nio-layout-named 'linux-arm64))
               (else #f)))
    (else #f)))

;; MEASURE the layout instead of deducing it from the host's name, because the
;; name is not always available to be read: a portable-bytecode build's machine
;; tag carries no OS and no arch (jolt-lang/jolt#796, #798), so identity alone
;; sent every such build down the "unverified" branch even on a host whose
;; layout is one of the three above. A stat of a directory we know settles it
;; directly: S_IFDIR has to appear in the format bits of whichever field really
;; is st_mode, and it appears in no other field of any of these layouts (at the
;; competing offsets a real host has st_dev's high half, st_nlink, or st_uid,
;; none of which reach 0x4000 for a root directory). Measured on both Linux
;; ABIs -- natively on x86-64, and under qemu-aarch64 on a statically linked
;; aarch64 build -- where stat("/") is mode 040755 and exactly one row matches:
;;
;;   x86-64   darwin@4 -> 0x0  linux-x86-64@24 -> 0x41ed  linux-arm64@16 -> 0x15
;;   aarch64  darwin@4 -> 0x0  linux-x86-64@24 -> 0x0     linux-arm64@16 -> 0x41ed
;;
;; The rows that do not match land on st_nlink (0x15) and st_uid (0), which is
;; the discrimination working rather than a coincidence to rely on.
;;
;; Identity gets the first word and measurement gets the last. The proposal is
;; preferred whenever the measurement agrees with it, so a host we already know
;; reads exactly as it did before; a proposal the measurement CONTRADICTS is
;; discarded rather than used, because a contradicted proposal is a proposal
;; that would read garbage -- which is the whole failure this guard exists to
;; prevent, and throwing is what it did about it before. That is also the
;; property that makes a NEW row cheap to add: get the offsets wrong and nothing
;; verifies, so the host refuses exactly as it refuses today rather than quietly
;; answering nonsense. A row still has to be measured before it is added -- this
;; is a backstop, not a licence to guess.
;;
;; Only when nothing can be measured (no stat entry, no root directory) does
;; identity stand alone, which is the pre-#798 behaviour. Only macos/linux are
;; measured at all: a Windows _stat is a different struct that none of these rows
;; describes, so it stays unknown rather than risking a chance match.
(define (nio-layout-verifies? l buf)
  ;; bitwise-and, not fxand: a 32-bit st_mode read is not a fixnum on a 32-bit host.
  (= #x4000 (bitwise-and (nio-layout-mode-ref l buf) #xF000)))   ; S_IFDIR
(define (nio-probe-root-stat)
  (and c-stat
       (memq (sa-os-family) '(macos linux))
       (let ((buf (make-bytevector 256 0)))
         (and (= 0 (c-stat "/" buf)) buf))))
(define (nio-sole-verifying-layout buf)
  (let loop ((ls nio-stat-layouts) (hits '()))
    (cond ((null? ls) (and (pair? hits) (null? (cdr hits)) (car hits)))
          ((nio-layout-verifies? (car ls) buf) (loop (cdr ls) (cons (car ls) hits)))
          (else (loop (cdr ls) hits)))))
(define (nio-resolve-stat-layout)
  (let ((proposed (nio-proposed-stat-layout))
        (buf (nio-probe-root-stat)))
    (cond ((not buf) proposed)                                   ; nothing to measure with
          ((and proposed (nio-layout-verifies? proposed buf)) proposed)
          (else (nio-sole-verifying-layout buf)))))
(define nio-stat-layout-cache 'unresolved)
(define (nio-stat-layout)
  (when (eq? nio-stat-layout-cache 'unresolved)
    (set! nio-stat-layout-cache (nio-resolve-stat-layout)))
  nio-stat-layout-cache)
(define (nio-stat-layout-guard! who)
  (unless (nio-stat-layout)
    (jolt-throw (jolt-host-throwable "java.lang.UnsupportedOperationException"
      (string-append who " is not supported on this host: unverified struct stat layout for "
                     (sa-host-tag))))))
;; stat$INODE64 first, as statfs does below. On x86-64 macOS the plain "stat"
;; symbol is the legacy 32-bit-inode struct (st_mode@8, st_ino a 32-bit field at
;; 4), which no row above describes, so the root probe verified nothing and every
;; reader refused (#1990). The $INODE64 entry fills the struct the
;; darwin row was measured from. arm64 macOS exports no $INODE64 (its plain
;; symbol already is that struct) and Linux has none, so both fall through.
;; lstat and fstat below take the same pair.
(define c-stat (or (jolt-foreign-proc-collect-safe "stat$INODE64" '(cstring buf) 'int)
                   (jolt-foreign-proc-collect-safe "stat" '(cstring buf) 'int)))
;; resolve symlinks; #f if the path is absent. One binding of realpath(3) for
;; the whole runtime, in java/io.ss, which loads before this file and needs it
;; for File.getCanonicalPath.
(define (nio-realpath fp) (if (win32?) (win32-final-path fp) (jfile-realpath fp)))
(define (nio-mode->perm-set mode)
  (let ((low (bitwise-and mode #o777)))
    (make-perm-set
      (let loop ((os posix-order) (bs posix-bits) (acc '()))
        (cond ((null? os) (reverse acc))
              ((> (bitwise-and low (car bs)) 0) (loop (cdr os) (cdr bs) (cons (make-pfp (car os)) acc)))
              (else (loop (cdr os) (cdr bs) acc)))))))
(let ((files-stat
       (list (cons "getPosixFilePermissions"
                   ;; the mode from one snapshot, honoring NOFOLLOW_LINKS; a path
                   ;; that is not there is the stat's exception, never a default
                   (lambda (p . opts)
                     (nio-posix-view!)
                     (nio-stat-layout-guard! "getPosixFilePermissions")
                     (nio-snap-ref (nio-snapshot (nfp p) (not (nio-opts-nofollow? opts)) (nio-shown p) #f)
                                   "permissions"))))))
  (set! files-accum-chunks (cons files-stat files-accum-chunks)))
;; instance? FileTime
(register-instance-check-arm!
  (lambda (type-sym val)
    (if (and (symbol-t? type-sym) (file-time? val))
        (let ((n (symbol-t-name type-sym)))
          (if (or (string=? n "FileTime") (string=? n "java.nio.file.attribute.FileTime")) #t 'pass))
        'pass)))

;; ---- NOFOLLOW predicates, directory copy, owner, file-attribute perms -------
;; With NOFOLLOW_LINKS a symlink is examined as itself: it is neither a
;; directory nor a regular file, and it "exists" as long as the link is present.
(define (nio-opts-nofollow? args)
  (exists (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "link-option")))
          (npath-spread-args args)))
(let ((files-nofollow
       (list
        (cons "exists" (lambda (p . opts)
                         (let ((fp (nfp p)))
                           (if (and (nio-opts-nofollow? opts) (nio-is-symlink? fp)) #t
                               (if (file-exists? fp) #t #f)))))
        (cons "isDirectory" (lambda (p . opts)
                              (let ((fp (nfp p)))
                                (if (and (nio-opts-nofollow? opts) (nio-is-symlink? fp)) #f
                                    (if (file-directory? fp) #t #f)))))
        (cons "isRegularFile" (lambda (p . opts)
                                (let ((fp (nfp p)))
                                  (if (and (nio-opts-nofollow? opts) (nio-is-symlink? fp)) #f
                                      (if (file-regular? fp) #t #f))))))))
  (set! files-accum-chunks (cons files-nofollow files-accum-chunks)))
(register-host-methods! "user-principal"
  (list (cons "getName" (lambda (self) (jhost-state self)))
        (cons "toString" (lambda (self) (jhost-state self)))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "user-principal")))
                      (lambda (x) (jhost-state x)))

;; PosixFilePermissions/asFileAttribute -> a FileAttribute the create ops apply
;; by chmod after making the entry.
(define (file-attr? x) (and (jhost? x) (string=? (jhost-tag x) "file-attribute")))
;; Its value is an unmodifiable copy of the set, as the JDK's anonymous
;; FileAttribute holds.
(register-class-statics! "java.nio.file.attribute.PosixFilePermissions"
  (list (cons "asFileAttribute"
              (lambda (perms)
                (make-jhost "file-attribute"
                            (apply jolt-hash-set
                                   (posix-perm-set-arg perms
                                    "Cannot invoke \"java.util.Collection.size()\" because \"c\" is null")))))))
(register-host-methods! "file-attribute"
  (list (cons "name" (lambda (self) "posix:permissions"))
        (cons "value" (lambda (self) (jhost-state self)))))
(hashtable-set! jhost-tag->fqn "file-attribute" "java.nio.file.attribute.FileAttribute")


;; java.util.regex.Pattern statics (incl. quote) are registered once in
;; host-static-classes.ss — no per-file copy here.

;; ---- umask-masked create perms, symlink-aware move/copy ---------------------
(define c-umask (jolt-foreign-proc-safe "umask" '(int) 'int))
(define (nio-current-umask) (if c-umask (let ((old (c-umask 0))) (c-umask old) old) 0))
;; chmod a created entry to the requested permission file-attribute, masked by
;; the umask — exactly what java.nio.file's create* do.
;; The mode a create's attributes ask for, the last one winning as in the JDK's
;; UnixFileModeAttribute, for a call that takes the mode directly.
(define (nio-attrs-mode args default)
  (fold-left (lambda (mode a) (if (file-attr? a) (posix-set->mode (jhost-state a)) mode))
             default (npath-spread-args args)))
(define (nio-apply-attrs-umask! fp args)
  (let ((um (nio-current-umask)))
    (when (exists file-attr? (npath-spread-args args))
      (nio-posix-view! "'posix:permissions' not supported as initial attribute"))
    (for-each (lambda (a) (when (and (file-attr? a) c-chmod)
                            (c-chmod fp (bitwise-and (posix-set->mode (jhost-state a)) (bitwise-not um)))))
              (npath-spread-args args))))
(define (nio-parent-of fp)
  (let loop ((i (- (string-length fp) 1)))
    (cond ((< i 0) "") ((char=? (string-ref fp i) #\/) (substring fp 0 i)) (else (loop (- i 1))))))
;; Files.createDirectories, as the JDK writes it. One mkdir of the target first:
;; success, or EEXIST on what is now a directory, is the answer, and EEXIST on
;; anything else is FileAlreadyExistsException naming the path as given. Any
;; other failure climbs to the nearest ancestor that exists -- access(2), where
;; ENOENT means keep climbing and any other errno is raised for that ancestor --
;; and makes each name below it in turn, raising whatever the first one that
;; fails raised. Those paths are absolute, as the JDK's are after toAbsolutePath.
;; mkdirs! here swallowed every error, so a read-only parent answered success
;; with nothing made, and a regular file in the way was FileAlreadyExists where
;; the JDK reports mkdir's ENOTDIR. EEXIST on a directory is fine at every step,
;; so losing a race to make one is not an error.
(define (nio-try-mkdir fp attrs)     ; 0 or mkdir's errno; Windows' other failure is -1
  (let ((mode (nio-attrs-mode attrs #o777)))
    (if c-mkdir
        (io-mkdir fp mode)
        (guard (e (#t (if (file-exists? fp) io-EEXIST -1))) (mkdir fp mode) 0))))
(define (nio-mkdir-checked! fp shown attrs)   ; the JDK's createAndCheckIsDirectory
  (let ((err (nio-try-mkdir fp attrs)))
    (cond ((eqv? err 0) (nio-apply-attrs-umask! fp attrs))
          ((and (eqv? err io-EEXIST) (file-directory? fp)) (void))
          ((eqv? err -1) (nio-fs-call fp (lambda () (mkdir fp)) shown))
          (else (nio-errno-throw shown #f err)))))
;; checkAccess for access(2)'s MODE bits, 0 for existence: 0, or the errno it failed
;; with. Windows answers for existence alone.
(define (nio-access-errno p mode)
  (if (and c-access (not (nio-windows?)))
      (let-values (((r err) (io-call+errno (c-access p mode))))
        (if (= r 0) 0 err))
      (if (file-exists? p) 0 nio-ENOENT)))
(define (nio-up p)                    ; parent directory, "/" above "/x", "" above a root
  (let ((q (nio-parent-of p)))
    (if (and (string=? q "") (fx>? (string-length p) 1) (char=? (string-ref p 0) #\/)) "/" q)))
;; #t when it had to make parents, which Files.createDirectories answers with the
;; absolute path, as the JDK's does once its single create has failed.
(define (nio-create-directories! fp shown attrs)
  (let ((err (nio-try-mkdir fp attrs)))
    (cond
      ((eqv? err 0) (nio-apply-attrs-umask! fp attrs) #f)
      ((eqv? err io-EEXIST) (unless (file-directory? fp) (nio-already-exists shown)) #f)
      (else
       (let ((top (let loop ((q (nio-up fp)))
                    (cond ((string=? q "")
                           (nio-fs-throw "java.nio.file.FileSystemException" fp #f
                                         "Unable to determine if root directory exists"))
                          (else (let ((e (nio-access-errno q 0)))
                                  (cond ((eqv? e 0) q)
                                        ((eqv? e nio-ENOENT) (loop (nio-up q)))
                                        (else (nio-errno-throw q #f e)))))))))
         (for-each (lambda (d) (nio-mkdir-checked! d d attrs))
                   (let loop ((q fp) (acc '()))
                     (if (or (string=? q top) (string=? q "")) acc (loop (nio-up q) (cons q acc)))))
         #t)))))
;; is the dest present as a link (even broken) or a real file?
(define (nio-dest-present? d) (or (file-exists? d) (nio-is-symlink? d)))
;; Make the directory FP with the permission bits MODE, under the umask; a failure is
;; the JDK's exception naming SHOWN. The class comes from mkdir's own errno, as the
;; JDK's does: a stat before the mkdir names EEXIST only for a directory that was
;; already there, and one another process makes between the two comes back a plain
;; FileSystemException, so a createDirectory used as a lock misreads losing it
;; (jolt-lang/jolt#1529). ENOTDIR, a non-directory in the way above, is a
;; FileSystemException on the JVM too. Windows sets no errno, so there EEXIST and
;; ENOENT are named by looking first, and Chez's own failure is translated.
(define (nio-make-directory! fp shown mode)
  (if c-mkdir
      (let ((err (io-mkdir fp mode)))
        (unless (eqv? err 0) (nio-errno-throw shown #f err)))
      (begin
        (when (nio-dest-present? fp) (nio-already-exists shown))
        (let ((parent (nio-parent-of fp)))
          (when (and (not (string=? parent "")) (not (file-exists? parent)))
            (nio-no-such-file shown)))
        (nio-fs-call fp (lambda () (mkdir fp)) shown))))

;; Files.move with ATOMIC_MOVE is one rename(2), as UnixCopyFile.move does: no
;; existence checks first, REPLACE_EXISTING ignored, and an existing target
;; replaced in the same step, so a reader of the target sees the old file or the
;; new one and never neither. The plain move below removes the target and then
;; renames, which left the path missing in between: a reader polling a file
;; replaced 3,000 times this way found it gone 36,880 times in 114,525 reads
;; (jolt-lang/jolt#1531). A failure is named from rename's errno through
;; translateToIOException with both paths, except EXDEV, which is
;; AtomicMoveNotSupportedException rather than a fallback to copy and delete.
;; Windows is MoveFileExW replacing the target (win32-move-replacing!, io.ss), named
;; from the Win32 error as WindowsException.translateToIOException names it. An
;; antivirus scan of a freshly closed file holds it open for a moment and the move
;; then answers ERROR_ACCESS_DENIED, so that alone is retried, as rename-replace!
;; retries it and only while the move could still succeed (jolt-lang/jolt#1263).
(define nio-EXDEV 18)                       ; the same on macOS and Linux
(define c-rename
  (and (not (eq? (sa-os-family) 'windows))
       (jolt-foreign-proc-collect-safe "rename" '(cstring cstring) 'int)))
(define (nio-win-atomic-move! s d shown-s shown-d)
  (let loop ((delays fs-retry-delays-ms))
    (let ((err (win32-move-replacing! s d)))
      (cond
        ((= err 0) (void))
        ((and (= err 5) (pair? delays) (file-exists? s) (not (file-directory? d)))
         (sleep (make-time 'time-duration (* (car delays) 1000000) 0))
         (loop (cdr delays)))
        ((= err 17)                     ; ERROR_NOT_SAME_DEVICE
         (nio-fs-throw "java.nio.file.AtomicMoveNotSupportedException" shown-s shown-d
                       (win32-error-message err)))
        ((memv err '(2 3)) (nio-no-such-file shown-s shown-d)) ; FILE or PATH_NOT_FOUND
        ((memv err '(80 183)) (nio-already-exists shown-s shown-d)) ; FILE or ALREADY_EXISTS
        ((= err 5) (nio-fs-throw "java.nio.file.AccessDeniedException" shown-s shown-d))
        (else (nio-fs-throw "java.nio.file.FileSystemException" shown-s shown-d
                            (win32-error-message err)))))))
(define (nio-atomic-move! s d shown-s shown-d)
  (if (nio-windows?)
      (nio-win-atomic-move! s d shown-s shown-d)
      (nio-posix-atomic-move! s d shown-s shown-d)))
(define (nio-posix-atomic-move! s d shown-s shown-d)
  (let-values (((r err) (io-call+errno (c-rename s d))))
    (unless (= r 0)
      (if (= err nio-EXDEV)
          (nio-fs-throw "java.nio.file.AtomicMoveNotSupportedException" shown-s shown-d
                        (and c-strerror (c-strerror err)))
          (nio-errno-throw shown-s shown-d err)))))
(let ((files-create+move
       (list
        (cons "createDirectory" (lambda (p . attrs)
                                  (let ((fp (nfp p)))
                                    (nio-make-directory! fp (nio-shown p) (nio-attrs-mode attrs #o777))
                                    (nio-apply-attrs-umask! fp attrs) (->path p))))
        ;; CREATE_NEW's open, for the same reason Files/newOutputStream takes it:
        ;; `no-fail` here made createFile TRUNCATE an existing file and return it.
        (cons "createFile" (lambda (p . attrs)
                             (let ((fp (nfp p)))
                               (let ((err (nio-fs-call fp (lambda () (io-create-exclusive fp (nio-attrs-mode attrs #o666))) (nio-shown p))))
                                 (unless (eqv? err 0) (nio-errno-throw (nio-shown p) #f err)))
                               (nio-apply-attrs-umask! fp attrs) (->path p))))
        (cons "createDirectories" (lambda (p . attrs)
                                    (let ((path (->path p)))
                                      (if (nio-create-directories! (nfp p) (nio-shown p) attrs)
                                          ((nio-path-op path "toAbsolutePath") path)
                                          path))))
        (cons "move" (lambda (src dst . opts) (nio-move src dst opts))))))
  (set! files-accum-chunks (cons files-create+move files-accum-chunks)))

;; ---- nofollow timestamps (the link's own mtime, via lstat/lutimes) ----------
(define c-lstat (or (jolt-foreign-proc-collect-safe "lstat$INODE64" '(cstring buf) 'int)
                    (jolt-foreign-proc-collect-safe "lstat" '(cstring buf) 'int)))
(define (nio-stat-buf fp follow?)                ; struct stat of FP, or #f
  (let ((f (if follow? c-stat c-lstat)))
    (and f (nio-stat-layout)
         (let ((buf (make-bytevector 256 0)))
           (and (= 0 (f fp buf)) buf)))))
;; A timespec as the JDK's UnixFileAttributes.toFileTime makes it: whole
;; seconds when there is no fraction, else nanoseconds.
(define (nio-timespec-file-time sec nsec)
  (if (= nsec 0)
      (make-file-time-in sec 1000000000)
      (make-file-time-ns (+ (* sec 1000000000) nsec))))
(define (nio-stat-file-time buf off)
  (nio-timespec-file-time (bytevector-s64-ref buf off (native-endianness))
                          (bytevector-s64-ref buf (+ off 8) (native-endianness))))

;; ---- the access and creation times (jolt-ow0x) --------------------------------
;; The shim used to keep one time per file and answer the mtime for all three,
;; so fs/last-access-time and fs/creation-time were fs/last-modified-time under
;; other names. They are read where the JDK reads them: st_atime, and the birth
;; time from struct stat on macOS, statx(2) on Linux, and GetFileAttributesEx's
;; FILETIMEs on Windows. A host or filesystem with no birth time answers the
;; mtime, which is the JDK's fallback too.
(define c-statx (jolt-foreign-proc-collect-safe "statx" '(int cstring int unsigned-32 buf) 'int))
(define (nio-statx-btime fp follow?)
  ;; statx(AT_FDCWD, fp, AT_SYMLINK_NOFOLLOW?, STATX_BTIME, buf): stx_mask@0
  ;; says whether the filesystem answered, stx_btime@80 is {s64 sec, u32 nsec}.
  (and c-statx (eq? (sa-os-family) 'linux)
       (let ((buf (make-bytevector 256 0)))
         (and (= 0 (c-statx -100 fp (if follow? 0 #x100) #x800 buf))
              (not (= 0 (bitwise-and (bytevector-u32-ref buf 0 (native-endianness)) #x800)))
              (nio-timespec-file-time (bytevector-s64-ref buf 80 (native-endianness))
                                      (bytevector-u32-ref buf 88 (native-endianness)))))))
;; The time NM ("lastModifiedTime", "lastAccessTime" or "creationTime") of FP as
;; a FileTime at the resolution the filesystem keeps — nanoseconds from struct
;; stat / statx, 100ns FILETIME ticks on Windows — through a symbolic link or,
;; FOLLOW? #f, of the link itself. #f when it cannot be read.
(define (nio-read-time fp nm follow?)
  (if (nio-windows?)
      (let ((t (win32-file-times fp follow?)))
        (and t (make-file-time-ns
                (vector-ref t (cond ((string=? nm "creationTime") 0)
                                    ((string=? nm "lastAccessTime") 1)
                                    (else 2))))))
      (let ((lay (nio-stat-layout)))
        (and lay
             (let ((off (cond ((string=? nm "lastAccessTime") (nio-layout-atime-off lay))
                              ((string=? nm "creationTime") (nio-layout-birth-off lay))
                              (else (nio-layout-mtime-off lay)))))
               (if off
                   (let ((buf (nio-stat-buf fp follow?))) (and buf (nio-stat-file-time buf off)))
                   (nio-statx-btime fp follow?)))))))
;; Setting them. utimensat(2) with UTIME_OMIT in the mtime slot moves the access
;; time alone; its constants are per-OS (measured with cc/gcc as above). The
;; creation time is settable on macOS through setattrlist(ATTR_CMN_CRTIME) and on
;; Windows through SetFileTime; Linux has no way to set it and the JDK ignores
;; the set there, so this answers #t without doing anything. Both answer whether
;; the time was set.
(define c-setattrlist (jolt-foreign-proc-collect-safe "setattrlist" '(cstring buf buf size_t unsigned-long) 'int))
;; Each setter takes epoch NANOSECONDS; io.ss set-file-times-ns! is the one
;; utimensat / SetFileTime call for the access and modification times.
(define (nio-set-mtime! fp ns follow?) (set-file-times-ns! fp #f ns follow?))
(define (nio-set-access-time! fp ns follow?) (set-file-times-ns! fp ns #f follow?))
(define (nio-set-creation-time! fp ns follow?)
  (cond ((nio-windows?) (win32-set-file-times! fp ns #f #f follow?))
        ((eq? (sa-os-family) 'macos)
         ;; struct attrlist: bitmapcount=ATTR_BIT_MAP_COUNT(5)@0, commonattr@4;
         ;; the buffer is the one timespec; options FSOPT_NOFOLLOW=1.
         (and c-setattrlist
              (let ((al (make-bytevector 24 0)) (ts (make-bytevector 16 0)))
                (bytevector-u16-set! al 0 5 (native-endianness))
                (bytevector-u32-set! al 4 #x200 (native-endianness))
                (timespec-bytes! ts 0 ns)
                (= 0 (c-setattrlist fp al ts 16 (if follow? 0 1))))))
        (else #t)))
(let ((files-nofollow-time
       (list
        (cons "getLastModifiedTime" (lambda (p . opts)
                                      (nio-snap-ref (nio-snapshot (nfp p) (not (nio-opts-nofollow? opts)) (nio-shown p) #f)
                                                    "lastModifiedTime")))
        (cons "getAttribute" nio-get-attribute))))
  (set! files-accum-chunks (cons files-nofollow-time files-accum-chunks)))

;; java.nio.channels.FileChannel/open. babashka.fs/touch opens one to create a
;; file (CREATE + WRITE) inside with-open; others read and write through it.
;; The channel holds the file open for its lifetime, on a descriptor (POSIX) or a
;; HANDLE (Windows), which is what its locks are taken on.
;; State: #(path native open? readable? writable? file-id mutex waits port append? fifo? lock)
;; PORT is #f until the first read, write or position, then the platform's port
;; on NATIVE as the ops' port entry answers it, #(port size truncate! owns?):
;; OWNS? when closing the port closes NATIVE, which from then on is the only
;; way it is closed (a Chez fd port also closes itself when collected, so a
;; second close of the bare descriptor could close a reused one).
;; WAITS are the lock() kernel waits in flight on helper threads, which a close
;; ends before it closes the descriptor they are waiting on.
;; LOCK is the lock of the file stream whose port this is, or #f (fc-in-stream).
;; NATIVE is the descriptor or HANDLE, an integer the platform's ops below know
;; how to lock and close. The mutex orders close against the lock calls: each
;; lock call runs with it held and the channel seen open, so a close on another
;; thread can't leave one working on a closed descriptor, or on a reused one.
(define (fc-path self) (vector-ref (jhost-state self) 0))
(define (fc-native-of self) (vector-ref (jhost-state self) 1))
(define (fc-open? self) (vector-ref (jhost-state self) 2))
(define (fc-readable? self) (vector-ref (jhost-state self) 3))
(define (fc-writable? self) (vector-ref (jhost-state self) 4))
(define (fc-file-id self) (vector-ref (jhost-state self) 5))
(define (fc-mutex self) (vector-ref (jhost-state self) 6))
(define (fc-waits self) (vector-ref (jhost-state self) 7))
(define (fc-waits-set! self w) (vector-set! (jhost-state self) 7 w))
(define (fc-append? self) (vector-ref (jhost-state self) 9))
;; THUNK with nobody else in the stream whose port the channel works. A call that keeps the
;; stream, as a read of a terminal can, is not waited for: on the JDK the channel's call and
;; the stream's go on side by side. The stream's lock comes before the channel's mutex,
;; since the stream's close closes the channel.
(define (fc-in-stream self thunk)
  (call-with-lock-soon (vector-ref (jhost-state self) 11) thunk #f))
(let ((fc-statics
       (list (cons "open" (lambda (path . opts)
                            (if (nio-path? path)
                                (apply (nio-path-op path "newFileChannel") path opts)
                                (apply nio-host-file-channel path opts)))))))
  (register-class-statics! "FileChannel" fc-statics)
  (register-class-statics! "java.nio.channels.FileChannel" fc-statics))

;; ---- the options, as the JDK reads them -----------------------------------------
;; FileChannel.open(path, OpenOption...) and open(path, Set, FileAttribute...):
;; the options, and the attributes (only the Set form has any).
(define (fc-split-args opts)
  (cond ((null? opts) (values '() '()))
        ((jolt-array? (car opts)) (values (ja->list (car opts)) (cdr opts)))
        ((or (oopt-sym (car opts)) (link-option? (car opts)) (jolt-nil? (car opts)))
         (values opts '()))
        (else (values (seq->list (jolt-seq (car opts))) (cdr opts)))))
(define (link-option? x) (and (jhost? x) (string=? (jhost-tag x) "link-option")))
;; Flags.toFlags (UnixChannelFactory, WindowsChannelFactory): each option a
;; symbol, NOFOLLOW_LINKS 'nofollow-links where the host can honour it. null is
;; NullPointerException; anything else, NOFOLLOW_LINKS on a host that can't, is
;; UnsupportedOperationException with the host's message (UNKNOWN-MSG): Unix
;; names the option, Windows says nothing.
(define (fc-option-syms opts nofollow-ok? unknown-msg)
  (fold-left
    (lambda (acc o)
      (cond ((oopt-sym o) => (lambda (s) (cons s acc)))
            ((and (link-option? o) nofollow-ok?) (cons 'nofollow-links acc))
            ((jolt-nil? o) (throw-jvm 'NullPointerException jolt-nil))
            (else (throw-jvm 'UnsupportedOperationException (unknown-msg o)))))
    '() opts))
(define (fc-posix-unknown-option o)
  (string-append (if (link-option? o) "NOFOLLOW_LINKS" (jolt-str-piece o)) " not supported"))
;; newFileChannel's defaults and checks, before anything touches the disk: with
;; neither READ nor WRITE a channel reads, or writes when APPEND is given; READ
;; with APPEND, and APPEND with TRUNCATE_EXISTING, are IllegalArgumentException.
(define (fc-open-flags opts nofollow-ok? unknown-msg)
  (let* ((syms (fc-option-syms opts nofollow-ok? unknown-msg))
         (syms (if (or (memq 'read syms) (memq 'write syms))
                   syms
                   (cons (if (memq 'append syms) 'write 'read) syms))))
    (when (and (memq 'read syms) (memq 'append syms))
      (throw-jvm 'IllegalArgumentException "READ + APPEND not allowed"))
    (when (and (memq 'append syms) (memq 'truncate-existing syms))
      (throw-jvm 'IllegalArgumentException "APPEND + TRUNCATE_EXISTING not allowed"))
    syms))
;; The JDK's check that a CREATE_NEW path doesn't end in a "." component, which
;; it answers as the file already existing.
(define (fc-dot-name? fp)
  (let ((n (string-length fp)))
    (and (> n 0) (char=? (string-ref fp (- n 1)) #\.)
         (or (= n 1) (memv (string-ref fp (- n 2)) '(#\/ #\\))))))

;; ---- POSIX: open(2), fcntl record locks, close(2) ----------------------------
;; The flags UnixChannelFactory.open builds, offsetof/#define-measured with cc on
;; macOS (arm64, x86_64) and gcc/musl-gcc/clang on Linux amd64, arm64 and bionic
;; arm64: #(O_WRONLY O_RDWR O_APPEND O_CREAT O_TRUNC O_EXCL O_NOFOLLOW O_SYNC O_DSYNC)
;; O_NOFOLLOW is the one that moves between Linux architectures (arm64 has its
;; own); 0 where it isn't known, which is the JDK's own degradation: then
;; NOFOLLOW_LINKS is unsupported and DELETE_ON_CLOSE checks for a link first.
(define (fc-posix-oflags)
  (case (sa-os-family)
    ((macos) '#(1 2 #x8 #x200 #x400 #x800 #x100 #x80 #x400000))
    ((linux) (vector 1 2 #x400 #x40 #x200 #x80
                     (case (sa-arch) ((arm64) #x8000) ((x86-64 i386) #x20000) (else 0))
                     #x101000 #x1000))
    (else #f)))
(define nio-EISDIR 21)                      ; the same on macOS and Linux
(define c-fc-open
  (and (not (nio-windows?))
       (jolt-foreign-proc-collect-safe (__varargs_after 2) "open" '(cstring int int) 'int)))
(define (fc-posix-nofollow?) (let ((o (fc-posix-oflags))) (and o (> (vector-ref o 6) 0))))
;; UnixChannelFactory.open: the descriptor, or the JDK's exception for the errno.
(define (fc-posix-open fp shown syms mode)
  (let* ((o (fc-posix-oflags))
         (on? (lambda (s) (and (memq s syms) #t)))
         (read? (on? 'read)) (write? (on? 'write))
         (follow? (not (and (not (on? 'create-new))
                            (or (on? 'nofollow-links) (on? 'delete-on-close)))))
         (oflags
          (fxior (cond ((and read? write?) (vector-ref o 1)) (write? (vector-ref o 0)) (else 0))
                 (if (and write? (on? 'truncate-existing)) (vector-ref o 4) 0)
                 (if (and write? (on? 'append)) (vector-ref o 2) 0)
                 (cond ((and write? (on? 'create-new)) (fxior (vector-ref o 3) (vector-ref o 5)))
                       ((and write? (on? 'create)) (vector-ref o 3))
                       (else 0))
                 (if follow? 0 (vector-ref o 6))
                 (if (on? 'dsync) (vector-ref o 8) 0)
                 (if (on? 'sync) (vector-ref o 7) 0))))
    (when (and write? (on? 'create-new) (fc-dot-name? fp))
      (nio-errno-throw shown #f nio-EEXIST))
    (when (and (not follow?) (= 0 (vector-ref o 6)) (on? 'delete-on-close) (nio-is-symlink? fp))
      (throw-jvm 'IOException "DELETE_ON_CLOSE specified and file is a symbolic link"))
    (let-values (((fd err) (io-call+errno (c-fc-open fp oflags mode))))
      (when (< fd 0)
        (cond ((and (on? 'create-new) (= err nio-EISDIR)) (nio-errno-throw shown #f nio-EEXIST))
              ((and (not follow?) (= err io-ELOOP))
               (throw-jvm 'IOException
                          (string-append (if c-strerror (c-strerror err) "Too many levels of symbolic links")
                                         " (NOFOLLOW_LINKS specified)")))
              (else (nio-errno-throw shown #f err))))
      ;; DELETE_ON_CLOSE unlinks as the channel opens, best effort, as the JDK
      ;; does on Unix (and the stream opens here, nio-delete-on-close!).
      (when (on? 'delete-on-close) (guard (_ (#t #f)) (delete-file fp)))
      fd)))
(define (fc-posix-close! fd) (when c-close-fd (c-close-fd fd)))
;; FileChannel.size is the descriptor's st_size, which outlives a DELETE_ON_CLOSE
;; unlink and a rename. lseek to the end answers it without struct stat (glibc
;; before 2.33 exports no fstat), and the offset goes back where it was.
(define c-fc-lseek
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "lseek" '(int integer-64 int) 'integer-64)))
(define (fc-posix-size fd fp)
  (if c-fc-lseek
      (let* ((here (c-fc-lseek fd 0 1)) (end (c-fc-lseek fd 0 2)))   ; SEEK_CUR, SEEK_END
        (when (>= here 0) (c-fc-lseek fd here 0))                   ; SEEK_SET
        (if (>= end 0) end (nio-size fp)))
      (nio-size fp)))

;; A lock is a POSIX record lock (fcntl F_SETLK on struct flock), which is what
;; OpenJDK takes on Unix, so it excludes other processes, a JVM's included.
;; Record locks belong to the process, not the descriptor: a second lock from
;; this process over the same bytes would simply merge with the first, and
;; closing ANY descriptor on the file drops every lock the process holds there.
;; So, as the JDK does in FileLockTable, the process keeps its own table of the
;; locks it holds per file, and a request overlapping one of them, through any
;; channel, is OverlappingFileLockException rather than a second kernel lock.
;;
;; struct flock and the constants, measured as the open flags above:
;;   #(sizeof l_start@ l_len@ l_type@ l_whence@ F_SETLK F_RDLCK F_WRLCK F_UNLCK EAGAIN F_SETLKW)
;; EACCES (13) and EINTR (4) are the same on all of them. Bionic arm64 is glibc
;; arm64's layout (both are the kernel's asm-generic struct). A function rather
;; than a constant so a saved image never carries the build host's answer.
(define (nio-flock-layout)
  (case (sa-os-family)
    ((macos) '#(24 0 8 20 22 8 1 3 2 35 9))
    ((linux) (and (memq (sa-arch) '(x86-64 arm64)) '#(32 8 16 0 2 6 0 1 2 11 7)))
    (else #f)))
;; F_SETLKW, the waiting lock, is the same call made __collect_safe, so the
;; collector runs while it waits: it runs on a helper thread (fc-posix-lock-wait)
;; with the struct in foreign memory, where a collection cannot move it.
(define c-fcntl-flock-wait
  (and (not (nio-windows?))
       (jolt-foreign-proc-collect-safe (__varargs_after 2) "fcntl" '(int int void*) 'int)))
(define c-fcntl-flock
  (and (not (nio-windows?))
       (jolt-foreign-proc-safe (__varargs_after 2) "fcntl" '(int int u8*) 'int)))
;; One F_SETLK over [start, start+size), the JDK's Long.MAX_VALUE meaning to the
;; end of the file and past it (l_len 0). KIND is 'shared, 'exclusive or
;; 'unlock. #t when it was granted, #f when another process holds a conflicting
;; lock; any other failure throws.
(define (fc-posix-lock! fd kind start size)
  (let* ((lay (nio-flock-layout))
         (bv (make-bytevector (vector-ref lay 0) 0))
         (e (native-endianness)))
    (bytevector-s64-set! bv (vector-ref lay 1) start e)
    (bytevector-s64-set! bv (vector-ref lay 2) (if (= size #x7FFFFFFFFFFFFFFF) 0 size) e)
    (bytevector-s16-set! bv (vector-ref lay 3)
                         (vector-ref lay (case kind ((shared) 6) ((exclusive) 7) (else 8))) e)
    (bytevector-s16-set! bv (vector-ref lay 4) 0 e)          ; SEEK_SET
    (let retry ()
      (let-values (((r err) (io-call+errno (c-fcntl-flock fd (vector-ref lay 5) bv))))
        (cond ((= r 0) #t)
              ((= err 4) (retry))
              ((or (= err (vector-ref lay 9)) (= err 13)) #f)
              (else (throw-jvm 'IOException (if c-strerror (c-strerror err) "fcntl failed"))))))))
(define (fc-posix-can-lock?) (and c-fcntl-flock (nio-flock-layout) #t))
;; lock(): one F_SETLKW on the helper thread OP runs on (concurrency.ss
;; jolt-offload-start!). 'granted, 'cancelled when the waiter gave up (an
;; interrupt, a close) and its signal ended the wait, or the errno.
(define (fc-posix-lock-wait fd kind start size op)
  (let* ((lay (nio-flock-layout))
         (p (sa-foreign-alloc (vector-ref lay 0))))
    (do ((i 0 (+ i 1))) ((= i (vector-ref lay 0))) (sa-foreign-set! 'unsigned-8 p i 0))
    (sa-foreign-set! 'integer-64 p (vector-ref lay 1) start)
    (sa-foreign-set! 'integer-64 p (vector-ref lay 2) (if (= size #x7FFFFFFFFFFFFFFF) 0 size))
    (sa-foreign-set! 'integer-16 p (vector-ref lay 3)
                     (vector-ref lay (case kind ((shared) 6) (else 7))))
    (sa-foreign-set! 'integer-16 p (vector-ref lay 4) 0)       ; SEEK_SET
    (let ((r (let retry ()
               (if (jolt-offload-cancelled? op)
                   'cancelled
                   (let-values (((r err) (io-call+errno (c-fcntl-flock-wait fd (vector-ref lay 10) p))))
                     (cond ((= r 0) 'granted)
                           ((= err 4) (retry))                  ; EINTR: cancelled, or a stray signal
                           (else err)))))))
      (sa-foreign-free p)
      r)))
(define (fc-posix-can-wait?) (and c-fcntl-flock-wait (fc-posix-can-lock?) (jolt-offload-available?) #t))
(define (fc-posix-error-message err) (if c-strerror (c-strerror err) "fcntl failed"))
;; What identifies the file for the in-process lock table: the (st_dev, st_ino)
;; pair, so two paths to one file (a hard link, a symlink, a relative spelling)
;; share their locks, as the JDK's FileLockTable keys them (FileKey.create(fd)).
;; fstat of the descriptor, which a DELETE_ON_CLOSE unlink or a rename doesn't
;; change; the path where fstat isn't bound (glibc before 2.33), and the path
;; string where stat can't answer either. struct stat is stat's (nio-stat-layout).
(define c-fc-fstat
  (and (not (nio-windows?))
       (or (jolt-foreign-proc-safe "fstat$INODE64" '(int u8*) 'int)
           (jolt-foreign-proc-safe "fstat" '(int u8*) 'int))))
(define (fc-posix-file-id fd fp)
  (let ((buf (or (and c-fc-fstat (nio-stat-layout)
                      (let ((b (make-bytevector 256 0))) (and (= 0 (c-fc-fstat fd b)) b)))
                 (nio-stat-buf fp #t))))
    (if buf
        (cons (nio-layout-dev-ref (nio-stat-layout) buf) (bytevector-u64-ref buf 8 (native-endianness)))
        fp)))

;; ---- Windows: CreateFileW, LockFileEx, CloseHandle ---------------------------
;; WindowsChannelFactory.open and the JDK's Windows FileDispatcherImpl. The
;; channel owns a HANDLE rather than a C runtime descriptor, so nothing here
;; depends on which msvcrt or ucrt answered (process.ss's handle ports, for the
;; same reason). Every entry is resolved lazily (define-win32-proc), so a POSIX
;; build never looks one up and a missing one degrades instead of aborting boot.
(define-win32-proc win32-lock-file-ex
  "kernel32.dll" "LockFileEx" (iptr unsigned-32 unsigned-32 unsigned-32 unsigned-32 u8*) int)
(define-win32-proc win32-unlock-file-ex
  "kernel32.dll" "UnlockFileEx" (iptr unsigned-32 unsigned-32 unsigned-32 u8*) int)
(define-win32-proc win32-get-file-size-ex
  "kernel32.dll" "GetFileSizeEx" (iptr u8*) int)
(define-win32-proc win32-device-io-control
  "kernel32.dll" "DeviceIoControl" (iptr unsigned-32 void* unsigned-32 void* unsigned-32 u8* void*) int)
(define-win32-proc win32-get-overlapped-result
  "kernel32.dll" "GetOverlappedResult" (iptr u8* u8* int) int)
(define-win32-proc win32-set-end-of-file
  "kernel32.dll" "SetEndOfFile" (iptr) int)
(define-win32-proc win32-get-file-information-by-handle
  "kernel32.dll" "GetFileInformationByHandle" (iptr u8*) int)
(define-win32-proc win32-get-file-information-by-handle-ex
  "kernel32.dll" "GetFileInformationByHandleEx" (iptr int u8* unsigned-32) int)
(define win32-GENERIC-READ               #x80000000)
(define win32-GENERIC-WRITE              #x40000000)
(define win32-CREATE-NEW                 1)
(define win32-OPEN-ALWAYS                4)
(define win32-TRUNCATE-EXISTING          5)
(define win32-FILE-ATTRIBUTE-NORMAL      #x80)
(define win32-FILE-FLAG-WRITE-THROUGH    #x80000000)
(define win32-FILE-FLAG-DELETE-ON-CLOSE  #x04000000)
(define win32-FILE-FLAG-OPEN-REPARSE-PT  #x00200000)
(define win32-LOCKFILE-FAIL-IMMEDIATELY  1)
(define win32-LOCKFILE-EXCLUSIVE-LOCK    2)
(define win32-ERROR-LOCK-VIOLATION       33)
(define win32-ERROR-IO-PENDING           997)
(define win32-FSCTL-SET-SPARSE           #x900C4)
(define win32-ERROR-NOT-LOCKED           158)
(define win32-IO-REPARSE-TAG-SYMLINK     #xA000000C)
;; A Win32 call and its GetLastError, read with interrupts off so a collect
;; rendezvous can't overwrite it first (win32-move-replacing!, io.ss). OK? says
;; which results succeeded.
(define (fc-win32-call ok? thunk)
  (let ((last-error (win32-get-last-error)))
    (disable-interrupts)
    (let* ((r (thunk)) (err (if (ok? r) 0 (if last-error (last-error) 0))))
      (enable-interrupts)
      (values r err))))
;; WindowsException.translateToIOException for a file operation's error.
(define (fc-win32-throw shown err)
  (cond ((memv err '(2 3)) (nio-no-such-file shown))          ; FILE or PATH_NOT_FOUND
        ((memv err '(80 183)) (nio-already-exists shown))     ; FILE or ALREADY_EXISTS
        ((= err 5) (nio-fs-throw "java.nio.file.AccessDeniedException" shown))
        (else (nio-fs-throw "java.nio.file.FileSystemException" shown #f (win32-error-message err)))))
(define (fc-win32-symlink? h)
  (let ((f (win32-get-file-information-by-handle-ex)) (buf (make-bytevector 8 0)))
    (and f (not (= 0 (f h 9 buf 8))) ; FileAttributeTagInfo: attributes, reparse tag
         (not (= 0 (bitwise-and (bytevector-u32-ref buf 0 (endianness little)) #x400)))
         (= (bytevector-u32-ref buf 4 (endianness little)) win32-IO-REPARSE-TAG-SYMLINK))))
(define (fc-win32-open fp shown syms mode)
  (let* ((on? (lambda (s) (and (memq s syms) #t)))
         (create (win32-create-file-w))
         (close (win32-close-handle))
         (write? (on? 'write))
         (truncate-after? (and write? (not (on? 'create-new)) (on? 'create) (on? 'truncate-existing)))
         (disposition (cond ((not write?) win32-OPEN-EXISTING)
                            ((on? 'create-new) win32-CREATE-NEW)
                            ((on? 'create) win32-OPEN-ALWAYS)
                            ((on? 'truncate-existing) win32-TRUNCATE-EXISTING)
                            (else win32-OPEN-EXISTING)))
         (follow? (not (and (not (= disposition win32-CREATE-NEW))
                            (or (on? 'nofollow-links) (on? 'delete-on-close)))))
         (flags (bitwise-ior win32-FILE-ATTRIBUTE-NORMAL
                             (if (= disposition win32-CREATE-NEW) win32-FILE-FLAG-OPEN-REPARSE-PT 0)
                             (if (or (on? 'sync) (on? 'dsync)) win32-FILE-FLAG-WRITE-THROUGH 0)
                             (if (on? 'delete-on-close) win32-FILE-FLAG-DELETE-ON-CLOSE 0)
                             (if follow? 0 win32-FILE-FLAG-OPEN-REPARSE-PT)))
         (access (bitwise-ior (if (on? 'read) win32-GENERIC-READ 0) (if write? win32-GENERIC-WRITE 0))))
    (unless (and create close)
      (throw-jvm 'UnsupportedOperationException "FileChannel needs CreateFileW"))
    (let-values (((h err) (win32-with-path-wstr fp
                            (lambda (w)
                              (fc-win32-call (lambda (h) (not (= h win32-INVALID-HANDLE-VALUE)))
                                (lambda () (create w access win32-FILE-SHARE-ALL 0 disposition flags 0)))))))
      (when (= h win32-INVALID-HANDLE-VALUE) (fc-win32-throw shown err))
      (when (and (not follow?) (fc-win32-symlink? h))
        (close h)
        (throw-jvm 'IOException "File is symbolic link"))
      ;; CREATE + TRUNCATE_EXISTING: OPEN_ALWAYS, then truncate; a failure on a
      ;; file that is already empty is ignored, as the JDK ignores it
      (when truncate-after?
        (let ((set-eof (win32-set-end-of-file)))
          (let-values (((r err) (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (set-eof h)))))
            (when (and (= r 0) (not (eqv? 0 (guard (_ (#t #f)) (fc-win32-size h fp)))))
              (close h)
              (fc-win32-throw shown err)))))
      ;; SPARSE is a hint, taken on a file this open created and ignored if it fails
      (when (and (= disposition win32-CREATE-NEW) (on? 'sparse))
        (let ((ioctl (win32-device-io-control)))
          (when ioctl
            (guard (_ (#t #f)) (ioctl h win32-FSCTL-SET-SPARSE 0 0 0 0 (make-bytevector 4 0) 0)))))
      h)))
(define (fc-win32-size h fp)
  (let ((f (win32-get-file-size-ex)) (buf (make-bytevector 8 0)))
    (if (and f (not (= 0 (f h buf))))
        (bytevector-s64-ref buf 0 (endianness little))
        (nio-size fp))))
(define (fc-win32-close! h) (let ((close (win32-close-handle))) (when close (close h))))
;; LockFileEx with LOCKFILE_FAIL_IMMEDIATELY, as the JDK's lock0 for a tryLock:
;; ERROR_LOCK_VIOLATION means held. The range is the JDK's position and size as
;; given (Long.MAX_VALUE stays a count, not "to the end"), split into the
;; OVERLAPPED's Offset/OffsetHigh and the two count words.
(define (fc-win32-overlapped start)
  (let* ((off (if (= 8 (sa-foreign-sizeof 'void*)) 16 8))
         (o (make-bytevector (+ off 16) 0)))
    (bytevector-u32-set! o off (bitwise-and start #xFFFFFFFF) (endianness little))
    (bytevector-u32-set! o (+ off 4) (bitwise-arithmetic-shift-right start 32) (endianness little))
    o))
;; A call that answered ERROR_IO_PENDING finishes through GetOverlappedResult,
;; as lock0/release0 do; the error that settles it is the one returned.
(define (fc-win32-settle h o r err)
  (if (and (= r 0) (= err win32-ERROR-IO-PENDING))
      (let ((wait (win32-get-overlapped-result)))
        (if wait
            (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (wait h o (make-bytevector 4 0) 1)))
            (values r err)))
      (values r err)))
(define (fc-win32-lock! h kind start size)
  (let ((lo (bitwise-and size #xFFFFFFFF)) (hi (bitwise-arithmetic-shift-right size 32))
        (o (fc-win32-overlapped start)))
    (if (eq? kind 'unlock)
        (let ((unlock (win32-unlock-file-ex)))
          (let*-values (((r0 err0) (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (unlock h 0 lo hi o))))
                        ((r err) (fc-win32-settle h o r0 err0)))
            (when (and (= r 0) (not (= err win32-ERROR-NOT-LOCKED)))
              (throw-jvm 'IOException (win32-error-message err)))
            #t))
        (let ((lock (win32-lock-file-ex))
              (flags (bitwise-ior win32-LOCKFILE-FAIL-IMMEDIATELY
                                  (if (eq? kind 'exclusive) win32-LOCKFILE-EXCLUSIVE-LOCK 0))))
          (let*-values (((r0 err0) (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (lock h flags 0 lo hi o))))
                        ((r err) (fc-win32-settle h o r0 err0)))
            (cond ((not (= r 0)) #t)
                  ((= err win32-ERROR-LOCK-VIOLATION) #f)
                  (else (throw-jvm 'IOException (win32-error-message err)))))))))
(define (fc-win32-can-lock?) (and (win32-lock-file-ex) (win32-unlock-file-ex) #t))
;; lock(): LockFileEx without LOCKFILE_FAIL_IMMEDIATELY on the helper thread, as
;; the JDK's lock0 with block; __collect_safe, and its OVERLAPPED in foreign
;; memory. A close or an interrupt cancels it with CancelSynchronousIo
;; (ERROR_OPERATION_ABORTED).
;;
;; The error is Chez's __get_last_error capture, taken as the call returns: a
;; GetLastError read afterwards, even with interrupts off, came back 0 on a real
;; Windows runner once the collect-safe call had reactivated the thread. Built
;; at run time (eval), as ffi.ss builds its variadic captures, so no literal
;; entry reaches a boot file.
(define (fc-win32-capture-proc name args)
  (and (win32?)
       (begin
         (win32-load-lib! "kernel32.dll")
         (and (sa-foreign-entry? name)
              (guard (e (#t #f))
                (eval (list 'foreign-procedure '__get_last_error '__collect_safe name args 'int)))))))
(define-win32-memo win32-lock-file-ex-wait
  (fc-win32-capture-proc "LockFileEx" '(iptr unsigned-32 unsigned-32 unsigned-32 unsigned-32 void*)))
(define-win32-memo win32-get-overlapped-result-wait
  (fc-win32-capture-proc "GetOverlappedResult" '(iptr void* void* int)))
(define win32-ERROR-OPERATION-ABORTED 995)
(define (fc-win32-lock-wait h kind start size op)
  (let* ((lock (win32-lock-file-ex-wait))
         (bv (fc-win32-overlapped start))
         (n (bytevector-length bv))
         (o (sa-foreign-alloc n))
         (count (sa-foreign-alloc 4))
         (flags (if (eq? kind 'exclusive) win32-LOCKFILE-EXCLUSIVE-LOCK 0))
         (lo (bitwise-and size #xFFFFFFFF)) (hi (bitwise-arithmetic-shift-right size 32)))
    (sa-foreign-bytes-set! o bv n)
    (let ((r (let retry ()
               (if (jolt-offload-cancelled? op)
                   'cancelled
                   (let-values (((r err) (lock h flags 0 lo hi o)))
                     (cond ((not (= r 0)) 'granted)
                           ((= err win32-ERROR-IO-PENDING)
                            (let-values (((r err) ((win32-get-overlapped-result-wait) h o count 1)))
                              (cond ((not (= r 0)) 'granted)
                                    ((memv err (list 0 win32-ERROR-OPERATION-ABORTED)) (retry))
                                    (else err))))
                           ;; cancelled (the flag decides, at the top), or no error
                           ;; to report: ask again
                           ((memv err (list 0 win32-ERROR-OPERATION-ABORTED)) (retry))
                           (else err)))))))
      (sa-foreign-free o)
      (sa-foreign-free count)
      r)))
(define (fc-win32-can-wait?)
  (and (win32-lock-file-ex-wait) (fc-win32-can-lock?) (jolt-offload-available?) #t))
;; The JDK's Windows FileKey: the volume serial number and the file index, from
;; BY_HANDLE_FILE_INFORMATION (dwVolumeSerialNumber@28, nFileIndexHigh@44,
;; nFileIndexLow@48). The path where the handle can't answer.
(define (fc-win32-file-id h fp)
  (let ((f (win32-get-file-information-by-handle)) (buf (make-bytevector 52 0)))
    (if (and f (not (= 0 (f h buf))))
        (cons (bytevector-u32-ref buf 28 (endianness little))
              (+ (* (bytevector-u32-ref buf 44 (endianness little)) #x100000000)
                 (bytevector-u32-ref buf 48 (endianness little))))
        fp)))

;; ---- a stream or byte channel on the channel's descriptor or HANDLE ----------
;; Files/newInputStream, newOutputStream and newByteChannel are a channel
;; underneath on the JDK (Channels.newInputStream over newByteChannel), so the
;; ones that need what only the channel's open does -- DELETE_ON_CLOSE, which is
;; FILE_FLAG_DELETE_ON_CLOSE on Windows and an unlink after open(2) on Unix --
;; open through the channel's ops (nio-native-port) and put a port on what that
;; open hands back. MODE is 'input, 'output or 'input/output. The answer is
;; #(port size truncate!): SIZE takes the port, TRUNCATE! the port and a length.
;;
;; POSIX: Chez's own port on the descriptor. A directory opens for reading and
;; fails at the first read, as nio-directory-input-port has it; SYNC / DSYNC are
;; already O_SYNC / O_DSYNC on the descriptor, and an output stream also syncs
;; each call (nio-sync-port), as it does on the plain open. An output stream is
;; unbuffered, as the JDK's is.
(define (fc-posix-port fd mode syms fp)
  (let ((port (case mode
                ((input) (if (file-directory? fp)
                             (begin (fc-posix-close! fd) (nio-directory-input-port))
                             (open-fd-input-port fd)))
                ((output) (open-fd-output-port fd (buffer-mode none)))
                (else (open-fd-input/output-port fd)))))
    (vector (cond ((not (eq? mode 'output)) port)
                  ((memq 'sync syms) (nio-sync-port port fp "SYNC"))
                  ((memq 'dsync syms) (nio-sync-port port fp "DSYNC"))
                  (else port))
            file-length
            set-port-length!
            fd)))

;; Windows: a custom port reading and writing the HANDLE with ReadFile and
;; WriteFile, positioned by SetFilePointerEx, closed by CloseHandle (which is
;; when FILE_FLAG_DELETE_ON_CLOSE deletes the file). The calls are synchronous
;; on a file HANDLE, so they don't wait on anything but the disk. APPEND writes
;; at the OVERLAPPED offset 0xFFFFFFFF:0xFFFFFFFF, the end of the file at the
;; moment of the write, which is how the JDK's write0 appends. SYNC / DSYNC are
;; FILE_FLAG_WRITE_THROUGH on the HANDLE. The output port is unbuffered, so each
;; write reaches it when it is made.
(define-win32-proc win32-read-file
  "kernel32.dll" "ReadFile" (iptr u8* unsigned-32 u8* u8*) int)
(define-win32-proc win32-write-file
  "kernel32.dll" "WriteFile" (iptr u8* unsigned-32 u8* u8*) int)
(define-win32-proc win32-set-file-pointer-ex
  "kernel32.dll" "SetFilePointerEx" (iptr integer-64 u8* unsigned-32) int)
(define win32-FILE-BEGIN   0)
(define win32-FILE-CURRENT 1)
(define (fc-win32-seek! h offset how)
  (let ((seek (win32-set-file-pointer-ex)) (buf (make-bytevector 8 0)))
    (let-values (((r err) (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (seek h offset buf how)))))
      (when (= r 0) (throw-jvm 'IOException (win32-error-message err)))
      (bytevector-s64-ref buf 0 (endianness little)))))
(define (fc-win32-port h mode syms fp)
  (let ((read-file (win32-read-file)) (write-file (win32-write-file))
        (set-eof (win32-set-end-of-file))
        (append? (and (memq 'append syms) #t))
        (count (make-bytevector 4 0)))
    (unless (and read-file write-file set-eof (win32-set-file-pointer-ex))
      (throw-jvm 'UnsupportedOperationException "a file stream needs ReadFile, WriteFile and SetFilePointerEx"))
    (letrec*
        ((io-fail (lambda (err) (throw-jvm 'IOException (win32-error-message err))))
         ;; ReadFile into a scratch buffer, since Chez may hand a START inside
         ;; the caller's own bytevector; 0 bytes from a synchronous read is EOF
         (read! (lambda (bv start n)
                  (let ((buf (make-bytevector (min n 65536))))
                    (let-values (((r err) (fc-win32-call (lambda (r) (not (= r 0)))
                                            (lambda () (read-file h buf (bytevector-length buf) count #f)))))
                      (when (= r 0) (io-fail err))
                      (let ((got (bytevector-u32-ref count 0 (endianness little))))
                        (bytevector-copy! buf 0 bv start got)
                        got)))))
         (write! (lambda (bv start n)
                   (let ((src (if (= start 0) bv
                                  (let ((b (make-bytevector n))) (bytevector-copy! bv start b 0 n) b)))
                         (at (and append?
                                  (let* ((o (fc-win32-overlapped 0)) (off (- (bytevector-length o) 16)))
                                    (bytevector-u32-set! o off #xFFFFFFFF (endianness little))
                                    (bytevector-u32-set! o (+ off 4) #xFFFFFFFF (endianness little))
                                    o))))
                     (let-values (((r err) (fc-win32-call (lambda (r) (not (= r 0)))
                                             (lambda () (write-file h src n count at)))))
                       (when (= r 0) (io-fail err))
                       (bytevector-u32-ref count 0 (endianness little))))))
         (get-position (lambda () (fc-win32-seek! h 0 win32-FILE-CURRENT)))
         (set-position! (lambda (pos) (fc-win32-seek! h pos win32-FILE-BEGIN)))
         (close (lambda () (fc-win32-close! h)))
         (port (case mode
                 ((input) (make-custom-binary-input-port fp read! get-position set-position! close))
                 ((output) (parameterize ((custom-port-buffer-size 1))
                             (make-custom-binary-output-port fp write! get-position set-position! close)))
                 (else (make-custom-binary-input/output-port
                        fp read! write! get-position set-position! close)))))
      (port-probe! port 'size (lambda () (fc-win32-size h fp)))   ; available, skip (io-streams.ss)
      (vector port
              (lambda (port) (fc-win32-size h fp))
              ;; SetEndOfFile cuts at the file pointer, so move it there and back
              (lambda (port size)
                (let ((here (port-position port)))
                  (fc-win32-seek! h size win32-FILE-BEGIN)
                  (let-values (((r err) (fc-win32-call (lambda (r) (not (= r 0))) (lambda () (set-eof h)))))
                    (set-port-position! port here)
                    (when (= r 0) (io-fail err)))))
              h))))

;; What names the file a PATH leads to, as file-id names an open file's: #f when
;; nothing is there, or this host has no struct stat to ask. FOLLOW? #f asks about a
;; symbolic link itself.
(define (fc-posix-path-id fp follow?)
  (let ((buf (nio-stat-buf fp follow?)))
    (and buf (cons (nio-layout-dev-ref (nio-stat-layout) buf)
                   (bytevector-u64-ref buf 8 (native-endianness))))))
(define (fc-win32-path-id fp follow?)
  (win32-with-attr-handle fp 0 follow? (lambda (h) (fc-win32-file-id h #f))))

;; The platform seam: #(open close! lock! can-lock? file-id nofollow? size
;; unknown-option-message port lock-wait can-wait? error-message path-id), one vector
;; per host, chosen once per call rather than branched on in the shared code
;; below.
(define fc-posix-ops
  (vector fc-posix-open fc-posix-close! fc-posix-lock! fc-posix-can-lock? fc-posix-file-id fc-posix-nofollow?
          fc-posix-size fc-posix-unknown-option fc-posix-port fc-posix-lock-wait fc-posix-can-wait?
          fc-posix-error-message fc-posix-path-id))
(define fc-win32-ops
  (vector fc-win32-open fc-win32-close! fc-win32-lock! fc-win32-can-lock? fc-win32-file-id (lambda () #t)
          fc-win32-size (lambda (o) jolt-nil) fc-win32-port fc-win32-lock-wait fc-win32-can-wait?
          win32-error-message fc-win32-path-id))
(define (fc-ops) (if (nio-windows?) fc-win32-ops fc-posix-ops))
(define (fc-native-close! n) ((vector-ref (fc-ops) 1) n))
(define (fc-native-lock! n kind start size) ((vector-ref (fc-ops) 2) n kind start size))
(define (fc-native-can-lock?) ((vector-ref (fc-ops) 3)))

;; Flags.toFlags for a stream or byte channel's options, the channel's checks
;; and its read-by-default included (fc-open-flags). EXTRA goes in front, as
;; newOutputStream adds WRITE to the caller's options.
(define (nio-channel-syms opts . extra)
  (let ((ops (fc-ops)))
    (fc-open-flags (append extra (npath-spread-args opts)) ((vector-ref ops 5)) (vector-ref ops 7))))
;; Open FP the way FileChannel/open does, then put a MODE port on it:
;; #(port size truncate! native) as the ops' port entry answers, NATIVE being the
;; descriptor or HANDLE under the port. PERMS are the permission bits of a file the
;; open creates, under the umask.
(define (nio-native-port fp shown syms mode . perms)
  (let* ((ops (fc-ops))
         (native ((vector-ref ops 0) fp shown syms (if (pair? perms) (car perms) #o666))))
    (guard (e (#t (guard (_ (#t #f)) ((vector-ref ops 1) native)) (raise e)))
      ((vector-ref ops 8) native mode syms fp))))
;; The options only the channel's open can honour: DELETE_ON_CLOSE, and
;; NOFOLLOW_LINKS (O_NOFOLLOW, or FILE_FLAG_OPEN_REPARSE_POINT and a check of
;; what it opened). A Files open with either goes through nio-native-port.
(define (nio-channel-open? opts)
  (or (nio-opts-have? opts oopt-sym 'delete-on-close) (nio-opts-nofollow? opts)))

;; A channel collected without being closed gives its descriptor back here, as
;; the JDK's cleaner does. Drained at each open, which is when the process is
;; about to want one, the way process.ss drains its pipe guardian at each spawn;
;; the drain holds a lock because dequeuing from a guardian from two threads at
;; once is not safe. A channel holding locks is never collected: each lock is in
;; the process's table and names its channel.
(define fc-guardian (make-guardian))
(define fc-guardian-mu (make-mutex))
(define (fc-collect-unclosed!)
  (let loop ()
    (let ((st (jolt-with-mutex fc-guardian-mu (fc-guardian))))
      (when st
        (when (vector-ref st 2)
          (vector-set! st 2 #f)
          (guard (_ (#t #f)) (fc-state-close-native! st)))
        (loop)))))

(define (nio-host-file-channel path . opts)
  (fc-collect-unclosed!)
  (let-values (((options attrs) (fc-split-args opts)))
    (when (exists file-attr? (npath-spread-args attrs))
      (nio-posix-view! "'posix:permissions' not supported as initial attribute"))
    (let* ((ops (fc-ops))
           (syms (fc-open-flags options ((vector-ref ops 5)) (vector-ref ops 7)))
           (fp (nfp path))
           (shown (nio-shown path))
           (native ((vector-ref ops 0) fp shown syms (nio-attrs-mode attrs #o666))))
      ;; the descriptor is the channel's from here; anything that throws before
      ;; the channel exists gives it back
      (guard (e (#t (guard (_ (#t #f)) ((vector-ref ops 1) native)) (raise e)))
        (let* ((id ((vector-ref ops 4) native fp))
               (st (vector fp native #t (and (memq 'read syms) #t) (and (memq 'write syms) #t)
                           id (make-mutex) '() #f (and (memq 'append syms) #t)
                           (and (not (nio-windows?)) (fc-posix-stream? native)) #f))
               (ch (make-jhost "file-channel" st)))
          (fc-guardian ch st)
          ch)))))
(hashtable-set! (nio-provider-path-ops default-nio-provider) "newFileChannel" nio-host-file-channel)

;; FileChannel.getChannel on a FileInputStream, FileOutputStream or
;; RandomAccessFile: POSIX shares the stream's own port and descriptor, so the
;; channel and the stream see one position and closing the channel closes the
;; stream, as they do on the JVM. A host without a descriptor shares a channel
;; opened on the same path instead.
(define (nio-file-channel-closed path)
  (let* ((np (make-nio-path (or path "")))
         (fp (nfp np)))
    (make-jhost "file-channel"
                (vector fp -1 #f #f #f #f (make-mutex) '() #f #f #f #f))))
(define (nio-file-channel-on-port port path readable? writable? append? lock)
  (let ((fd (and (not (nio-windows?))
                 (guard (_ (#t #f)) (port-file-descriptor port)))))
    (if (and (integer? fd) (>= fd 0))
        (let* ((np (make-nio-path (or path "")))
               (fp (nfp np))
               (ops (fc-ops))
               (id ((vector-ref ops 4) fd fp))
               (st (vector fp fd #t readable? writable? id (make-mutex) '() #f
                           (and append? #t)
                           (and (not (nio-windows?)) (fc-posix-stream? fd)) lock))
               (ch (make-jhost "file-channel" st)))
          (vector-set! st 8 (vector port file-length set-port-length! #t))
          ch)
        (let ((opts (append (if readable? (list (make-oopt 'read)) '())
                            (if writable? (list (make-oopt 'write)) '())
                            (if append? (list (make-oopt 'append)) '()))))
          (apply nio-host-file-channel (make-nio-path (or path "")) opts)))))

;; ---- FileChannel.lock / tryLock -----------------------------------------------
;; State: #(channel position size shared? valid?)
(define (fl-channel l) (vector-ref (jhost-state l) 0))
(define (fl-position l) (vector-ref (jhost-state l) 1))
(define (fl-size l) (vector-ref (jhost-state l) 2))
(define (fl-shared? l) (vector-ref (jhost-state l) 3))
(define (fl-valid? l) (vector-ref (jhost-state l) 4))
(define (fl-invalidate! l) (vector-set! (jhost-state l) 4 #f))
;; FileLock.overlaps, the JDK's: a size of 0 is an unbounded range, a negative
;; one overlaps nothing. Exact integers, so the sums the JDK guards against
;; overflowing are simply large.
(define (fl-overlaps? l position size)
  (and (>= size 0)
       (> (+ (fl-position l) (fl-size l)) position)
       (or (= size 0) (> (+ position size) (fl-position l)))))
(define (fl-string l)
  (string-append "sun.nio.ch.FileLockImpl[" (number->string (fl-position l)) ":"
                 (number->string (fl-size l)) (if (fl-shared? l) " shared" " exclusive")
                 (if (fl-valid? l) " valid]" " invalid]")))

;; file-id -> the locks this process holds on that file, through any channel
(define nio-file-locks (make-hashtable equal-hash equal?))
(define nio-file-locks-mu (make-mutex))
(define (nio-file-locks-add! l)
  (let ((id (fc-file-id (fl-channel l))))
    (jolt-with-mutex nio-file-locks-mu
      (let ((held (hashtable-ref nio-file-locks id '())))
        (when (exists (lambda (h) (fl-overlaps? h (fl-position l) (fl-size l))) held)
          (throw-jvm 'java.nio.channels.OverlappingFileLockException jolt-nil))
        (hashtable-set! nio-file-locks id (cons l held))))))
(define (nio-file-locks-remove! l)
  (let ((id (fc-file-id (fl-channel l))))
    (jolt-with-mutex nio-file-locks-mu
      (let ((left (remq l (hashtable-ref nio-file-locks id '()))))
        (if (null? left)
            (hashtable-delete! nio-file-locks id)
            (hashtable-set! nio-file-locks id left))))))
(define (nio-file-locks-of ch)
  (jolt-with-mutex nio-file-locks-mu
    (filter (lambda (l) (eq? (fl-channel l) ch))
            (hashtable-ref nio-file-locks (fc-file-id ch) '()))))

(define (fc-ensure-open! self)
  (unless (fc-open? self)
    (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil)))
;; The checks in the JDK's order: closed, then the channel's mode, then the
;; range (FileLock's constructor). A size of 0 means from position to the end.
(define (fc-new-lock self position size shared?)
  (fc-ensure-open! self)
  (let ((position (jnum->exact position)) (size (jnum->exact size)) (shared? (jolt-truthy? shared?)))
    (when (and shared? (not (fc-readable? self)))
      (throw-jvm 'java.nio.channels.NonReadableChannelException jolt-nil))
    (when (and (not shared?) (not (fc-writable? self)))
      (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil))
    (let ((size (if (= size 0) (- #x7FFFFFFFFFFFFFFF (max 0 position)) size)))
      (cond ((< position 0) (throw-jvm 'IllegalArgumentException "Negative position"))
            ((< size 0) (throw-jvm 'IllegalArgumentException "Negative size"))
            ((> (+ position size) #x7FFFFFFFFFFFFFFF)
             (throw-jvm 'IllegalArgumentException "Negative position + size")))
      (unless (fc-native-can-lock?)
        (throw-jvm 'UnsupportedOperationException
                   (string-append "FileChannel locking is not supported on this host ("
                                  (sa-host-tag) ")")))
      (make-jhost "file-lock" (vector self position size shared? #t)))))
;; A close that got in after the open check is AsynchronousCloseException,
;; as when the JDK's channel is closed under a lock call.
(define (fl-kernel-lock! l)
  (let ((ch (fl-channel l)))
    (jolt-with-mutex (fc-mutex ch)
      (unless (fc-open? ch)
        (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
      (fc-native-lock! (fc-native-of ch) (if (fl-shared? l) 'shared 'exclusive)
                       (fl-position l) (fl-size l)))))
;; tryLock: the lock, or nil when another process holds an overlapping one.
(define (fc-try-lock self position size shared?)
  (let ((l (fc-new-lock self position size shared?)))
    (nio-file-locks-add! l)
    (if (guard (e (#t (nio-file-locks-remove! l) (raise e))) (fl-kernel-lock! l))
        l
        (begin (nio-file-locks-remove! l) jolt-nil))))
;; lock: retry until granted. An interrupt ends the wait the JDK's way: the
;; channel closes and FileLockInterruptionException is thrown with the thread's
;; interrupt status still set.
;; lock: granted at once when the range is free, which is tryLock's one call.
;; Otherwise the wait is the kernel's, as the JDK's is (F_SETLKW, a blocking
;; LockFileEx), made on a helper thread so a fiber parks rather than pinning its
;; carrier (fc-lock-wait). An interrupt ends the wait the JDK's way: the channel
;; closes and FileLockInterruptionException is thrown with the thread's
;; interrupt status still set; a close from another thread is
;; AsynchronousCloseException. A host that cannot end a kernel wait (a stock Chez
;; has no interrupt signal) retries the non-blocking lock with a growing sleep.
(define (fc-lock self position size shared?)
  (let ((l (fc-new-lock self position size shared?)) (ibox (current-interrupt-box)))
    (define (interrupted!)
      (set-box! ibox #t)
      (fc-close! self)
      (throw-jvm 'java.nio.channels.FileLockInterruptionException jolt-nil))
    (nio-file-locks-add! l)
    (guard (e (#t (nio-file-locks-remove! l) (raise e)))
      (cond ((jolt-interrupted? ibox) (interrupted!))
            ((fl-kernel-lock! l) l)
            (((vector-ref (fc-ops) 10)) (fc-lock-wait self l ibox interrupted!))
            (else
             (let wait ((ms 1))
               (cond ((jolt-interrupted? ibox) (interrupted!))
                     ((not (fc-open? self))
                      (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
                     ((fl-kernel-lock! l) l)
                     (else
                      (when (guard (_ (#t #t)) (jolt-thread-sleep-ms ms) #f) (interrupted!))
                      (wait (min 50 (* ms 2)))))))))))
;; The kernel wait. It is registered on the channel under the channel's mutex,
;; and only while the channel is open, so a close either finds it and ends it
;; before closing the descriptor, or comes first and this throws.
(define (fc-lock-wait self l ibox interrupted!)
  (let* ((ops (fc-ops))
         (op (jolt-with-mutex (fc-mutex self)
               (unless (fc-open? self)
                 (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
               (let* ((native (fc-native-of self))
                      (kind (if (fl-shared? l) 'shared 'exclusive))
                      (op (jolt-offload-start!
                            (lambda (op) ((vector-ref ops 9) native kind (fl-position l) (fl-size l) op)))))
                 (fc-waits-set! self (cons op (fc-waits self)))
                 op))))
    (define (forget!)
      (jolt-with-mutex (fc-mutex self) (fc-waits-set! self (remq op (fc-waits self)))))
    (define (closed-under-us)
      (if (jolt-interrupted? ibox)
          (interrupted!)
          (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil)))
    ;; any way out of the wait but its own return or an interrupt (a raise, such
    ;; as a fiber's interrupt payload) ends the kernel call first; one that cannot
    ;; be ended goes with the channel
    (let ((how (guard (e (#t (unless (jolt-offload-cancel! op) (fc-close! self)) (forget!) (raise e)))
                 (jolt-offload-await op ibox))))
      (case how
        ;; the close ends the wait (it is still on the channel's list), and a lock
        ;; granted meanwhile goes with it
        ((interrupted) (interrupted!))
        ((abandoned) (forget!) (closed-under-us))
        (else
         (forget!)
         (let ((r (jolt-offload-result op)))
           (cond ((eq? r 'granted) l)
                 ((eq? r 'cancelled) (closed-under-us))
                 (else (throw-jvm 'IOException ((vector-ref ops 11) r))))))))))
(define (fl-release! l)
  (let ((ch (fl-channel l)))
    (jolt-with-mutex (fc-mutex ch)
      (unless (fc-open? ch)
        (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
      (when (fl-valid? l)
        (fc-native-lock! (fc-native-of ch) 'unlock (fl-position l) (fl-size l))
        (fl-invalidate! l)
        (nio-file-locks-remove! l))))
  jolt-nil)
(register-host-methods! "file-lock"
  (list (cons "release" fl-release!)
        (cons "close" fl-release!)
        (cons "isValid" fl-valid?)
        (cons "isShared" fl-shared?)
        (cons "channel" fl-channel)
        (cons "acquiredBy" fl-channel)
        (cons "position" fl-position)
        (cons "size" fl-size)
        (cons "overlaps" (lambda (self position size)
                           (fl-overlaps? self (jnum->exact position) (jnum->exact size))))
        (cons "toString" fl-string)))
(hashtable-set! jhost-tag->fqn "file-lock" "sun.nio.ch.FileLockImpl")

;; Closing the channel ends the kernel waits on it, then releases the locks
;; taken through it, then closes the descriptor. The waits are ended outside the
;; mutex (each one waits for its helper to come back), and none can start once
;; the channel reads closed; the descriptor is closed only after they are all
;; back, so none is left waiting on a closed or reused descriptor.
(define (fc-close! self) (fc-in-stream self (lambda () (fc-close-now! self))))
(define (fc-close-now! self)
  (define (release-and-close!)
    (for-each (lambda (l)
                (when (fl-valid? l)
                  (guard (_ (#t #f))
                    (fc-native-lock! (fc-native-of self) 'unlock (fl-position l) (fl-size l)))
                  (fl-invalidate! l))
                (nio-file-locks-remove! l))
              (nio-file-locks-of self))
    (fc-state-close-native! (jhost-state self)))
  ;; with no wait in flight, the usual case, it is all one critical section
  (let ((waits (jolt-with-mutex (fc-mutex self)
                 (and (fc-open? self)
                      (begin
                        (vector-set! (jhost-state self) 2 #f)
                        (let ((w (fc-waits self)))
                          (if (null? w) (begin (release-and-close!) #f) w)))))))
    (when waits
      (let ((stuck (filter (lambda (op) (not (jolt-offload-cancel! op))) waits)))
        (jolt-with-mutex (fc-mutex self)
          (if (null? stuck)
              (release-and-close!)
              ;; a wait that would not end (Windows): every call on its HANDLE
              ;; would queue behind it, the unlocks and the close included, so the
              ;; locks leave the table now and the HANDLE is closed, which drops
              ;; them in the kernel, by whichever stuck helper finishes last
              (let ((left (length stuck)) (mu (make-mutex)) (st (jhost-state self)))
                (for-each (lambda (l) (fl-invalidate! l) (nio-file-locks-remove! l))
                          (nio-file-locks-of self))
                (for-each (lambda (op)
                            (jolt-offload-handoff! op
                              (lambda ()
                                (when (jolt-with-mutex mu (set! left (- left 1)) (= left 0))
                                  (fc-state-close-native! st)))))
                          stuck)))))))
  jolt-nil)
(define-win32-proc win32-flush-file-buffers "kernel32.dll" "FlushFileBuffers" (iptr) int)

;; force the open descriptor, including when its pathname has been replaced.
;; fsync also satisfies force(false), which permits writing metadata.
;;
;; ON A FIBER the fsync runs on a helper thread and the fiber parks for it
;; (jolt-offload-start!, java/concurrency.ss). An fsync can take hundreds of
;; milliseconds on a slow disk, and a fiber cannot leave its carrier, so made in
;; place it stopped every fiber queued on that carrier for the length of the call
;; (jolt-8dx). The op goes on the channel's waits list under its mutex, as a
;; lock wait does, so a close that comes meanwhile ends or waits for it before
;; it closes the descriptor, and the mutex is not held across the call. A thread
;; keeps the inline call: it has its OS thread to block, and a helper would only
;; add a fork. So does a host without the offload helper (a stock Chez), and
;; Windows, where FlushFileBuffers keeps its own path.
(define (fc-force self metadata?)
  (fc-ensure-open! self)
  (fc-begin! self)
  (if (and (jolt-current-fiber) (not (nio-windows?)) c-fsync (jolt-offload-available?))
      (fc-force-offloaded self)
      (fc-force-inline self metadata?)))
(define (fc-force-offloaded self)
  (let ((op (jolt-with-mutex (fc-mutex self)
              (fc-ensure-open! self)
              (let* ((native (fc-native-of self))
                     ;; the helper runs no jolt code: it answers a code, and the
                     ;; waiter raises
                     (op (jolt-offload-start!
                           (lambda (op)
                             (let retry ()
                               (if (jolt-offload-cancelled? op)
                                   'cancelled
                                   (let-values (((r err) (io-call+errno (c-fsync native))))
                                     (cond ((>= r 0) 'ok)
                                           ((= err 4) (retry))     ; EINTR
                                           (else err)))))))))
                (fc-waits-set! self (cons op (fc-waits self)))
                op))))
    (define (forget!)
      (jolt-with-mutex (fc-mutex self) (fc-waits-set! self (remq op (fc-waits self)))))
    ;; Not interruptible, as the inline call is not: a box nobody sets. Any other
    ;; way out of the wait (a fiber's interrupt payload, a kill) waits for the
    ;; helper to finish rather than leaving it running against the descriptor.
    (let ((how (guard (e (#t (jolt-offload-cancel! op) (forget!) (raise e)))
                 (jolt-offload-await op (box #f)))))
      (forget!)
      (case how
        ((abandoned) (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
        (else
         (let ((r (jolt-offload-result op)))
           (cond ((eq? r 'ok) jolt-nil)
                 ((eq? r 'cancelled) (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
                 (else (throw-jvm 'IOException (fc-posix-error-message r))))))))))
(define (fc-force-inline self metadata?)
  (jolt-with-mutex (fc-mutex self)
    (fc-ensure-open! self)
    (let ((native (fc-native-of self)))
      (if (nio-windows?)
          (when (fc-writable? self)
            (let ((flush (win32-flush-file-buffers)))
              (unless flush (throw-jvm 'UnsupportedOperationException "FlushFileBuffers unavailable"))
              (let-values (((r err) (fc-win32-call win32-ok? (lambda () (flush native)))))
                (unless (win32-ok? r) (throw-jvm 'IOException (win32-error-message err))))))
          (begin
            (unless c-fsync (throw-jvm 'UnsupportedOperationException "fsync unavailable"))
            (let retry ()
              (let-values (((r err) (io-call+errno (c-fsync native))))
                (cond ((>= r 0) (void))
                      ((= err 4) (retry)) ; EINTR
                      (else (throw-jvm 'IOException (fc-posix-error-message err))))))))))
  jolt-nil)

;; ---- reading and writing through a channel's port -------------------------------
;; The I/O path of the channel FileChannel/open and Files/newByteChannel both
;; answer (below). The caller
;; has made the open and mode checks. SIZE-OF answers the file's length from
;; the port; TRUNCATE! cuts it, given the port and a length.
;; A writable heap ByteBuffer is read into, and written from, its own bytevector
;; at its position, with no copy between; any other buffer goes through a byte
;; array and the buffer's get / put.
(define (nio-heap-bb? buffer) (and (bb? buffer) (bytevector? (bb-backing buffer))))
(define (nio-port-read port buffer)
  (let ((want (nb-remaining buffer)))
    (cond
      ((= want 0) 0)
      ((and (nio-heap-bb? buffer) (not (nb-ro? buffer)))
       (let ((n (get-bytevector-n! port (bb-backing buffer) (fx+ (bb-off buffer) (bb-pos buffer)) want)))
         (if (eof-object? n)
             -1
             (begin (bb-pos! buffer (fx+ (bb-pos buffer) n)) n))))
      (else
       (let ((bv (get-bytevector-n port want)))
         (if (eof-object? bv)
             -1
             (let ((n (bytevector-length bv)))
               (nb-put buffer (na-byte-array bv) 0 n)
               n)))))))
;; APPEND? writes at the end of the file, wherever the position is.
(define (nio-port-write port append? size-of buffer)
  (let ((n (nb-remaining buffer)))
    (when append? (set-port-position! port (size-of port)))
    (if (nio-heap-bb? buffer)
        (begin
          (put-bytevector port (bb-backing buffer) (fx+ (bb-off buffer) (bb-pos buffer)) n)
          (bb-pos! buffer (fx+ (bb-pos buffer) n)))
        (let ((arr (na-byte-array (make-bytevector n))))
          (nb-get buffer arr 0 n)
          (put-bytevector port (na-bytearray->bv arr))))
    (flush-output-port port)
    n))
(define (nio-port-position! port position)
  (let ((position (jnum->exact position)))
    (when (< position 0) (throw-jvm 'IllegalArgumentException jolt-nil))
    (set-port-position! port position)))
;; read(dst, position) / write(src, position): THUNK at POSITION, the channel's
;; own position left where it was.
(define (nio-port-at port position thunk)
  (let ((position (jnum->exact position)))
    (when (< position 0) (throw-jvm 'IllegalArgumentException "Negative position"))
    (let ((here (port-position port)))
      (set-port-position! port position)
      (let ((r (guard (e (#t (set-port-position! port here) (raise e))) (thunk))))
        (set-port-position! port here)
        r))))
(define (nio-port-truncate! port size-of truncate! size)
  (let ((size (jnum->exact size)))
    (when (< size 0) (throw-jvm 'IllegalArgumentException "Negative size"))
    (when (< size (size-of port)) (truncate! port size))
    (when (> (port-position port) size) (set-port-position! port size))))

;; FileChannel's I/O. The port goes on the channel's descriptor or HANDLE at the
;; first call that needs it (nio-native-port's ops entry), in the channel's
;; mode; the descriptor already carries APPEND and SYNC / DSYNC, so only APPEND
;; is passed on, which Windows' port needs to write at the end. A directory
;; (a POSIX read-only channel may be one) gets nio-directory-input-port, whose
;; reads are "Is a directory", and keeps its descriptor for the locks.
;; Each call holds the channel's mutex, which orders it against close and the
;; lock calls, as the JDK's position lock does. Blocking file I/O runs inline,
;; as the byte channel's does; a stream's reads and writes don't use the port
;; (fc-stream-io).
(define (fc-port-of self)
  (let ((st (jhost-state self)))
    (or (vector-ref st 8)
        (let* ((r? (fc-readable? self)) (w? (fc-writable? self))
               (pv (if (and (not w?) (not (nio-windows?)) (file-directory? (fc-path self)))
                       (vector (nio-directory-input-port) #f #f #f)
                       (let ((v ((vector-ref (fc-ops) 8) (fc-native-of self)
                                 (cond ((and r? w?) 'input/output) (w? 'output) (else 'input))
                                 (if (fc-append? self) '(append) '())
                                 (fc-path self))))
                         (vector (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) #t)))))
          (vector-set! st 8 pv)
          pv))))
;; Closes the channel's descriptor: through its port once it has one that owns
;; it, else directly.
(define (fc-state-close-native! st)
  (let ((pv (vector-ref st 8)))
    (if (and pv (vector-ref pv 3))
        (close-port (vector-ref pv 0))
        (fc-native-close! (vector-ref st 1)))))
(define (fc-stream? self) (vector-ref (jhost-state self) 10))

;; FileChannelImpl is an AbstractInterruptibleChannel: each call that does I/O
;; (read, write, position, size, truncate, force, the transfers) runs between
;; begin and end, and an interrupt pending as it starts, or arriving while it
;; waits, closes the channel; the call throws ClosedByInterruptException and the
;; thread's interrupt status stays set, so every later call, on any thread, is
;; ClosedChannelException. The checks the JDK makes before begin (closed, the
;; open mode, the arguments) come first, so those failures leave the channel
;; open. On a fiber the flag is the fiber's own (current-interrupt-box), so a
;; virtual thread's interrupt closes it the same way. lock has its own exception
;; for this (fc-lock); tryLock does not look.
(define (fc-closed-by-interrupt! self)
  (fc-close! self)
  (throw-jvm 'java.nio.channels.ClosedByInterruptException jolt-nil))
(define (fc-begin! self)
  (when (jolt-interrupted? (current-interrupt-box)) (fc-closed-by-interrupt! self)))
;; After the caller's checks and fc-begin!. A close that got in between is
;; AsynchronousCloseException, as end() makes it when the channel closed under
;; the call. Every call that comes here seeks, which a stream cannot: lseek's
;; ESPIPE, as the JDK reports it.
(define fc-ESPIPE 29)                     ; Linux and macOS
(define (fc-with-port self proc)
  (fc-in-stream self
    (lambda ()
      (jolt-with-mutex (fc-mutex self)
        (unless (fc-open? self)
          (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
        (when (fc-stream? self) (throw-jvm 'IOException (fc-posix-error-message fc-ESPIPE)))
        (let* ((pv (fc-port-of self)) (port (vector-ref pv 0)))
          ;; a shared FileOutputStream port buffers: make its bytes visible to the
          ;; descriptor lseek/fstat and port-position the channel uses
          (when (output-port? port) (flush-output-port port))
          (proc port (vector-ref pv 1) (vector-ref pv 2)))))))
(define (fc-check-readable! self)
  (fc-ensure-open! self)
  (unless (fc-readable? self)
    (throw-jvm 'java.nio.channels.NonReadableChannelException jolt-nil)))
(define (fc-check-writable! self)
  (fc-ensure-open! self)
  (unless (fc-writable? self)
    (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil)))
;; read(dst, position) and write(src, position) check the position before the
;; channel is even open; position(long) after.
(define (fc-check-at! position)
  (when (< (jnum->exact position) 0) (throw-jvm 'IllegalArgumentException "Negative position")))

;; ---- a channel on a FIFO or a socket ------------------------------------------
;; Their reads and writes can wait for good (a FIFO nobody writes to), so they
;; don't go through the port: each is read(2) or write(2) on the descriptor,
;; made in place when poll says it will not wait and no other call is waiting on
;; the channel, else on a helper thread (jolt-offload-start!) that the caller
;; waits for, a fiber parking rather than holding its carrier. The wait is on
;; the channel's list under its mutex, as a lock wait is, so a close ends it
;; before it closes the descriptor; the caller then gets
;; AsynchronousCloseException, or ClosedByInterruptException when it was its own
;; interrupt that ended the wait (and closed the channel). On a host without
;; the helper (a stock Chez, whose kernel has no signal to end the call) the wait
;; is poll(2) and a sleep that grows to 50 ms, as fc-lock's is there, checking
;; for an interrupt and a close between polls. A regular file only ever waits on
;; the disk and keeps the port. So does a device, whose reads the port buffers (a
;; syscall per /dev/urandom read cost 8x), at the price of a terminal read that
;; only input ends; and so does every channel on Windows.
(define c-fc-poll
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "poll" '(u8* unsigned-long int) 'int)))
(define c-fc-read-now
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "read" '(int u8* size_t) 'ssize_t)))
(define c-fc-write-now
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "write" '(int u8* size_t) 'ssize_t)))
(define c-fc-read-wait
  (and (not (nio-windows?)) (jolt-foreign-proc-blocking "read" '(int void* size_t) 'ssize_t)))
(define c-fc-write-wait
  (and (not (nio-windows?)) (jolt-foreign-proc-blocking "write" '(int void* size_t) 'ssize_t)))
(define fc-POLLIN 1)                      ; <poll.h>, the same on Linux and macOS
(define fc-POLLOUT 4)
(define fc-stream-chunk 65536)
;; a write that poll calls ready can still wait if it is longer than PIPE_BUF
(define fc-stream-write-now-max 512)
;; whether the descriptor is a FIFO or a socket
(define (fc-posix-stream? fd)
  (and c-fc-fstat (nio-stat-layout)
       (let ((b (make-bytevector 256 0)))
         (and (= 0 (c-fc-fstat fd b))
              (let ((fmt (fxand (nio-layout-mode-ref (nio-stat-layout) b) #o170000)))
                (and (or (fx= fmt #o010000) (fx= fmt #o140000))
                     c-fc-poll c-fc-read-now c-fc-write-now c-fc-read-wait c-fc-write-wait
                     #t))))))
(define (fc-poll-ready? fd events)
  (let ((pfd (make-bytevector 8 0)))
    (bytevector-s32-native-set! pfd 0 fd)
    (bytevector-s16-native-set! pfd 4 events)
    (let retry ()
      (let-values (((r err) (io-call+errno (c-fc-poll pfd 1 0))))
        (cond ((> r 0) #t)
              ((and (< r 0) (= err 4)) (retry))
              (else #f))))))
(define (fc-stream-fail err) (throw-jvm 'IOException (fc-posix-error-message err)))
;; read(2) or write(2) of N bytes that poll said will not wait: the count
(define (fc-stream-now fd read? bv n)
  (let retry ()
    (let-values (((r err) (if read?
                              (io-call+errno (c-fc-read-now fd bv n))
                              (io-call+errno (c-fc-write-now fd bv n)))))
      (cond ((>= r 0) r)
            ((= err 4) (retry))           ; EINTR
            (else (fc-stream-fail err))))))
;; One read into BV, or write of BV, of N bytes: the count (0 is the end of the
;; input). Made after the caller's checks and fc-begin!.
(define (fc-stream-io self kind bv n)
  (let ((step (jolt-with-mutex (fc-mutex self)
                (unless (fc-open? self)
                  (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
                (let ((fd (fc-native-of self)) (read? (eq? kind 'read)))
                  (cond
                    ((and (null? (fc-waits self))
                          (or read? (<= n fc-stream-write-now-max))
                          (fc-poll-ready? fd (if read? fc-POLLIN fc-POLLOUT)))
                     (fc-stream-now fd read? bv n))
                    ((not (jolt-offload-available?)) 'poll)
                    (else
                      ;; the helper's buffer is foreign memory, which the
                      ;; collector does not move while the call waits
                      (let ((p (sa-foreign-alloc n)) (call (if read? c-fc-read-wait c-fc-write-wait)))
                        (unless read? (sa-foreign-bytes-set! p bv n))
                        (let ((op (jolt-offload-start!
                                    (lambda (op)
                                      (let retry ()
                                        (if (jolt-offload-cancelled? op)
                                            'cancelled
                                            (let-values (((r err) (io-call+errno (call fd p n))))
                                              (cond ((>= r 0) r)
                                                    ((= err 4) (retry))   ; cancelled, or a stray signal
                                                    (else (cons 'errno err))))))))))
                          (fc-waits-set! self (cons op (fc-waits self)))
                          (cons op p)))))))))
    (cond ((fixnum? step) step)
          ((eq? step 'poll) (fc-stream-poll self kind bv n))
          (else (fc-stream-await self kind bv step)))))
;; The wait on a host without the helper: poll, then sleep, outside the
;; channel's mutex so a close can take it. A write is cut to what poll's answer
;; guarantees goes through without waiting; the caller writes the rest.
(define (fc-stream-poll self kind bv n)
  (let ((ibox (current-interrupt-box)) (read? (eq? kind 'read)))
    (define (interrupted!) (set-box! ibox #t) (fc-closed-by-interrupt! self))
    (let wait ((ms 1))
      (when (jolt-interrupted? ibox) (interrupted!))
      (let ((r (jolt-with-mutex (fc-mutex self)
                 (unless (fc-open? self)
                   (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))
                 (let ((fd (fc-native-of self)))
                   (and (fc-poll-ready? fd (if read? fc-POLLIN fc-POLLOUT))
                        (fc-stream-now fd read? bv (if read? n (min n fc-stream-write-now-max))))))))
        (or r
            (begin
              (when (guard (_ (#t #t)) (jolt-thread-sleep-ms ms) #f) (interrupted!))
              (wait (min 50 (* ms 2)))))))))
(define (fc-stream-await self kind bv step)
  (let ((op (car step)) (p (cdr step)) (ibox (current-interrupt-box)))
    (define (forget!)
      (jolt-with-mutex (fc-mutex self) (fc-waits-set! self (remq op (fc-waits self)))))
    ;; any way out of the wait but its own return or an interrupt (a fiber's
    ;; interrupt payload) ends the call first, so the buffer is free to go
    (let ((how (guard (e (#t (if (jolt-offload-cancel! op) (sa-foreign-free p) (fc-close! self))
                             (forget!) (raise e)))
                 (jolt-offload-await op ibox))))
      (if (eq? how 'done)
          (let ((r (begin (forget!) (guard (e (#t (sa-foreign-free p) (raise e))) (jolt-offload-result op)))))
            (cond ((fixnum? r)
                   (when (eq? kind 'read) (sa-foreign-bytes-ref! p bv r))
                   (sa-foreign-free p)
                   r)
                  (else
                   (sa-foreign-free p)
                   (cond ((not (eq? r 'cancelled)) (fc-stream-fail (cdr r)))
                         ((jolt-interrupted? ibox) (fc-closed-by-interrupt! self))
                         (else (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil))))))
          ;; interrupted: end the call (a close another thread started may
          ;; still be ending it), then close
          (begin
            (jolt-offload-cancel! op)
            (fc-close! self)
            (forget!)
            (sa-foreign-free p)
            (if (eq? how 'interrupted)
                (fc-closed-by-interrupt! self)
                (throw-jvm 'java.nio.channels.AsynchronousCloseException jolt-nil)))))))
(define (fc-stream-read self buffer)
  (let ((want (min (nb-remaining buffer) fc-stream-chunk)))
    (if (= want 0)
        0
        (let* ((bv (make-bytevector want)) (n (fc-stream-io self 'read bv want)))
          (if (= n 0)
              -1
              (begin (nb-put buffer (na-byte-array bv) 0 n) n))))))
;; a blocking channel's write writes it all
(define (fc-stream-write self buffer)
  (let* ((n (nb-remaining buffer)) (arr (na-byte-array (make-bytevector n))))
    (nb-get buffer arr 0 n)
    (let ((bv (na-bytearray->bv arr)))
      (let loop ((off 0))
        (if (>= off n)
            n
            (let* ((len (min fc-stream-chunk (- n off)))
                   (chunk (if (= len n) bv
                              (let ((c (make-bytevector len))) (bytevector-copy! bv off c 0 len) c))))
              (loop (+ off (fc-stream-io self 'write chunk len)))))))))

(define fc-read
  (case-lambda
    ((self buffer)
     (fc-check-readable! self)
     (fc-begin! self)
     (if (fc-stream? self)
         (fc-stream-read self buffer)
         (fc-with-port self (lambda (port size-of truncate!) (nio-port-read port buffer)))))
    ((self buffer position)
     (fc-check-at! position)
     (fc-check-readable! self)
     (fc-begin! self)
     (fc-with-port self (lambda (port size-of truncate!)
                          (nio-port-at port position (lambda () (nio-port-read port buffer))))))))
(define fc-write
  (case-lambda
    ((self buffer)
     (fc-check-writable! self)
     (fc-begin! self)
     (if (fc-stream? self)
         (fc-stream-write self buffer)
         (fc-with-port self (lambda (port size-of truncate!)
                              (nio-port-write port (fc-append? self) size-of buffer)))))
    ((self buffer position)
     (fc-check-at! position)
     (fc-check-writable! self)
     (fc-begin! self)
     (fc-with-port self (lambda (port size-of truncate!)
                          (nio-port-at port position
                                       (lambda () (nio-port-write port #f size-of buffer))))))))
(define fc-position
  (case-lambda
    ((self)
     (fc-ensure-open! self)
     (fc-begin! self)
     (fc-with-port self (lambda (port size-of truncate!)
                          (if (fc-append? self)
                              ((vector-ref (fc-ops) 6) (fc-native-of self) (fc-path self))
                              (port-position port)))))
    ((self position)
     (fc-ensure-open! self)
     (when (< (jnum->exact position) 0) (throw-jvm 'IllegalArgumentException jolt-nil))
     (fc-begin! self)
     (fc-with-port self (lambda (port size-of truncate!) (nio-port-position! port position)))
     self)))
(define (fc-truncate self size)
  (fc-ensure-open! self)
  (when (< (jnum->exact size) 0) (throw-jvm 'IllegalArgumentException "Negative size"))
  (fc-check-writable! self)
  (fc-begin! self)
  (fc-with-port self (lambda (port size-of truncate!) (nio-port-truncate! port size-of truncate! size)))
  self)
;; transferTo / transferFrom: the JDK's copy through a buffer, for a channel of
;; any kind on the other side, in chunks; this channel's position stays put.
(define fc-transfer-chunk 65536)
(define (fc-transfer-args position count)
  (let ((position (jnum->exact position)) (count (jnum->exact count)))
    (when (or (< position 0) (< count 0)) (throw-jvm 'IllegalArgumentException jolt-nil))
    (values position count)))
(define (file-channel? x) (and (jhost? x) (string=? (jhost-tag x) "file-channel")))
;; write all of BUF to TARGET, as many write calls as it takes
(define (fc-drain! target buf)
  (let loop ()
    (when (> (nb-remaining buf) 0)
      (record-method-dispatch target "write" (jolt-list buf))
      (loop))))
;; The JDK's order: this channel open, the target open, this one readable, a
;; FileChannel target writable, the arguments; then the size, the first call
;; that can be interrupted, whatever the count.
(define (fc-transfer-to self position count target)
  (fc-ensure-open! self)
  (when (and (file-channel? target) (not (fc-open? target)))
    (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
  (fc-check-readable! self)
  (when (and (file-channel? target) (not (fc-writable? target)))
    (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil))
  (let-values (((position count) (fc-transfer-args position count)))
    (fc-begin! self)
    (let loop ((done 0))
      (let ((want (min fc-transfer-chunk (- count done))))
        (if (<= want 0)
            done
            (let* ((arr (na-byte-array want))
                   (n (fc-read self (nb-wrap-bytes arr 0 want) (+ position done))))
              (if (<= n 0)
                  done
                  (begin
                    (fc-drain! target (nb-wrap-bytes arr 0 n))
                    (if (< n want) (+ done n) (loop (+ done n)))))))))))
;; From a FileChannel the JDK asks the source its position first, so an
;; interrupt closes the source, whatever the count; from any other channel the
;; first read is the first call.
(define (fc-transfer-from self src position count)
  (fc-ensure-open! self)
  (when (and (file-channel? src) (not (fc-open? src)))
    (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
  (fc-check-writable! self)
  (let-values (((position count) (fc-transfer-args position count)))
    (when (file-channel? src) (fc-begin! src))
    (let loop ((done 0))
      (let ((want (min fc-transfer-chunk (- count done))))
        (if (<= want 0)
            done
            (let* ((arr (na-byte-array want))
                   (n (record-method-dispatch src "read" (jolt-list (nb-wrap-bytes arr 0 want)))))
              (if (<= n 0)
                  done
                  (begin
                    (fc-write self (nb-wrap-bytes arr 0 n) (+ position done))
                    (loop (+ done n))))))))))

(define (fc-size self)
  (fc-ensure-open! self)
  (fc-begin! self)
  (fc-in-stream self
    (lambda ()
      (let ((pv (vector-ref (jhost-state self) 8)))
        (when pv
          (let ((port (vector-ref pv 0)))
            (when (output-port? port) (flush-output-port port)))))
      ((vector-ref (fc-ops) 6) (fc-native-of self) (fc-path self)))))
(register-host-methods! "file-channel"
  (list (cons "close" fc-close!)
        (cons "isOpen" fc-open?)
        (cons "tryLock" (case-lambda
                          ((self) (fc-try-lock self 0 #x7FFFFFFFFFFFFFFF #f))
                          ((self position size shared?) (fc-try-lock self position size shared?))))
        (cons "lock" (case-lambda
                       ((self) (fc-lock self 0 #x7FFFFFFFFFFFFFFF #f))
                       ((self position size shared?) (fc-lock self position size shared?))))
        (cons "size" fc-size)
        (cons "force" fc-force)
        (cons "read" fc-read)
        (cons "write" fc-write)
        (cons "position" fc-position)
        (cons "truncate" fc-truncate)
        (cons "transferTo" fc-transfer-to)
        (cons "transferFrom" fc-transfer-from)))
(hashtable-set! jhost-tag->fqn "file-channel" "sun.nio.ch.FileChannelImpl")

;; ---- FileChannel.map ------------------------------------------------------------
;; A MappedByteBuffer is a direct buffer over the mapped pages: mmap(2) on POSIX,
;; CreateFileMapping and MapViewOfFile on Windows. READ_WRITE maps the file
;; shared, so a write to the buffer is a write to the file; PRIVATE maps it
;; copy-on-write; READ_ONLY, or any mapping of a channel not open for writing,
;; is a read-only buffer. The mapping starts at the page (POSIX) or 64 KB
;; (Windows) boundary at or below the position, and the buffer at the position.
;; The checks and their order are FileChannelImpl.map's: the size against
;; Integer.MAX_VALUE, then open, the arguments, the mode against how the channel
;; was opened; a file shorter than the mapped range is extended when the channel
;; can write and refused when it cannot; a size of 0 maps nothing.
;;
;; The mapping lasts as long as some buffer over it does: slices, duplicates and
;; views all share the base buffer's backing vector, which a guardian holds, and
;; a mapping whose backing has been collected is unmapped at the next map, as an
;; unclosed channel's descriptor is given back at the next open.
(define (map-mode-sym m)
  (if (and (jhost? m) (string=? (jhost-tag m) "map-mode"))
      (jhost-state m)
      (throw-jvm 'NullPointerException "Mode is null")))
(register-host-methods! "map-mode"
  (list (cons "toString" (lambda (m) (case (jhost-state m)
                                       ((read-only) "READ_ONLY") ((read-write) "READ_WRITE")
                                       (else "PRIVATE"))))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "map-mode")))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))
(hashtable-set! jhost-tag->fqn "map-mode" "java.nio.channels.FileChannel$MapMode")
(let ((modes (list (cons "READ_ONLY" (make-jhost "map-mode" 'read-only))
                   (cons "READ_WRITE" (make-jhost "map-mode" 'read-write))
                   (cons "PRIVATE" (make-jhost "map-mode" 'private)))))
  (register-class-statics! "java.nio.channels.FileChannel$MapMode" modes)
  (register-class-statics! "FileChannel$MapMode" modes))

(define c-mmap (and (not (nio-windows?))
                    (jolt-foreign-proc-collect-safe "mmap" '(uptr size_t int int int integer-64) 'uptr)))
(define c-munmap (and (not (nio-windows?)) (jolt-foreign-proc-safe "munmap" '(uptr size_t) 'int)))
(define c-msync (and (not (nio-windows?)) (jolt-foreign-proc-collect-safe "msync" '(uptr size_t int) 'int)))
(define c-mincore (and (not (nio-windows?)) (jolt-foreign-proc-safe "mincore" '(uptr size_t u8*) 'int)))
(define c-getpagesize (and (not (nio-windows?)) (jolt-foreign-proc-safe "getpagesize" '() 'int)))
(define fc-PROT-READ 1)
(define fc-PROT-WRITE 2)
(define fc-MAP-SHARED 1)
(define fc-MAP-PRIVATE 2)
(define fc-MS-SYNC (if (eq? (sa-os-family) 'macos) #x10 4))
(define fc-MAP-FAILED (- (expt 2 64) 1))
(define-win32-proc win32-create-file-mapping
  "kernel32.dll" "CreateFileMappingW" (iptr uptr unsigned-32 unsigned-32 unsigned-32 uptr) iptr)
(define-win32-proc win32-map-view-of-file
  "kernel32.dll" "MapViewOfFile" (iptr unsigned-32 unsigned-32 unsigned-32 size_t) uptr)
(define-win32-proc win32-unmap-view-of-file "kernel32.dll" "UnmapViewOfFile" (uptr) int)
(define-win32-proc win32-flush-view-of-file "kernel32.dll" "FlushViewOfFile" (uptr size_t) int)
(define win32-PAGE-READONLY #x02)
(define win32-PAGE-READWRITE #x04)
(define win32-PAGE-WRITECOPY #x08)
(define win32-FILE-MAP-COPY #x01)
(define win32-FILE-MAP-WRITE #x02)
(define win32-FILE-MAP-READ #x04)
(define (fc-map-granularity) (if (nio-windows?) 65536 (if c-getpagesize (c-getpagesize) 4096)))
(define (fc-map-fail) (throw-jvm 'IOException "Map failed"))
;; map LEN bytes of the file at the granularity-aligned offset AT: the address
(define (fc-map-native native kind at len)
  (if (nio-windows?)
      (let ((create (win32-create-file-mapping)) (view (win32-map-view-of-file))
            (close (win32-close-handle)))
        (unless (and create view close) (fc-map-fail))
        (let* ((end (+ at len))
               (h (create native 0 (case kind ((read-only) win32-PAGE-READONLY)
                                     ((read-write) win32-PAGE-READWRITE) (else win32-PAGE-WRITECOPY))
                          (bitwise-arithmetic-shift-right end 32) (bitwise-and end #xFFFFFFFF) 0)))
          (when (= h 0) (fc-map-fail))
          ;; the view keeps the mapping object alive, so its handle closes now
          (let ((addr (view h (case kind ((read-only) win32-FILE-MAP-READ)
                                ((read-write) win32-FILE-MAP-WRITE) (else win32-FILE-MAP-COPY))
                            (bitwise-arithmetic-shift-right at 32) (bitwise-and at #xFFFFFFFF) len)))
            (close h)
            (when (= addr 0) (fc-map-fail))
            addr)))
      (begin
        (unless (and c-mmap c-munmap) (fc-map-fail))
        (let ((addr (c-mmap 0 len (if (eq? kind 'read-only) fc-PROT-READ (fxior fc-PROT-READ fc-PROT-WRITE))
                            (if (eq? kind 'read-write) fc-MAP-SHARED fc-MAP-PRIVATE) native at)))
          (when (= addr fc-MAP-FAILED) (fc-map-fail))
          addr))))
(define (fc-unmap-native base len)
  (if (nio-windows?)
      (let ((unmap (win32-unmap-view-of-file))) (when unmap (unmap base)))
      (when c-munmap (c-munmap base len))))
;; backing vector -> #(base length), for force, load and isLoaded, and for the unmap
(define fc-mappings (make-weak-eq-hashtable))
(define fc-map-guardian (make-guardian))
(define fc-map-mu (make-mutex))
(define (fc-unmap-collected!)
  (let loop ()
    (let ((m (jolt-with-mutex fc-map-mu (fc-map-guardian))))
      (when m
        (guard (_ (#t #f)) (fc-unmap-native (vector-ref m 0) (vector-ref m 1)))
        (loop)))))
(define (fc-mapping-of b) (jolt-with-mutex fc-map-mu (hashtable-ref fc-mappings (bb-backing b) #f)))
(define (fc-map self mode position size)
  (when (> (jnum->exact size) 2147483647)
    (throw-jvm 'IllegalArgumentException "Size exceeds Integer.MAX_VALUE"))
  ;; the mode is checked before open, as map's requireNonNull comes before
  ;; mapInternal's ensureOpen
  (let ((kind (map-mode-sym mode)) (pos (jnum->exact position)) (size (jnum->exact size)))
    (fc-ensure-open! self)
    (when (< pos 0) (throw-jvm 'IllegalArgumentException "Negative position"))
    (when (< size 0) (throw-jvm 'IllegalArgumentException "Negative size"))
    (when (> (+ pos size) 9223372036854775807)
      (throw-jvm 'IllegalArgumentException "Position + size overflow"))
    (when (and (not (eq? kind 'read-only)) (not (fc-writable? self)))
      (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil))
    (unless (fc-readable? self) (throw-jvm 'java.nio.channels.NonReadableChannelException jolt-nil))
    (fc-unmap-collected!)
    (fc-begin! self)
    (let ((flags (if (or (eq? kind 'read-only) (not (fc-writable? self)))
                     (fxior nb-flag-direct nb-flag-ro)
                     nb-flag-direct)))
      (fc-with-port self
        (lambda (port size-of truncate!)
          ;; what the channel's port still holds has to be in the file first
          (when (output-port? port) (flush-output-port port))
          (when (< (size-of port) (+ pos size))
            (unless (fc-writable? self)
              (throw-jvm 'IOException "Channel not open for writing - cannot extend file to required size"))
            (truncate! port (+ pos size)))
          (if (= size 0)
              (make-bb (bb-direct-backing 0 0) 0 0 0 0 'big flags #f)
              (let* ((delta (modulo pos (fc-map-granularity)))
                     (len (+ size delta))
                     (base (fc-map-native (fc-native-of self) kind (- pos delta) len))
                     (backing (bb-direct-backing (+ base delta) size))
                     (m (vector base len)))
                (jolt-with-mutex fc-map-mu
                  (hashtable-set! fc-mappings backing m)
                  (fc-map-guardian backing m))
                (make-bb backing 0 size 0 size 'big flags #f))))))))
(register-host-methods! "file-channel" (list (cons "map" fc-map)))

;; MappedByteBuffer's own methods, on every direct ByteBuffer as the JDK's
;; DirectByteBuffer extends MappedByteBuffer: on one that maps nothing, force and
;; load do nothing and isLoaded is true, as there.
(define (mbb-direct! b method)
  (unless (nb-direct? b) (no-method-throw method b 0)))
(define (mbb-page-range b index length)
  (let* ((g (fc-map-granularity)) (start (+ (nb-faddr (bb-backing b)) (bb-off b) index))
         (aligned (- start (modulo start g))))
    (values aligned (+ length (- start aligned)))))
(define (mbb-force b index length)
  (let ((m (fc-mapping-of b)))
    (when (and m (> (bb-capacity b) 0))
      (let-values (((addr len) (mbb-page-range b index length)))
        (if (nio-windows?)
            (let ((flush (win32-flush-view-of-file)))
              (when (and flush (= 0 (flush addr len))) (throw-jvm 'IOException "Flush failed")))
            (let-values (((r err) (io-call+errno (c-msync addr len fc-MS-SYNC))))
              (unless (= r 0) (throw-jvm 'IOException (fc-posix-error-message err))))))))
  b)
(register-host-methods! "byte-buffer"
  (list (cons "force" (case-lambda
                        ((b) (mbb-direct! b "force") (mbb-force b 0 (bb-capacity b)))
                        ((b index length)
                         (mbb-direct! b "force")
                         (let ((i (jnum->exact index)) (n (jnum->exact length)))
                           (when (or (< i 0) (< n 0) (> (+ i n) (bb-capacity b)))
                             (throw-jvm 'IndexOutOfBoundsException
                                        (string-append "Range [" (number->string i) ", " (number->string i)
                                                       " + " (number->string n) ") out of bounds for length "
                                                       (number->string (bb-capacity b)))))
                           (mbb-force b i n)))))
        ;; touching a byte of each page brings it in, which is what load does
        (cons "load" (lambda (b)
                       (mbb-direct! b "load")
                       (when (fc-mapping-of b)
                         (let ((g (fc-map-granularity)))
                           (do ((i 0 (+ i g))) ((>= i (bb-capacity b))) (nb-ref b i))))
                       b))
        ;; every page resident, by mincore(2); Windows has no such query, and a
        ;; mapped buffer there answers false, as isLoaded may when it cannot tell
        (cons "isLoaded" (lambda (b)
                           (mbb-direct! b "isLoaded")
                           (cond ((not (fc-mapping-of b)) #t)
                                 ((= (bb-capacity b) 0) #t)
                                 ((or (nio-windows?) (not c-mincore)) #f)
                                 (else
                                  (let-values (((addr len) (mbb-page-range b 0 (bb-capacity b))))
                                    (let* ((g (fc-map-granularity))
                                           (vec (make-bytevector (quotient (+ len g -1) g) 0)))
                                      (and (= 0 (c-mincore addr len vec))
                                           (let loop ((i 0))
                                             (or (= i (bytevector-length vec))
                                                 (and (odd? (bytevector-u8-ref vec i)) (loop (+ i 1))))))))))))))
(let ((prev jolt-close))
  (set! jolt-close (lambda (x)
                     (cond ((and (jhost? x) (string=? (jhost-tag x) "file-channel")) (fc-close! x))
                           ((and (jhost? x) (string=? (jhost-tag x) "file-lock")) (fl-release! x))
                           (else (prev x)))))
  (def-var! "clojure.core" "__close" jolt-close))

;; A missing target makes the time setters throw NoSuchFileException, as
;; java.nio.file does — babashka.fs/touch relies on catching it to create the file.
(define (nio-require-exists fp shown)
  (unless (or (file-exists? fp) (nio-is-symlink? fp))
    (nio-no-such-file shown)))
;; Files.setLastModifiedTime reports a time it could not set as an IOException,
;; where java.io.File.setLastModified answers false. The setters below answer
;; whether they set it, and discarding that is how a directory's mtime on
;; Windows went unset with no sign of it (jolt-lang/jolt#1119).
(define (nio-time-set-or-raise! fp what set?)
  (unless set?
    (nio-fs-throw "java.nio.file.FileSystemException" fp #f (string-append "cannot set the " what))))
(define (nio-mtime-set-or-raise! fp set?) (nio-time-set-or-raise! fp "last modified time" set?))
(let ((files-throwing-setters
       (list
        (cons "setLastModifiedTime" (lambda (p t) (let ((fp (nfp p))) (nio-require-exists fp (nio-shown p))
                                                    (nio-mtime-set-or-raise! (nio-shown p) (nio-set-mtime! fp (file-time-ns t) #t))
                                                    (->path p))))
        (cons "setAttribute" (lambda (path attr value . opts) (nio-set-attribute! path attr value opts))))))
  (set! files-accum-chunks (cons files-throwing-setters files-accum-chunks)))
;; one of the three times, NM, of PATH
(define (nio-set-time-attribute! path nm value opts)
  (let ((fp (nfp path)))
    (nio-require-exists fp (nio-shown path))
    (let ((ns (if (file-time? value) (file-time-ns value) (* (jnum->exact value) 1000000)))
          (follow? (not (nio-opts-nofollow? opts))))
      (cond ((string=? nm "lastModifiedTime")
             (nio-mtime-set-or-raise! (nio-shown path) (nio-set-mtime! fp ns follow?)))
            ((string=? nm "lastAccessTime")
             (nio-time-set-or-raise! (nio-shown path) "last access time" (nio-set-access-time! fp ns follow?)))
            (else
             (nio-time-set-or-raise! (nio-shown path) "creation time" (nio-set-creation-time! fp ns follow?)))))))

;; BasicFileAttributes.fileKey: on POSIX the JDK's UnixFileKey, the (st_dev,
;; st_ino) pair, which is what makes two hard links to one file the same key;
;; Windows answers null, as its provider does. It answered nil everywhere.
;; toString and hashCode are UnixFileKey's: dev in unsigned hex, ino as a signed
;; long, and each folded to an int and summed.
(define (nio-buf-file-key lay buf)
  (make-jhost "file-key"
              (cons (bitwise-and (nio-layout-dev-ref lay buf) #xFFFFFFFFFFFFFFFF)
                    (bytevector-u64-ref buf 8 (native-endianness)))))
(define (nio-file-key fp follow?)
  (let ((buf (and (not (nio-windows?)) (nio-stat-buf fp follow?))))
    (if buf (nio-buf-file-key (nio-stat-layout) buf) jolt-nil)))
(define-jhost-tag-pred (file-key? t) (string=? t "file-key"))
(define (nio-s64 u) (if (>= u #x8000000000000000) (- u #x10000000000000000) u))
(define (nio-file-key-string k)
  (let ((dev (car (jhost-state k))) (ino (cdr (jhost-state k))))
    (string-append "(dev=" (string-downcase (number->string dev 16)) ",ino=" (number->string (nio-s64 ino)) ")")))
(define (nio-file-key-hash k)
  (define (fold x) (bitwise-and (bitwise-xor x (bitwise-arithmetic-shift-right x 32)) #xFFFFFFFF))
  (let ((h (bitwise-and (+ (fold (car (jhost-state k))) (fold (cdr (jhost-state k)))) #xFFFFFFFF)))
    (if (>= h #x80000000) (- h #x100000000) h)))
(register-host-methods! "file-key"
  (list (cons "toString" (lambda (self) (nio-file-key-string self)))
        (cons "hashCode" (lambda (self) (nio-file-key-hash self)))
        (cons "equals"   (lambda (self o) (and (file-key? o) (equal? (jhost-state self) (jhost-state o)))))))
(register-str-render! file-key? nio-file-key-string)
(register-eq-arm! (lambda (a b) (and (file-key? a) (file-key? b)))
                  (lambda (a b) (equal? (jhost-state a) (jhost-state b))))
(register-hash-arm! file-key? nio-file-key-hash)
(let ((files-final
       (list
        (cons "isSameFile" (lambda (a b) (nio-same-file? a b)))
        (cons "copy" (lambda (src dst . opts)
                       (cond ((or (in-stream? src) (user-in-stream? src)) (nio-copy-in src dst opts))
                             ((or (out-stream? dst) (user-out-stream? dst)) (nio-copy-out src dst))
                             (else (nio-copy src dst opts))))))))
  (set! files-accum-chunks (cons files-final files-accum-chunks)))

;; getOwner resolves the real owning user (stat st_uid -> getpwuid -> pw_name),
;; so it distinguishes root-owned paths from user files.
(define c-getpwuid (jolt-foreign-proc-safe "getpwuid" '(unsigned-int) 'iptr))
(define (nio-cstr-at addr)                      ; a NUL-terminated C string at a raw address
  (let loop ((i 0) (acc '()))
    (let ((b (sa-foreign-ref 'unsigned-8 addr i)))
      (if (= b 0) (list->string (map integer->char (reverse acc)))
          (loop (+ i 1) (cons b acc))))))
;; uid/gid -> name through getpwuid(3)/getgrgid(3); pw_name and gr_name are
;; each struct's first member. A number with no entry is named by the number,
;; as the JDK's UnixUserPrincipals.fromUid/fromGid name it.
(define c-getgrgid (jolt-foreign-proc-safe "getgrgid" '(unsigned-int) 'iptr))
(define (nio-uid->name uid)
  (and c-getpwuid (let ((pw (c-getpwuid uid))) (and (not (= 0 pw)) (nio-cstr-at (sa-foreign-ref 'iptr pw 0))))))
(define (nio-gid->name gid)
  (and c-getgrgid (let ((gr (c-getgrgid gid))) (and (not (= 0 gr)) (nio-cstr-at (sa-foreign-ref 'iptr gr 0))))))
(define (nio-uid-principal uid) (make-jhost "user-principal" (or (nio-uid->name uid) (number->string uid))))
(define (nio-gid-principal gid) (make-jhost "group-principal" (or (nio-gid->name gid) (number->string gid))))
;; user-principal values compare and hash by name, and so do group-principal
;; values; a user is never equal to a group, as in the JDK.
(define-jhost-tag-pred (nio-userprin? t) (string=? t "user-principal"))
(define-jhost-tag-pred (nio-groupprin? t) (string=? t "group-principal"))
(register-eq-arm! (lambda (a b) (and (nio-userprin? a) (nio-userprin? b)))
                  (lambda (a b) (string=? (jhost-state a) (jhost-state b))))
(register-hash-arm! nio-userprin? (lambda (x) (string-hash (jhost-state x))))
(register-eq-arm! (lambda (a b) (and (nio-groupprin? a) (nio-groupprin? b)))
                  (lambda (a b) (string=? (jhost-state a) (jhost-state b))))
(register-hash-arm! nio-groupprin? (lambda (x) (string-hash (jhost-state x))))
(register-host-methods! "group-principal"
  (list (cons "getName" (lambda (self) (jhost-state self)))
        (cons "toString" (lambda (self) (jhost-state self)))))
(register-str-render! nio-groupprin? (lambda (x) (jhost-state x)))

;; ---- attribute snapshots (jolt-lang/jolt#1804) ---------------------------------
;; readAttributes in both forms, getAttribute, getLastModifiedTime, size,
;; getPosixFilePermissions, getOwner and walkFileTree's attributes all answer from
;; ONE stat(2) (lstat(2) under NOFOLLOW_LINKS) taken when they are called, which
;; is what the JDK's UnixFileAttributes.get does. That stat is also the existence
;; check. Checking first and reading after left a window in which a file deleted
;; between the two answered epoch 0 for its times, rwxr-xr-x for its
;; permissions and $USER for its owner. Now the failed stat is the errno's
;; exception (NoSuchFileException for ENOENT) naming the path as the caller wrote
;; it.
;;
;; A BasicFileAttributes or PosixFileAttributes value IS the snapshot: its getters
;; decode the buffer that stat filled, so they never throw and they answer the
;; values as they were when readAttributes ran, a getter called after a delete
;; included.
;;
;; A snapshot is #(buf link? btime live):
;;   buf    the struct stat bytes, or on Windows GetFileAttributesExW's
;;          WIN32_FILE_ATTRIBUTE_DATA; #f for a live snapshot
;;   link?  the entry described is a symbolic link read as itself
;;   btime  Linux's birth time, from statx(2) because struct stat has none; #f
;;          when not asked for or the filesystem keeps none (creationTime is then
;;          the mtime, the JDK's fallback too)
;;   live   for a host with no verified stat layout, and a Windows reparse point
;;          read through, the basic attributes read one by one at snapshot time,
;;          as an alist; #f otherwise
(define nio-S-IFMT  #o170000)
(define nio-S-IFDIR #o040000)
(define nio-S-IFREG #o100000)
(define nio-S-IFLNK #o120000)
(define nio-basic-attr-names
  '("lastModifiedTime" "lastAccessTime" "creationTime" "size"
    "isDirectory" "isRegularFile" "isSymbolicLink" "isOther" "fileKey"))
(define nio-posix-attr-names (append nio-basic-attr-names '("permissions" "owner" "group")))
(define nio-unix-attr-names
  (append nio-posix-attr-names '("mode" "ino" "dev" "rdev" "nlink" "uid" "gid" "ctime")))

;; The snapshot of FP, through a link (FOLLOW?) or of the link itself. BTIME?
;; asks for Linux's birth time too, a second call (statx), so only a caller that
;; may read creationTime pays for it.
(define (nio-snapshot fp follow? shown btime?)
  (let ((lay (and (not (nio-windows?)) (nio-stat-layout)))
        (stat (if follow? c-stat c-lstat)))
    (cond
      ((and lay stat)
       (let ((buf (make-bytevector 256 0)))
         (let-values (((r err) (io-call+errno (stat fp buf))))
           (unless (= r 0)
             (if (> err 0) (nio-errno-throw shown #f err) (nio-no-such-file shown)))
           (vector buf
                   (= nio-S-IFLNK (bitwise-and (nio-layout-mode-ref lay buf) nio-S-IFMT))
                   (and btime? (not (nio-layout-birth-off lay)) (nio-statx-btime fp follow?))
                   #f))))
      ((nio-windows?)
       (let ((data (win32-file-attribute-data fp)))
         (cond ((and data (not (win32-times-need-handle?
                                (bytevector-u32-ref data 0 (endianness little)) follow?)))
                (vector data #f #f #f))
               ((or data (file-exists? fp)) (nio-live-snapshot fp follow? shown))
               (else (nio-no-such-file shown)))))
      (else (nio-live-snapshot fp follow? shown)))))

;; The attributes read one at a time, for a host with no struct stat layout to
;; decode. Read eagerly, so the getters still answer what was there at the read;
;; a time whose read fails on a path that has gone since is NoSuchFileException,
;; not the millisecond mtime Chez answers 0 for.
(define (nio-live-snapshot fp follow? shown)
  (let ((link? (and (not follow?) (nio-is-symlink? fp))))
    (unless (or link? (file-exists? fp)) (nio-no-such-file shown))
    (vector #f link? #f
            (map (lambda (nm) (cons nm (nio-live-attr fp nm link? shown))) nio-basic-attr-names))))
(define (nio-live-attr fp nm link? shown)
  (cond
    ((member nm '("lastModifiedTime" "lastAccessTime" "creationTime"))
     (or (nio-read-time fp nm (not link?))
         (and (not (string=? nm "lastModifiedTime")) (nio-read-time fp "lastModifiedTime" (not link?)))
         (if (or link? (file-exists? fp))
             (make-file-time (file-mtime-millis fp))
             (nio-no-such-file shown))))
    ((string=? nm "size")
     (if link? (bytevector-length (string->utf8 (or (nio-readlink fp) ""))) (nio-size fp shown)))
    ((string=? nm "isDirectory")    (and (not link?) (file-directory? fp) #t))
    ((string=? nm "isRegularFile")  (and (not link?) (file-regular? fp) #t))
    ((string=? nm "isSymbolicLink") link?)
    ((string=? nm "isOther")        (and (not link?) (file-exists? fp)
                                         (not (file-directory? fp)) (not (file-regular? fp)) #t))
    ((string=? nm "fileKey")        (nio-file-key fp (not link?)))
    (else jolt-nil)))
;; File.length (java/io.ss) is a stat: st_size without opening the path, 0 when
;; stat fails, as the JDK answers. Installed into io.ss's hook.
(define (nio-stat-file-size fp)
  (let ((lay (and (not (nio-windows?)) (nio-stat-layout))))
    (cond
      ((and lay c-stat)
       (let ((buf (make-bytevector 256 0)))
         (let-values (((r err) (io-call+errno (c-stat fp buf))))
           (if (= r 0)
               (bytevector-s64-ref buf (nio-layout-size-off lay) (native-endianness))
               0))))
      ((nio-windows?)
       (let ((data (guard (_ (#t #f)) (win32-file-attribute-data fp))))
         (if data
             (+ (* (bytevector-u32-ref data 28 (endianness little)) #x100000000)
                (bytevector-u32-ref data 32 (endianness little)))
             0)))
      (else (guard (_ (#t 0)) (nio-size fp))))))
(set! file-stat-size nio-stat-file-size)

;; What getOwner answered on a host with no stat layout before snapshots.
(define (nio-owner-without-layout)
  (when c-stat (nio-stat-layout-guard! "getOwner"))
  (make-jhost "user-principal" (or (getenv "USER") "")))

;; Attribute NM of snapshot S, for a name its view has already accepted.
(define (nio-snap-ref s nm)
  (let ((buf (vector-ref s 0)) (live (vector-ref s 3)))
    (cond
      (live
       (cond ((assoc nm live) => cdr)
             ((string=? nm "owner") (nio-owner-without-layout))
             ;; posix/unix attributes have nothing to be read from here: the
             ;; host has no verified layout, or no stat(2) entry to call (glibc
             ;; before 2.33 exports none)
             (else (jolt-throw (jolt-host-throwable "java.lang.UnsupportedOperationException"
                                 (string-append "'" nm "' is not supported on this host: no struct stat for "
                                                (sa-host-tag)))))))
      ((nio-windows?) (nio-win32-data-ref buf nm))
      (else (nio-stat-buf-ref (nio-stat-layout) buf (vector-ref s 2) nm)))))

(define (nio-stat-buf-ref lay buf btime nm)
  (define (u32 off) (bytevector-u32-ref buf off (native-endianness)))
  (let* ((mode (nio-layout-mode-ref lay buf)) (ifmt (bitwise-and mode nio-S-IFMT)))
    (cond
      ((string=? nm "lastModifiedTime") (nio-stat-file-time buf (nio-layout-mtime-off lay)))
      ((string=? nm "lastAccessTime")   (nio-stat-file-time buf (nio-layout-atime-off lay)))
      ((string=? nm "creationTime")
       (cond ((nio-layout-birth-off lay) => (lambda (off) (nio-stat-file-time buf off)))
             (btime btime)
             (else (nio-stat-file-time buf (nio-layout-mtime-off lay)))))
      ((string=? nm "size")           (bytevector-s64-ref buf (nio-layout-size-off lay) (native-endianness)))
      ((string=? nm "isDirectory")    (= ifmt nio-S-IFDIR))
      ((string=? nm "isRegularFile")  (= ifmt nio-S-IFREG))
      ((string=? nm "isSymbolicLink") (= ifmt nio-S-IFLNK))
      ((string=? nm "isOther")        (not (memv ifmt (list nio-S-IFDIR nio-S-IFREG nio-S-IFLNK))))
      ((string=? nm "fileKey")        (nio-buf-file-key lay buf))
      ((string=? nm "permissions")    (nio-mode->perm-set mode))
      ((string=? nm "owner")          (nio-uid-principal (nio-layout-uid-ref lay buf)))
      ((string=? nm "group")          (nio-gid-principal (u32 (nio-layout-gid-off lay))))
      ((string=? nm "mode")           mode)
      ((string=? nm "ino")            (bytevector-s64-ref buf 8 (native-endianness)))
      ((string=? nm "dev")            (nio-layout-dev-long lay buf))
      ((string=? nm "rdev")           (nio-layout-rdev-ref lay buf))
      ((string=? nm "nlink")          (nio-layout-nlink-ref lay buf))
      ((string=? nm "uid")            (nio-layout-uid-ref lay buf))
      ((string=? nm "gid")            (u32 (nio-layout-gid-off lay)))
      ((string=? nm "ctime")          (nio-stat-file-time buf (nio-layout-ctime-off lay)))
      (else jolt-nil))))

;; WIN32_FILE_ATTRIBUTE_DATA: dwFileAttributes@0, the creation, access and write
;; FILETIMEs @4 @12 @20, nFileSizeHigh@28, nFileSizeLow@32 -- what the JDK's
;; WindowsFileAttributes reads. No symbolic link reaches here (a reparse point
;; read through takes a live snapshot), and Windows has no file key.
(define (nio-win32-data-ref data nm)
  (define (u32 off) (bytevector-u32-ref data off (endianness little)))
  (let ((dir? (not (= 0 (bitwise-and (u32 0) #x10)))))   ; FILE_ATTRIBUTE_DIRECTORY
    (cond
      ((string=? nm "creationTime")     (make-file-time-ns (win32-filetime-at data 4)))
      ((string=? nm "lastAccessTime")   (make-file-time-ns (win32-filetime-at data 12)))
      ((string=? nm "lastModifiedTime") (make-file-time-ns (win32-filetime-at data 20)))
      ((string=? nm "size")             (+ (* (u32 28) #x100000000) (u32 32)))
      ((string=? nm "isDirectory")      dir?)
      ((string=? nm "isRegularFile")    (not dir?))
      ((string=? nm "owner")            (nio-owner-without-layout))
      ((member nm '("isSymbolicLink" "isOther")) #f)
      (else jolt-nil))))

;; ---- Files.copy, move and isSameFile ----------------------------------------------
;; UnixFileSystem.copy and move, and WindowsFileCopy's, in their order: the source is
;; looked at first, and a source that is missing or cannot be read is raised naming
;; it. Then the target, which is left alone when it is the source itself under another
;; path. Only then does REPLACE_EXISTING delete it, so nothing that can go wrong with
;; the source costs the target's bytes.

;; What names the file at FP whatever path leads there (the platform seam's path-id),
;; or #f. A file system that keeps no ids answers zeros for every file.
(define (nio-path-id fp follow?)
  (let ((id ((vector-ref (fc-ops) 12) fp follow?)))
    (and id (not (equal? id '(0 . 0))) id)))
;; FP with its links resolved, all but one FP itself is when FOLLOW? is #f.
(define (nio-resolved-path fp follow?)
  (if (or follow? (not (nio-is-symlink? fp)))
      (or (nio-realpath fp) fp)
      (let ((parent (nio-up fp)))
        (string-append (or (nio-realpath (if (string=? parent "") "." parent)) parent) "/" (path-last fp)))))
;; Do A and B, which both exist, lead to one file? By id; where the host has none to
;; give (no stat(2) to call: glibc before 2.33 exports none) by the resolved paths,
;; which tell everything but two hard links.
(define (nio-one-file? a follow-a? b follow-b?)
  (let ((ia (nio-path-id a follow-a?)) (ib (nio-path-id b follow-b?)))
    (if (and ia ib)
        (equal? ia ib)
        (string=? (nio-resolved-path a follow-a?) (nio-resolved-path b follow-b?)))))
(define (nio-same-file? a b)
  (or (string=? (nio-shown a) (nio-shown b))
      (let* ((fa (nfp a)) (fb (nfp b)) (ia (nio-path-id fa #t)) (ib (nio-path-id fb #t)))
        (if (and ia ib)
            (equal? ia ib)
            (begin
              (nio-snapshot fa #t (nio-shown a) #f)        ; raises for a missing one
              (nio-snapshot fb #t (nio-shown b) #f)
              (nio-one-file? fa #t fb #t))))))

;; The options of a copy or a move as symbols. REFUSED is the one the operation does
;; not take; it, and anything else that is no copy option, is
;; UnsupportedOperationException with the message UNKNOWN-MSG makes of its name, and
;; null NullPointerException.
(define (nio-copy-option-syms opts refused unknown-msg)
  (map (lambda (o)
         (cond ((jolt-nil? o) (throw-jvm 'NullPointerException jolt-nil))
               ((link-option? o) 'nofollow-links)
               ((let ((sym (copt-sym o))) (and (not (eq? sym refused)) sym)))
               (else (throw-jvm 'UnsupportedOperationException (unknown-msg (jolt-str-piece o))))))
       (npath-spread-args opts)))

;; Is the target D of a copy or move of S the source itself? #t when the two are one
;; file, and then there is nothing to do. Otherwise nothing is at D once this answers:
;; what was there is FileAlreadyExistsException without REPLACE_EXISTING and deleted
;; with it. One that cannot be deleted is raised naming the target
;; (AccessDeniedException for a file held open or an unwritable directory), never the
;; source (jolt-lang/jolt#1263).
(define (nio-target-is-source? s follow? d shown-d replace?)
  (and (nio-dest-present? d)
       (or (nio-one-file? s follow? d #f)
           (begin
             (unless replace? (nio-already-exists shown-d))
             (nio-delete1 d #t shown-d)
             #f))))

;; What S is to a copy: 'link for a symbolic link that is not followed, 'directory,
;; or 'file.
(define (nio-entry-kind s snap follow?)
  (cond ((and (not follow?) (nio-is-symlink? s)) 'link)
        ((nio-snap-ref snap "isDirectory") 'directory)
        (else 'file)))
;; The permission bits a copy of S is made with, S's own: from the snapshot, or from
;; Chez where the host has no struct stat to read them in.
(define (nio-entry-mode s snap)
  (bitwise-and #o7777
    (cond ((nio-windows?) #o666)
          ((vector-ref snap 0) (nio-snap-ref snap "mode"))
          (else (get-mode s)))))

;; Under COPY_ATTRIBUTES a copy also gets the source's owner, group and exact
;; permissions, by descriptor, so that a path swapped for a link meanwhile leads
;; nowhere. One the process may not give away keeps the owner and permissions it was
;; made with, as on the JDK: a set-user-ID bit never lands on another owner's file.
(define c-fchown
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "fchown" '(int unsigned-int unsigned-int) 'int)))
(define c-fchmod
  (and (not (nio-windows?)) (jolt-foreign-proc-safe "fchmod" '(int int) 'int)))
(define c-lchown
  (and (not (nio-windows?)) (jolt-foreign-proc-collect-safe "lchown" '(cstring unsigned-int unsigned-int) 'int)))
(define (nio-give-owner+mode! fd s snap)
  (when (and c-fchown c-fchmod (vector-ref snap 0)
             (= 0 (c-fchown fd (nio-snap-ref snap "uid") (nio-snap-ref snap "gid"))))
    (c-fchmod fd (nio-entry-mode s snap))))
(define (nio-give-times! d shown-d snap)
  (nio-mtime-set-or-raise! shown-d
    (set-file-times-ns! d (file-time-ns (nio-snap-ref snap "lastAccessTime"))
                        (file-time-ns (nio-snap-ref snap "lastModifiedTime")) #f)))

;; Run THUNK, which finishes the new entry D. When it does not get to its end (it
;; raised, or its fiber was killed) DELETE! takes the unfinished entry away.
(define (nio-or-delete! d delete! thunk)
  (let ((done? #f))
    (dynamic-wind
      jolt-finally-in
      (lambda () (thunk) (set! done? #t))
      (lambda () (unless done? (delete! d))))))

;; Copy the entry S, of KIND and SNAP, to D, where nothing is: READY answers whether
;; to go on, once S is open and known to be readable.
(define (nio-copy-entry! s snap kind d shown-s shown-d attributes? ready)
  (case kind
    ((link)
     (when (ready)
       (nio-make-symlink! d (or (nio-readlink s) "") shown-d)
       (when (and attributes? c-lchown (vector-ref snap 0))
         (c-lchown d (nio-snap-ref snap "uid") (nio-snap-ref snap "gid")))))
    ((directory)
     (let ((err (nio-access-errno s access-r-ok)))
       (unless (eqv? err 0) (nio-errno-throw shown-s #f err)))
     (when (ready)
       (nio-make-directory! d shown-d (nio-entry-mode s snap))
       (when attributes?
         (nio-or-delete! d delete-directory
           (lambda ()
             (unless (nio-windows?)
               (let ((fd (guard (_ (#t #f)) (fc-posix-open d shown-d '(read nofollow-links) 0))))
                 (when fd (nio-give-owner+mode! fd s snap) (fc-posix-close! fd))))
             (nio-give-times! d shown-d snap))))))
    (else
     (io-note-file-read! s)
     (let ((in (vector-ref (nio-native-port s shown-s '(read) 'input) 0)))
       (dynamic-wind
         jolt-finally-in
         (lambda ()
           (when (ready) (nio-copy-file! in s snap d shown-d attributes?)))
         (lambda () (close-port in)))))))
;; The bytes of IN, the file S open, to the new file D, a chunk at a time.
(define (nio-copy-file! in s snap d shown-d attributes?)
  (let* ((opened (nio-native-port d shown-d '(write create-new) 'output (nio-entry-mode s snap)))
         (out (vector-ref opened 0)))
    (nio-or-delete! d delete-file
      (lambda ()
        (dynamic-wind
          jolt-finally-in
          (lambda ()
            (let ((buf (make-bytevector 65536)))
              (let loop ()
                (let ((n (get-bytevector-n! in buf 0 65536)))
                  (unless (eof-object? n)
                    (put-bytevector out buf 0 n)
                    (loop)))))
            (when attributes? (nio-give-owner+mode! (vector-ref opened 3) s snap)))
          (lambda () (close-port out)))
        (when attributes? (nio-give-times! d shown-d snap))))))

(define (nio-copy src dst opts)
  (let* ((syms (nio-copy-option-syms opts 'atomic-move
                 (lambda (name) (string-append "Unsupported copy option: " name))))
         (follow? (not (memq 'nofollow-links syms)))
         (s (nfp src)) (d (nfp dst)) (shown-d (nio-shown dst))
         (snap (nio-snapshot s follow? (nio-shown src) #f)))
    (nio-copy-entry! s snap (nio-entry-kind s snap follow?) d (nio-shown src) shown-d
                     (memq 'copy-attributes syms)
                     (lambda () (not (nio-target-is-source? s follow? d shown-d (memq 'replace-existing syms)))))
    (->path dst)))
;; copy(InputStream, Path, CopyOption...): the stream's bytes become the file, made
;; anew as newOutputStream makes it with CREATE_NEW, a chunk at a time
;; (io-streams.ss copy-bytes-into!), so the stream never has to fit in memory; the
;; count is answered.
(define (nio-copy-in in dst opts)
  (for-each (lambda (o)
              (cond ((eq? (copt-sym o) 'replace-existing) (void))
                    ((jolt-nil? o) (throw-jvm 'NullPointerException "options contains 'null'"))
                    (else (throw-jvm 'UnsupportedOperationException
                                     (string-append (jolt-str-piece o) " not supported")))))
            (npath-spread-args opts))
  (let ((d (nfp dst)) (shown (nio-shown dst)))
    (when (nio-opts-have? opts copt-sym 'replace-existing) (nio-delete1 d #t shown))
    (let ((out (vector-ref (nio-native-port d shown '(write create-new) 'output) 0)))
      (->num (dynamic-wind
               jolt-finally-in
               (lambda () (copy-bytes-into! in out "UTF-8" (lambda (bv) (put-bytevector out bv))))
               (lambda () (close-port out)))))))
;; copy(Path, OutputStream): the file's bytes into the stream a chunk at a time; the
;; count is answered.
(define (nio-copy-out src out)
  (let ((s (nfp src)))
    (unless (nio-dest-present? s) (nio-no-such-file (nio-shown src)))
    (io-note-file-read! s)
    (let ((port (nio-open-input-port s (nio-shown src))))
      (->num (dynamic-wind
               jolt-finally-in
               (lambda ()
                 (copy-port-chunks! src port
                   (lambda (bv)
                     (record-method-dispatch out "write"
                       (list->cseq (list (na-byte-array bv) (->num 0) (->num (bytevector-length bv))))))))
               (lambda () (close-port port)))))))

;; rename(2), or its Windows kin: #f when the target is on another file system
;; (EXDEV, or EISDIR), where a move copies and deletes; any other failure is the
;; errno's exception, naming both paths.
(define (nio-rename? s d shown-s shown-d)
  (if (nio-windows?)
      (begin (nio-fs-call s (lambda () (rename-file s d)) shown-s) #t)
      (let-values (((r err) (io-call+errno (c-rename s d))))
        (cond ((= r 0) #t)
              ((or (= err nio-EXDEV) (= err nio-EISDIR)) #f)
              (else (nio-errno-throw shown-s shown-d err))))))
;; The move between two file systems: a copy of the entry with its attributes, then
;; the source deleted; a directory goes this way only when it is empty. When the
;; source cannot be deleted the copy is taken away again, so there is one of them
;; either way.
(define (nio-move-by-copy! s snap d shown-s shown-d)
  (let ((kind (nio-entry-kind s snap #f)))
    (nio-copy-entry! s snap kind d shown-s shown-d #t (lambda () #t))
    (nio-or-delete! d (if (eq? kind 'directory) delete-directory delete-file)
      (lambda () (nio-delete1 s #f shown-s)))))
(define (nio-move src dst opts)
  (let ((syms (nio-copy-option-syms opts 'copy-attributes
                (lambda (name) (string-append "Unsupported option: " name))))
        (s (nfp src)) (d (nfp dst)) (shown-s (nio-shown src)) (shown-d (nio-shown dst)))
    (if (memq 'atomic-move syms)
        (nio-atomic-move! s d shown-s shown-d)
        (let ((snap (nio-snapshot s #f shown-s #f)))
          (when (eq? (nio-entry-kind s snap #f) 'directory)
            (let ((err (nio-access-errno s access-w-ok)))
              (unless (eqv? err 0) (nio-errno-throw shown-s #f err))))
          (unless (or (nio-target-is-source? s #f d shown-d (memq 'replace-existing syms))
                      (nio-rename? s d shown-s shown-d))
            (nio-move-by-copy! s snap d shown-s shown-d))))
    (->path dst)))

;; ---- the views: which attribute names a "view:names" spec may ask for ----------
;; AbstractFileSystemProvider.readAttributes: the view is what precedes the
;; first ':' ("basic" without one), the names are split on ',' as String.split
;; does (trailing empties dropped), and "*" is every name of the view. An empty
;; view is IllegalArgumentException naming the spec, a view the host has not
;; UnsupportedOperationException, and a name the view has not
;; IllegalArgumentException -- with the view prefixed only by the owner view,
;; whose implementation words it that way. All of that is settled before the
;; stat, so a bad spec on a missing path is the spec's error.
(define (nio-view-attr-names spec view)
  (cond ((string=? view "") (throw-jvm 'IllegalArgumentException spec))
        ((string=? view "basic") nio-basic-attr-names)
        ((string=? view "owner") '("owner"))
        ((and (string=? view "posix") (not (nio-windows?))) nio-posix-attr-names)
        ((and (string=? view "unix") (not (nio-windows?))) nio-unix-attr-names)
        ((and (string=? view "dos") (nio-dos-view?)) nio-dos-attr-names)
        (else (throw-jvm 'UnsupportedOperationException (string-append "View '" view "' not available")))))
(define (nio-java-split-commas s)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((= i (string-length s))
           (if (null? acc)
               (list s)                       ; no comma: String.split answers the input
               (let drop ((xs (cons (substring s start i) acc)))
                 (if (and (pair? xs) (string=? (car xs) "")) (drop (cdr xs)) (reverse xs)))))
          ((char=? (string-ref s i) #\,) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc)))
          (else (loop (+ i 1) start acc)))))
;; SPEC -> the attribute names it asks for, validated against its view. The
;; owner view reads the owner as it accepts its first name and only then meets
;; a bad one (FileOwnerAttributeViewImpl), so for it TAKE! -- the caller's
;; snapshot -- runs at that point: "owner:owner,size" on a missing path is
;; NoSuchFileException, on a present one IllegalArgumentException.
(define (nio-attr-spec-names spec take!)
  (let* ((colon (let loop ((j 0)) (cond ((>= j (string-length spec)) #f)
                                        ((char=? (string-ref spec j) #\:) j) (else (loop (+ j 1))))))
         (view (if colon (substring spec 0 colon) "basic"))
         (names-part (if colon (substring spec (+ colon 1) (string-length spec)) spec))
         (allowed (nio-view-attr-names spec view)))
    (let loop ((ns (nio-java-split-commas names-part)) (acc '()))
      (cond ((null? ns) (reverse acc))
            ((or (string=? (car ns) "*") (member (car ns) allowed))
             (when (and (string=? view "owner") (null? acc)) (take!))
             (loop (cdr ns) (if (string=? (car ns) "*") (append (reverse allowed) acc) (cons (car ns) acc))))
            (else (throw-jvm 'IllegalArgumentException
                             (string-append "'" (if (string=? view "owner") "owner:" "") (car ns)
                                            "' not recognized")))))))

;; readAttributes(path, Class) -> the snapshot as a BasicFileAttributes or
;; PosixFileAttributes value, the methods of each answering from it.
(define (nio-attrs-getter nm) (lambda (self) (nio-snap-ref (jhost-state self) nm)))
(define nio-basic-attr-methods
  (map (lambda (nm) (cons nm (nio-attrs-getter nm))) nio-basic-attr-names))
(register-host-methods! "basic-attrs" nio-basic-attr-methods)
(register-host-methods! "posix-attrs"
  (append nio-basic-attr-methods
          (map (lambda (nm) (cons nm (nio-attrs-getter nm))) '("permissions" "owner" "group"))))
(define (make-basic-attrs snap) (make-jhost "basic-attrs" snap))

(let ((files-owner2
       (list (cons "getOwner" (lambda (p . opts)
                                (if (nio-windows?)
                                    ;; the owner view is the ACL view's owner there
                                    (win32-get-owner (nfp p) (nio-shown p) (not (nio-opts-nofollow? opts)))
                                    (nio-snap-ref (nio-snapshot (nfp p) (not (nio-opts-nofollow? opts)) (nio-shown p) #f)
                                                  "owner")))))))
  (set! files-accum-chunks (cons files-owner2 files-accum-chunks)))

;; ---- the host filesystem's channels, stores and owners ------------------------
;; Files.newByteChannel: on the JDK the default provider's newByteChannel is
;; newFileChannel, so the answer is the channel FileChannel/open builds
;; (nio-host-file-channel): sun.nio.ch.FileChannelImpl, with its option checks,
;; locks, force, transfers, interrupts and FIFO waits.
(define (nio-host-byte-channel p . opts) (apply nio-host-file-channel p opts))

;; Files.getFileStore: the mounted filesystem a path lives on, read through
;; statfs(2). The struct is an ABI, so each host names its own offsets (as the
;; stat layouts above do) and a host with none refuses rather than reading
;; garbage. Linux names the mount from /proc/self/mounts, macOS from the
;; statfs record itself.
;;   #(block-size-offset block-size-width blocks bfree bavail flags-offset
;;     type-name-offset mount-on-offset mount-from-offset)
(define c-statfs (or (jolt-foreign-proc-collect-safe "statfs$INODE64" '(cstring buf) 'int)
                     (jolt-foreign-proc-collect-safe "statfs" '(cstring buf) 'int)))
(define nio-statfs-layout
  (case (sa-os-family)
    ((macos) (vector 0 4 8 16 24 64 72 88 1112))
    ((linux) (vector 72 8 16 24 32 80 #f #f #f))
    (else #f)))
(define (nio-statfs fp shown)
  (unless (and c-statfs nio-statfs-layout)
    (throw-jvm 'UnsupportedOperationException
               (string-append "getFileStore is not supported on this host: " (sa-host-tag))))
  (let ((buf (make-bytevector 4096 0)))
    (let-values (((r err) (io-call+errno (c-statfs fp buf))))
      (unless (= 0 r)
        (if (= err nio-ENOENT)
            (nio-no-such-file shown)
            (nio-fs-detail shown (and c-strerror (c-strerror err))))))
    buf))
(define (nio-bv-cstr bv off)
  (let loop ((i off))
    (if (or (>= i (bytevector-length bv)) (= 0 (bytevector-u8-ref bv i)))
        (let ((out (make-bytevector (- i off))))
          (bytevector-copy! bv off out 0 (- i off))
          (utf8-bytes->string out))
        (loop (+ i 1)))))
;; Linux: the /proc/self/mounts row whose mount point is the longest prefix of
;; the real path; its device and type are the store's name and type.
(define (nio-split-spaces line)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((= i (string-length line))
           (reverse (if (> i start) (cons (substring line start i) acc) acc)))
          ((char=? (string-ref line i) #\space)
           (loop (+ i 1) (+ i 1) (if (> i start) (cons (substring line start i) acc) acc)))
          (else (loop (+ i 1) start acc)))))
(define (nio-unescape-mount s)                 ; /proc/mounts writes " " as \040
  (let loop ((i 0) (acc '()))
    (cond ((= i (string-length s)) (list->string (reverse acc)))
          ((and (char=? (string-ref s i) #\\) (<= (+ i 4) (string-length s))
                (string->number (substring s (+ i 1) (+ i 4)) 8))
           => (lambda (n) (loop (+ i 4) (cons (integer->char n) acc))))
          (else (loop (+ i 1) (cons (string-ref s i) acc))))))
(define (nio-mount-covers? dir real)
  (or (string=? dir "/")
      (string=? dir real)
      (and (> (string-length real) (string-length dir))
           (string=? (substring real 0 (string-length dir)) dir)
           (char=? (string-ref real (string-length dir)) #\/))))
(define (nio-proc-mount-entry real)
  (let ((rows (guard (e (#t '()))
                (call-with-input-file "/proc/self/mounts"
                  (lambda (in)
                    (let loop ((acc '()))
                      (let ((l (get-line in)))
                        (if (eof-object? l) (reverse acc) (loop (cons l acc))))))))))
    (let loop ((rows rows) (best #f) (best-len -1))
      (if (null? rows)
          best
          (let* ((fields (nio-split-spaces (car rows)))
                 (dir (and (>= (length fields) 3) (nio-unescape-mount (cadr fields)))))
            (if (and dir (> (string-length dir) best-len) (nio-mount-covers? dir real))
                (loop (cdr rows) (list (nio-unescape-mount (car fields)) dir (caddr fields))
                      (string-length dir))
                (loop (cdr rows) best best-len)))))))
;; #(name type mount-point read-only? block-size blocks free available)
(define (nio-host-file-store p)
  (let* ((fp (nfp p))
         (buf (nio-statfs fp (nio-shown p)))
         (lay nio-statfs-layout)
         (u64 (lambda (off) (bytevector-u64-native-ref buf off)))
         (bsize (if (= (vector-ref lay 1) 4)
                    (bytevector-u32-native-ref buf (vector-ref lay 0))
                    (u64 (vector-ref lay 0))))
         (flags (bytevector-u32-native-ref buf (vector-ref lay 5)))
         (entry (if (vector-ref lay 6)
                    (list (nio-bv-cstr buf (vector-ref lay 8)) (nio-bv-cstr buf (vector-ref lay 7))
                          (nio-bv-cstr buf (vector-ref lay 6)))
                    (or (nio-proc-mount-entry (or (nio-realpath fp) fp)) (list "" "/" "")))))
    (make-jhost "host-file-store"
                (vector (car entry) (caddr entry) (cadr entry) (odd? flags) bsize
                        (u64 (vector-ref lay 2)) (u64 (vector-ref lay 3)) (u64 (vector-ref lay 4))))))
(define (nio-store-ref self i) (vector-ref (jhost-state self) i))
(define (nio-store-space self i) (* (nio-store-ref self 4) (nio-store-ref self i)))
(register-host-methods! "host-file-store"
  (list
   (cons "name" (lambda (self) (nio-store-ref self 0)))
   (cons "type" (lambda (self) (nio-store-ref self 1)))
   (cons "toString" (lambda (self) (string-append (nio-store-ref self 2) " (" (nio-store-ref self 0) ")")))
   (cons "isReadOnly" (lambda (self) (nio-store-ref self 3)))
   (cons "getBlockSize" (lambda (self) (nio-store-ref self 4)))
   (cons "getTotalSpace" (lambda (self) (nio-store-space self 5)))
   (cons "getUnallocatedSpace" (lambda (self) (nio-store-space self 6)))
   (cons "getUsableSpace" (lambda (self) (nio-store-space self 7)))
   (cons "supportsFileAttributeView"
         (lambda (self view) (and (member (nio-view-name view) (nio-host-attribute-views)) #t)))
   (cons "getAttribute"
         (lambda (self attribute)
           (let ((a (npath-string-of attribute)))
             (cond ((string=? a "totalSpace") (nio-store-space self 5))
                   ((string=? a "unallocatedSpace") (nio-store-space self 6))
                   ((string=? a "usableSpace") (nio-store-space self 7))
                   (else (throw-jvm 'UnsupportedOperationException
                                    (string-append "'" a "' not recognized")))))))
   (cons "getFileStoreAttributeView" (lambda (self view) jolt-nil))))
(hashtable-set! jhost-tag->fqn "host-file-store" "java.nio.file.FileStore")
(set-jfile-space-hook!
  (lambda (fp kind)
    (guard (_ (#t 0))
      (if (not (file-exists? fp))
          0
          (let* ((buf (nio-statfs fp fp))
                 (lay nio-statfs-layout)
                 (u64 (lambda (off) (bytevector-u64-native-ref buf off)))
                 (bsize (if (= (vector-ref lay 1) 4)
                            (bytevector-u32-native-ref buf (vector-ref lay 0))
                            (u64 (vector-ref lay 0))))
                 (blocks (case kind
                           ((total)  (u64 (vector-ref lay 2)))
                           ((free)   (u64 (vector-ref lay 3)))
                           ((usable) (u64 (vector-ref lay 4)))
                           (else 0))))
            (* bsize blocks))))))

;; UserPrincipalNotFoundException carries the name in getName; its message is
;; null, as the JDK's is.
(define (nio-principal-not-found)
  (zip-throw "java.nio.file.attribute.UserPrincipalNotFoundException" #f))

;; Files.setOwner: chown(2) to the uid getpwnam(3) answers for the principal's
;; name. struct passwd keeps pw_uid at 16 on every 64-bit host here.
(define c-chown (jolt-foreign-proc-collect-safe "chown" '(cstring unsigned-int unsigned-int) 'int))
(define c-getpwnam (jolt-foreign-proc-collect-safe "getpwnam" '(cstring) 'iptr))
(define (nio-host-set-owner p owner)
  (if (nio-windows?)
      ;; the ACL view's owner (WindowsAclFileAttributeView.setOwner)
      (win32-set-owner! (nfp p) (nio-shown p) #t owner)
      (begin
        (unless (nio-userprin? owner)
          (throw-jvm 'ClassCastException "owner is not a java.nio.file.attribute.UserPrincipal"))
        (unless (and c-chown c-getpwnam)
          (throw-jvm 'UnsupportedOperationException "setOwner is not supported on this host"))
        ;; the principal's uid: its passwd entry's, or the number it names
        (let ((uid (nio-principal-id (jhost-state owner) #f)))
          (let ((fp (nfp p)))
            (let-values (((r err) (io-call+errno (c-chown fp uid #xFFFFFFFF))))
              (unless (= 0 r)
                (cond ((= err nio-ENOENT) (nio-no-such-file (nio-shown p)))
                      ((= err nio-EACCES)
                       (nio-fs-throw "java.nio.file.AccessDeniedException" (nio-shown p)))
                      (else (nio-fs-detail (nio-shown p) (and c-strerror (c-strerror err)))))))))))
  (->path p))

;; ---- attribute views, over any provider ---------------------------------------
;; A view reads and writes through the Files operations of its path's provider,
;; so a filesystem gets the views by answering readAttributes and setAttribute;
;; which views it offers is the list it hands nio-attribute-view, and a
;; read-only filesystem hands a REFUSE that every setter answers first, as the
;; JDK's zip filesystem checks writability before anything else.
(define (nio-view-name view)
  (let ((n (if (jclass? view) (jclass-name view) (npath-string-of view))))
    (cond ((string=? n "java.nio.file.attribute.BasicFileAttributeView") "basic")
          ((string=? n "java.nio.file.attribute.FileOwnerAttributeView") "owner")
          ((string=? n "java.nio.file.attribute.PosixFileAttributeView") "posix")
          ((string=? n "java.nio.file.attribute.DosFileAttributeView") "dos")
          ((string=? n "java.nio.file.attribute.AclFileAttributeView") "acl")
          ((string=? n "java.nio.file.attribute.UserDefinedFileAttributeView") "user")
          (else n))))
;; the views of FileSystem.supportedFileAttributeViews on each platform (JDK 21)
(define (nio-host-attribute-views)
  (case (sa-os-family)
    ((windows) '("basic" "owner" "dos" "acl" "user"))
    ((linux) '("basic" "owner" "posix" "unix" "dos" "user"))
    ((macos) '("basic" "owner" "posix" "unix" "user"))
    (else '("basic" "owner" "posix" "unix"))))
(define (nio-attribute-view supported . refuse)
  (lambda (p view . opts)
    (if (member (nio-view-name view) (if (procedure? supported) (supported) supported))
        (make-jhost (nio-view-tag (nio-view-name view))
                    (vector (nio-view-name view) p opts (and (pair? refuse) (car refuse))))
        jolt-nil)))
(define (nio-view-writable! self what)
  (let ((refuse (vector-ref (jhost-state self) 3)))
    (when refuse (refuse what))))
(define (nio-view-path self) (vector-ref (jhost-state self) 1))
(define (nio-view-call self op . args)
  (apply nio-files-call op (nio-view-path self) (append args (vector-ref (jhost-state self) 2))))
;; Each view is the interface it was asked for, with that interface's members:
;; the posix view is basic and owner both, plus setPermissions and setGroup, so
;; a basic view answers neither getOwner nor setPermissions, as on the JDK.
(define (nio-view-tag name)
  (cond ((string=? name "posix") "nio-posix-attribute-view")
        ((string=? name "owner") "nio-owner-attribute-view")
        (else "nio-basic-attribute-view")))
(define nio-view-name-member (cons "name" (lambda (self) (vector-ref (jhost-state self) 0))))
(define nio-basic-view-members
  (list
   (cons "readAttributes"
         (lambda (self)
           ;; a PosixFileAttributeView reads PosixFileAttributes, every other view
           ;; the basic ones
           (nio-view-call self "readAttributes"
                          (jolt-class-for (if (string=? (vector-ref (jhost-state self) 0) "posix")
                                              "java.nio.file.attribute.PosixFileAttributes"
                                              "java.nio.file.attribute.BasicFileAttributes")))))
   (cons "setTimes"
         (lambda (self modified access created)
           (nio-view-writable! self "setTimes")
           (for-each (lambda (attr value)
                       (unless (jolt-nil? value) (nio-view-call self "setAttribute" attr value)))
                     '("basic:lastModifiedTime" "basic:lastAccessTime" "basic:creationTime")
                     (list modified access created))
           jolt-nil))))
(define nio-owner-view-members
  (list
   (cons "getOwner" (lambda (self) (nio-view-call self "getOwner")))
   (cons "setOwner" (lambda (self owner)
                      (nio-view-writable! self "setOwner")
                      (nio-files-call "setOwner" (nio-view-path self) owner) jolt-nil))))
(register-host-methods! "nio-basic-attribute-view" (cons nio-view-name-member nio-basic-view-members))
(register-host-methods! "nio-owner-attribute-view" (cons nio-view-name-member nio-owner-view-members))
(register-host-methods! "nio-posix-attribute-view"
  (cons nio-view-name-member
        (append nio-basic-view-members nio-owner-view-members
                (list
                 (cons "setPermissions" (lambda (self perms)
                                          (nio-view-writable! self "setPermissions")
                                          (nio-files-call "setPosixFilePermissions" (nio-view-path self) perms)
                                          jolt-nil))
                 (cons "setGroup" (lambda (self group)
                                    (nio-view-writable! self "setGroup")
                                    (nio-view-call self "setAttribute" "posix:group" group)
                                    jolt-nil))))))
(hashtable-set! jhost-tag->fqn "nio-basic-attribute-view" "java.nio.file.attribute.BasicFileAttributeView")
(hashtable-set! jhost-tag->fqn "nio-owner-attribute-view" "java.nio.file.attribute.FileOwnerAttributeView")
(hashtable-set! jhost-tag->fqn "nio-posix-attribute-view" "java.nio.file.attribute.PosixFileAttributeView")

;; ---- the dos:, acl: and user: views ---------------------------------------------
;; The default filesystem offers the views the JDK 21 provider of each platform
;; does (FileSystem.supportedFileAttributeViews):
;;   Linux    basic owner posix unix dos user  dos is Samba's user.DOSATTRIB xattr
;;   macOS    basic owner posix unix user
;;   Windows  basic owner dos acl user         user is NTFS alternate data streams
;; user is the user.* extended attributes on Linux and macOS. Each platform's
;; half is behind the predicates below, so the shared code never asks which OS
;; it is on; the Win32 entries resolve on first use (define-win32-proc) and the
;; POSIX ones through jolt-foreign-proc-safe, so neither is bound at boot where
;; it does not exist.
(define (nio-dos-view?) (and (memq (sa-os-family) '(linux windows)) #t))
(define (nio-acl-view?) (nio-windows?))
(define (nio-user-view?) (and (or (nio-windows?) nio-xattr) #t))

;; ---- POSIX: descriptors for attribute access, extended attributes ------------
;; UnixPath.openForAttributeAccess: O_RDONLY, with O_NOFOLLOW when not following,
;; so a link read as itself is ELOOP ("... or unable to access attributes of
;; symbolic link") and a missing file the open's NoSuchFileException.
(define (nio-attr-open fp shown follow?)
  (let* ((o (fc-posix-oflags))
         (flags (if (or follow? (not o)) 0 (vector-ref o 6))))
    (let-values (((fd err) (io-call+errno (c-fc-open fp flags 0))))
      (when (< fd 0) (nio-errno-throw shown #f err))
      fd)))
(define (nio-with-attr-fd fp shown follow? proc)
  (let ((fd (nio-attr-open fp shown follow?)))
    (dynamic-wind jolt-finally-in (lambda () (proc fd)) (lambda () (fc-posix-close! fd)))))

;; f{get,set,list,remove}xattr over a descriptor as #(get set list remove), each
;; answering (values result errno); #f where there are none. macOS's take a
;; position and an options word, Linux's do not.
(define nio-xattr
  (case (sa-os-family)
    ((linux)
     (let ((get (jolt-foreign-proc-collect-safe "fgetxattr" '(int cstring buf size_t) 'iptr))
           (set (jolt-foreign-proc-collect-safe "fsetxattr" '(int cstring buf size_t int) 'int))
           (lst (jolt-foreign-proc-safe "flistxattr" '(int u8* size_t) 'iptr))
           (rm  (jolt-foreign-proc-collect-safe "fremovexattr" '(int cstring) 'int)))
       (and get set lst rm
            (vector (lambda (fd name buf n) (io-call+errno (get fd name buf n)))
                    (lambda (fd name buf n) (io-call+errno (set fd name buf n 0)))
                    (lambda (fd buf n) (io-call+errno (lst fd buf n)))
                    (lambda (fd name) (io-call+errno (rm fd name)))))))
    ((macos)
     (let ((get (jolt-foreign-proc-collect-safe "fgetxattr" '(int cstring buf size_t unsigned-32 int) 'iptr))
           (set (jolt-foreign-proc-collect-safe "fsetxattr" '(int cstring buf size_t unsigned-32 int) 'int))
           (lst (jolt-foreign-proc-safe "flistxattr" '(int u8* size_t int) 'iptr))
           (rm  (jolt-foreign-proc-collect-safe "fremovexattr" '(int cstring int) 'int)))
       (and get set lst rm
            (vector (lambda (fd name buf n) (io-call+errno (get fd name buf n 0 0)))
                    (lambda (fd name buf n) (io-call+errno (set fd name buf n 0 0)))
                    (lambda (fd buf n) (io-call+errno (lst fd buf n 0)))
                    (lambda (fd name) (io-call+errno (rm fd name 0)))))))
    (else #f)))
(define nio-ERANGE 34)                                            ; the same on both
(define nio-ENOATTR (if (eq? (sa-os-family) 'macos) 93 61))      ; ENOATTR / ENODATA
(define (nio-xattr-get fd name buf n) ((vector-ref nio-xattr 0) fd name buf n))
(define (nio-xattr-set fd name bv) ((vector-ref nio-xattr 1) fd name bv (bytevector-length bv)))
(define (nio-xattr-fail shown what err)
  (nio-fs-throw "java.nio.file.FileSystemException" shown #f
                (string-append what (if c-strerror (c-strerror err) (number->string err)))))
(define (nio-bv-prefix bv n)
  (let ((out (make-bytevector n))) (bytevector-copy! bv 0 out 0 n) out))

;; UnixUserDefinedFileAttributeView. A name is "user." + name, refused past the
;; platform's limit (XATTR_NAME_MAX 255 on Linux, XATTR_MAXNAMELEN 127 on macOS).
(define (nio-xattr-name shown name)
  (when (jolt-nil? name) (throw-jvm 'NullPointerException "'name' is null"))
  (let ((full (string-append "user." (npath-string-of name))))
    (when (> (bytevector-length (string->utf8 full)) (if (eq? (sa-os-family) 'macos) 127 255))
      (nio-fs-throw "java.nio.file.FileSystemException" shown #f (string-append "'" full "' is too big")))
    full))
;; the user.* names in a listxattr buffer, prefix dropped, in the kernel's order
(define (nio-xattr-user-names buf n)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((>= i n) (reverse acc))
          ((= 0 (bytevector-u8-ref buf i))
           (let ((s (utf8-bytes->string (let ((b (make-bytevector (- i start))))
                                    (bytevector-copy! buf start b 0 (- i start)) b))))
             (loop (+ i 1) (+ i 1)
                   (if (and (> (string-length s) 5) (string=? (substring s 0 5) "user."))
                       (cons (substring s 5 (string-length s)) acc)
                       acc))))
          (else (loop (+ i 1) start acc)))))
(define (nio-xattr-list fp shown follow?)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let loop ((size 1024))
        (let ((buf (make-bytevector size 0)))
          (let-values (((n err) ((vector-ref nio-xattr 2) fd buf size)))
            (cond ((>= n 0) (nio-xattr-user-names buf n))
                  ((and (= err nio-ERANGE) (< size 32768)) (loop (* size 2)))
                  (else (nio-xattr-fail shown "Unable to get list of extended attributes: " err)))))))))
(define (nio-xattr-size fp shown follow? name)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let-values (((n err) (nio-xattr-get fd (nio-xattr-name shown name) (make-bytevector 0) 0)))
        (if (>= n 0)
            n
            (nio-xattr-fail shown (string-append "Unable to get size of extended attribute '"
                                                 (npath-string-of name) "': ") err))))))
;; the value's bytes, at most REM of them; more is "Insufficient space in buffer"
(define (nio-xattr-read fp shown follow? name rem)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let ((buf (make-bytevector rem 0)))
        (let-values (((n err) (nio-xattr-get fd (nio-xattr-name shown name) buf rem)))
          (let ((err (cond ((< n 0) err) ((and (= rem 0) (> n 0)) nio-ERANGE) (else #f))))
            (when err
              (nio-fs-throw "java.nio.file.FileSystemException" shown #f
                            (string-append "Error reading extended attribute '" (npath-string-of name) "': "
                                           (if (= err nio-ERANGE)
                                               "Insufficient space in buffer"
                                               (if c-strerror (c-strerror err) (number->string err))))))
            (nio-bv-prefix buf n)))))))
(define (nio-xattr-write fp shown follow? name bv)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let-values (((r err) (nio-xattr-set fd (nio-xattr-name shown name) bv)))
        (unless (= r 0)
          (nio-xattr-fail shown (string-append "Error writing extended attribute '"
                                               (npath-string-of name) "': ") err))))))
(define (nio-xattr-delete fp shown follow? name)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let-values (((r err) ((vector-ref nio-xattr 3) fd (nio-xattr-name shown name))))
        (unless (= r 0)
          (nio-xattr-fail shown (string-append "Unable to delete extended attribute '"
                                               (npath-string-of name) "': ") err))))))

;; LinuxDosFileAttributeView: the DOS bits are Samba's user.DOSATTRIB, "0x"
;; and the bits in hex, NUL-terminated. No attribute is 0; one that does not
;; parse is the JDK's "Value of user.DOSATTRIB attribute is invalid".
(define nio-dos-xattr-name "user.DOSATTRIB")
(define (nio-dos-xattr-invalid shown)
  (throw-jvm 'IOException (string-append "Value of " nio-dos-xattr-name " attribute is invalid")))
(define (nio-hex-int s)
  (and (> (string-length s) 0)
       (for-all (lambda (c) (or (char<=? #\0 c #\9) (char<=? #\a (char-downcase c) #\f))) (string->list s))
       (let ((n (string->number s 16))) (and (<= n #x7FFFFFFF) n))))
(define (nio-linux-dos-bits fd shown)
  (let ((buf (make-bytevector 24 0)))
    (let-values (((n err) (nio-xattr-get fd nio-dos-xattr-name buf 24)))
      (cond ((> n 0)
             (let* ((len (if (= 0 (bytevector-u8-ref buf (- n 1))) (- n 1) n))
                    (s (utf8->string (nio-bv-prefix buf len))))
               (or (and (>= (string-length s) 3) (string=? (substring s 0 2) "0x")
                        (nio-hex-int (substring s 2 (string-length s))))
                   (nio-dos-xattr-invalid shown))))
            ((and (< n 0) (= err nio-ENOATTR)) 0)
            ((< n 0) (nio-errno-throw shown #f err))
            (else (nio-dos-xattr-invalid shown))))))
(define (nio-linux-dos-update! fp shown follow? flag on?)
  (nio-with-attr-fd fp shown follow?
    (lambda (fd)
      (let* ((old (nio-linux-dos-bits fd shown))
             (new (if on? (bitwise-ior old flag) (bitwise-and old (bitwise-not flag)))))
        (unless (= new old)
          (let ((v (string->utf8 (string-append "0x" (string-downcase (number->string new 16)) "\x0;"))))
            (let-values (((r err) (nio-xattr-set fd nio-dos-xattr-name v)))
              (unless (= r 0) (nio-errno-throw shown #f err)))))))))

;; ---- Windows: DOS attributes, alternate data streams, security descriptors ----
(define-win32-proc win32-set-file-attributes-w
  "kernel32.dll" "SetFileAttributesW" (void* unsigned-32) int)
(define-win32-proc win32-delete-file-w
  "kernel32.dll" "DeleteFileW" (void*) int)
(define-win32-proc win32-find-first-stream-w
  "kernel32.dll" "FindFirstStreamW" (void* int u8* unsigned-32) iptr)
(define-win32-proc win32-find-next-stream-w
  "kernel32.dll" "FindNextStreamW" (iptr u8*) int)
(define-win32-proc win32-local-free
  "kernel32.dll" "LocalFree" (void*) void*)
(define-win32-proc win32-get-file-security-w
  "advapi32.dll" "GetFileSecurityW" (void* unsigned-32 void* unsigned-32 u8*) int)
(define-win32-proc win32-set-file-security-w
  "advapi32.dll" "SetFileSecurityW" (void* unsigned-32 void*) int)
(define-win32-proc win32-get-sd-owner
  "advapi32.dll" "GetSecurityDescriptorOwner" (void* u8* u8*) int)
(define-win32-proc win32-get-sd-dacl
  "advapi32.dll" "GetSecurityDescriptorDacl" (void* u8* u8* u8*) int)
(define-win32-proc win32-lookup-account-sid-w
  "advapi32.dll" "LookupAccountSidW" (void* void* u8* u8* u8* u8* u8*) int)
(define-win32-proc win32-lookup-account-name-w
  "advapi32.dll" "LookupAccountNameW" (void* void* void* u8* void* u8* u8*) int)
(define-win32-proc win32-convert-sid-to-string-sid-w
  "advapi32.dll" "ConvertSidToStringSidW" (void* u8*) int)
(define-win32-proc win32-convert-string-sid-to-sid-w
  "advapi32.dll" "ConvertStringSidToSidW" (void* u8*) int)
(define-win32-proc win32-get-length-sid
  "advapi32.dll" "GetLengthSid" (void*) unsigned-32)
(define-win32-proc win32-initialize-acl
  "advapi32.dll" "InitializeAcl" (void* unsigned-32 unsigned-32) int)
(define-win32-proc win32-add-access-allowed-ace-ex
  "advapi32.dll" "AddAccessAllowedAceEx" (void* unsigned-32 unsigned-32 unsigned-32 void*) int)
(define-win32-proc win32-add-access-denied-ace-ex
  "advapi32.dll" "AddAccessDeniedAceEx" (void* unsigned-32 unsigned-32 unsigned-32 void*) int)
(define-win32-proc win32-initialize-sd
  "advapi32.dll" "InitializeSecurityDescriptor" (void* unsigned-32) int)
(define-win32-proc win32-set-sd-dacl
  "advapi32.dll" "SetSecurityDescriptorDacl" (void* int void* int) int)
(define-win32-proc win32-set-sd-owner
  "advapi32.dll" "SetSecurityDescriptorOwner" (void* void* int) int)
(define (win32-ok? r) (not (eqv? r 0)))
(define (win32-u32 bv) (bytevector-u32-ref bv 0 (endianness little)))
(define (win32-ptr bv) (bytevector-u64-ref bv 0 (endianness little)))

;; WindowsLinkSupport.getFinalPath: the target of a link when following, the
;; path itself otherwise. GetFileAttributes, SetFileAttributes and the security
;; calls never follow a reparse point on their own.
(define (win32-attr-path fp follow?)
  (let ((a (and follow? (win32-file-attributes fp))))
    (if (and a (not (= 0 (bitwise-and a win32-FILE-ATTRIBUTE-REPARSE-POINT))))
        (or (win32-final-path fp) fp)
        fp)))
;; GetFileAttributesW, or the error as the JDK raises it
(define (win32-dos-bits fp shown follow?)
  (let ((path (win32-attr-path fp follow?)) (get (win32-get-file-attributes-w)))
    (win32-with-path-wstr path
      (lambda (w)
        (let-values (((a err) (fc-win32-call (lambda (a) (not (= a win32-INVALID-FILE-ATTRIBUTES)))
                                             (lambda () (get w)))))
          (if (= a win32-INVALID-FILE-ATTRIBUTES) (fc-win32-throw shown err) a))))))
;; WindowsFileAttributeViews.Dos.updateAttributes
(define (win32-dos-update! fp shown follow? flag on?)
  (let* ((path (win32-attr-path fp follow?))
         (old (win32-dos-bits path shown #f))
         (new (if on? (bitwise-ior old flag) (bitwise-and old (bitwise-not flag)))))
    (unless (= new old)
      (let ((set (win32-set-file-attributes-w)))
        (win32-with-path-wstr path
          (lambda (w)
            (let-values (((r err) (fc-win32-call win32-ok? (lambda () (set w new)))))
              (unless (win32-ok? r) (fc-win32-throw shown err)))))))))

;; WindowsUserDefinedFileAttributeView: attribute NAME of a file is its stream
;; "file:NAME". A failure on the stream names "file:NAME" in the exception.
(define win32-FILE-SHARE-READ-WRITE-DELETE 7)
(define win32-CREATE-ALWAYS 2)
(define win32-ERROR-HANDLE-EOF 38)
(define (win32-ads-join s name)
  (when (jolt-nil? name) (throw-jvm 'NullPointerException "'name' is null"))
  (string-append s ":" (npath-string-of name)))
(define (win32-open-handle path access disposition flags shown)
  (let ((create (win32-create-file-w)))
    (win32-with-path-wstr path
      (lambda (w)
        (let-values (((h err) (fc-win32-call (lambda (h) (not (= h win32-INVALID-HANDLE-VALUE)))
                                             (lambda () (create w access win32-FILE-SHARE-READ-WRITE-DELETE 0
                                                                disposition flags 0)))))
          (if (= h win32-INVALID-HANDLE-VALUE) (fc-win32-throw shown err) h))))))
(define (win32-with-handle h proc)
  (dynamic-wind jolt-finally-in (lambda () (proc h)) (lambda () ((win32-close-handle) h))))
(define (win32-stream-flags follow?)
  (if follow? win32-FILE-ATTRIBUTE-NORMAL (bitwise-ior win32-FILE-ATTRIBUTE-NORMAL win32-FILE-FLAG-OPEN-REPARSE-POINT)))
(define (win32-handle-size h shown)
  (let ((b (make-bytevector 8 0)))
    (let-values (((r err) (fc-win32-call win32-ok? (lambda () ((win32-get-file-size-ex) h b)))))
      (unless (win32-ok? r) (fc-win32-throw shown err))
      (bytevector-u64-ref b 0 (endianness little)))))
(define (win32-ads-size fp shown follow? name)
  (let ((s (win32-ads-join shown name)))
    (win32-with-handle (win32-open-handle (win32-ads-join fp name) win32-GENERIC-READ win32-OPEN-EXISTING
                                          (win32-stream-flags follow?) s)
      (lambda (h)
        (let ((n (win32-handle-size h s)))
          (when (> n #x7FFFFFFF) (throw-jvm 'ArithmeticException "Stream too large"))
          n)))))
;; the stream's bytes, refused as "Stream too large" when they are more than REM
(define (win32-ads-read fp shown follow? name rem)
  (let ((s (win32-ads-join shown name)))
    (win32-with-handle (win32-open-handle (win32-ads-join fp name) win32-GENERIC-READ win32-OPEN-EXISTING
                                          (win32-stream-flags follow?) s)
      (lambda (h)
        (let ((n (win32-handle-size h s)))
          (when (> n rem) (throw-jvm 'IOException "Stream too large"))
          (let ((buf (make-bytevector n 0)) (got (make-bytevector 4 0)) (rd (win32-read-file)))
            (let loop ((off 0))
              (if (>= off n)
                  buf
                  (let* ((chunk (make-bytevector (- n off) 0))
                         (r (rd h chunk (- n off) got #f))
                         (k (win32-u32 got)))
                    (if (or (not (win32-ok? r)) (= k 0))
                        (nio-bv-prefix buf off)
                        (begin (bytevector-copy! chunk 0 buf off k) (loop (+ off k)))))))))))))
;; Created or replaced with the file held open first, so a missing file is
;; NoSuchFileException rather than an unnamed stream made for it.
(define (win32-ads-write fp shown follow? name bv)
  (let ((s (win32-ads-join shown name)))
    (win32-with-handle (win32-open-handle fp win32-GENERIC-READ win32-OPEN-EXISTING
                                          (win32-attr-open-flags follow?) shown)
      (lambda (_)
        (win32-with-handle (win32-open-handle (win32-ads-join fp name) win32-GENERIC-WRITE win32-CREATE-ALWAYS
                                              (win32-stream-flags follow?) s)
          (lambda (h)
            (let ((n (bytevector-length bv)) (put (win32-write-file)) (did (make-bytevector 4 0)))
              (let loop ((off 0))
                (when (< off n)
                  (let* ((chunk (let ((c (make-bytevector (- n off)))) (bytevector-copy! bv off c 0 (- n off)) c))
                         (r (put h chunk (- n off) did #f)))
                    (unless (win32-ok? r) (throw-jvm 'IOException (win32-error-message ((win32-get-last-error)))))
                    (loop (+ off (win32-u32 did)))))))))))))
(define (win32-ads-delete fp shown name)
  (let ((del (win32-delete-file-w)) (s (win32-ads-join shown name)))
    (win32-with-path-wstr (win32-ads-join fp name)
      (lambda (w)
        (let-values (((r err) (fc-win32-call win32-ok? (lambda () (del w)))))
          (unless (win32-ok? r) (fc-win32-throw s err)))))))
;; FindFirstStreamW / FindNextStreamW: ":NAME:$DATA" per stream; the file's own
;; data, "::$DATA", is not an attribute. WIN32_FIND_STREAM_DATA is the size (8
;; bytes) and then the name, MAX_PATH + 36 UTF-16 units.
(define (win32-ads-list fp shown)
  (let ((first (win32-find-first-stream-w)) (next (win32-find-next-stream-w))
        (data (make-bytevector 600 0)))
    (define (stream-name)
      (let loop ((i 0))
        (if (or (>= (+ 8 (* 2 i)) 600) (= 0 (bytevector-u16-ref data (+ 8 (* 2 i)) (endianness little))))
            (utf16->string (let ((b (make-bytevector (* 2 i)))) (bytevector-copy! data 8 b 0 (* 2 i)) b)
                           (endianness little))
            (loop (+ i 1)))))
    (define (segment s)                ; ":NAME:$DATA" -> NAME
      (let ((parts (let loop ((cs (string->list s)) (cur '()) (acc '()))
                     (cond ((null? cs) (reverse (cons (list->string (reverse cur)) acc)))
                           ((char=? (car cs) #\:) (loop (cdr cs) '() (cons (list->string (reverse cur)) acc)))
                           (else (loop (cdr cs) (cons (car cs) cur) acc))))))
        (if (> (length parts) 1) (cadr parts) "")))
    ;; fc-win32-call inside the wide copy's extent, so that nothing (freeing the
    ;; copies) runs between FindFirstStreamW and the GetLastError that reads it
    (let-values (((h err) (win32-with-path-wstr fp
                            (lambda (w)
                              (fc-win32-call (lambda (h) (not (= h win32-INVALID-HANDLE-VALUE)))
                                             (lambda () (first w 0 data 0)))))))
      (cond
        ((not (= h win32-INVALID-HANDLE-VALUE))
         (win32-with-handle* h (win32-find-close)
           (lambda ()
             (let loop ((acc (let ((n (stream-name))) (if (string=? n "::$DATA") '() (list (segment n))))))
               (if (win32-ok? (next h data))
                   (loop (cons (segment (stream-name)) acc))
                   (reverse acc))))))
        ((= err win32-ERROR-HANDLE-EOF) '())
        (else (fc-win32-throw shown err))))))
(define (win32-with-handle* h close proc)
  (dynamic-wind jolt-finally-in proc (lambda () (close h))))

;; ---- Windows principals and ACLs (WindowsUserPrincipals, WindowsSecurityDescriptor)
;; A principal is #(sid-string sid-type account-name): the account is
;; "DOMAIN\NAME" as LookupAccountSidW answers it, or the SID string when it
;; names no account. A group, well-known group or alias is a GroupPrincipal.
;; Equal and hashed by SID; toString is "NAME (Type)", getName the name.
(define win32-SidTypeUnknown 8)
(define (win32-make-principal sid-str use name)
  (make-jhost (if (memv use '(2 4 5)) "win-group-principal" "win-user-principal") (vector sid-str use name)))
(define-jhost-tag-pred (win32-principal? t) (or (string=? t "win-user-principal") (string=? t "win-group-principal")))
(define (win32-principal-sid p) (vector-ref (jhost-state p) 0))
(define (win32-principal-name p) (vector-ref (jhost-state p) 2))
(define (win32-principal-string p)
  (string-append (win32-principal-name p) " ("
                 (case (vector-ref (jhost-state p) 1)
                   ((1) "User") ((2) "Group") ((3) "Domain") ((4) "Alias") ((5) "Well-known group")
                   ((6) "Deleted") ((7) "Invalid") ((9) "Computer") (else "Unknown"))
                 ")"))
(let ((methods (list (cons "getName" win32-principal-name) (cons "toString" win32-principal-string))))
  (register-host-methods! "win-user-principal" methods)
  (register-host-methods! "win-group-principal" methods))
(hashtable-set! jhost-tag->fqn "win-user-principal" "sun.nio.fs.WindowsUserPrincipals$User")
(hashtable-set! jhost-tag->fqn "win-group-principal" "sun.nio.fs.WindowsUserPrincipals$Group")
(register-str-render! win32-principal? win32-principal-string)
(register-eq-arm! (lambda (a b) (and (win32-principal? a) (win32-principal? b)))
                  (lambda (a b) (string=? (win32-principal-sid a) (win32-principal-sid b))))
(register-hash-arm! win32-principal? (lambda (x) (string-hash (win32-principal-sid x))))

(define (win32-wide-bv->string bv units)
  (let loop ((i 0))
    (if (or (>= i units) (= 0 (bytevector-u16-ref bv (* 2 i) (endianness little))))
        (utf16->string (let ((b (make-bytevector (* 2 i)))) (bytevector-copy! bv 0 b 0 (* 2 i)) b)
                       (endianness little))
        (loop (+ i 1)))))
;; WindowsUserPrincipals.fromSid, SID a foreign address
(define (win32-sid->principal sid)
  (let* ((out (make-bytevector 8 0))
         (sid-str (if (win32-ok? ((win32-convert-sid-to-string-sid-w) sid out))
                      (let* ((p (win32-ptr out)) (s (win32-wstr-at p 0 256)))
                        ((win32-local-free) p)
                        s)
                      (throw-jvm 'IOException "Unable to convert SID to String")))
         (name (make-bytevector 1024 0)) (nlen (make-bytevector 4 0))
         (dom (make-bytevector 1024 0)) (dlen (make-bytevector 4 0))
         (use (make-bytevector 4 0)))
    (bytevector-u32-set! nlen 0 512 (endianness little))
    (bytevector-u32-set! dlen 0 512 (endianness little))
    (if (win32-ok? ((win32-lookup-account-sid-w) 0 sid name nlen dom dlen use))
        (win32-make-principal sid-str (win32-u32 use)
                              (string-append (win32-wide-bv->string dom 512) "\\" (win32-wide-bv->string name 512)))
        (win32-make-principal sid-str win32-SidTypeUnknown sid-str))))
;; WindowsUserPrincipals.lookup: LookupAccountNameW, ERROR_NONE_MAPPED being
;; UserPrincipalNotFoundException
(define (win32-lookup-principal name)
  (let ((look (win32-lookup-account-name-w)) (n (npath-string-of name))
        (cb (make-bytevector 4 0)) (cch (make-bytevector 4 0)) (use (make-bytevector 4 0)))
    (win32-with-wstr n
      (lambda (w)
        (let-values (((r err) (fc-win32-call win32-ok? (lambda () (look 0 w 0 cb 0 cch use)))))
          (cond ((= err 1332) (nio-principal-not-found))
                ((and (not (win32-ok? r)) (not (= err 122)))
                 (throw-jvm 'IOException (string-append n ": " (win32-error-message err)))))
          (let ((sid (sa-foreign-alloc (max 1 (win32-u32 cb))))
                (dom (sa-foreign-alloc (* 2 (max 1 (win32-u32 cch))))))
            (dynamic-wind
              jolt-finally-in
              (lambda ()
                (let-values (((r err) (fc-win32-call win32-ok? (lambda () (look 0 w sid cb dom cch use)))))
                  (unless (win32-ok? r)
                    (if (= err 1332)
                        (nio-principal-not-found)
                        (throw-jvm 'IOException (string-append n ": " (win32-error-message err)))))
                  (win32-sid->principal sid)))
              (lambda () (sa-foreign-free sid) (sa-foreign-free dom)))))))))
;; ConvertStringSidToSidW for a principal; the caller LocalFrees the SID
(define (win32-principal-sid-ptr p)
  (unless (win32-principal? p) (throw-jvm 'java.nio.file.ProviderMismatchException jolt-nil))
  (let ((out (make-bytevector 8 0)))
    (unless (win32-with-wstr (win32-principal-sid p)
              (lambda (w) (win32-ok? ((win32-convert-string-sid-to-sid-w) w out))))
      (throw-jvm 'IOException (string-append "Failed to get SID for " (win32-principal-name p) ": "
                                             (win32-error-message ((win32-get-last-error))))))
    (win32-ptr out)))

(define win32-OWNER-SECURITY-INFORMATION 1)
(define win32-DACL-SECURITY-INFORMATION 4)
;; the file's self-relative security descriptor in foreign memory, for INFO;
;; PROC runs on its address and it is freed after
(define (win32-with-file-security path shown info proc)
  (let ((get (win32-get-file-security-w)) (needed (make-bytevector 4 0)))
    (win32-with-path-wstr path
      (lambda (w)
        (let-values (((r err) (fc-win32-call win32-ok? (lambda () (get w info 0 0 needed)))))
          (when (and (not (win32-ok? r)) (not (= err 122))) (fc-win32-throw shown err))
          (let* ((n (max 1 (win32-u32 needed))) (sd (sa-foreign-alloc n)))
            (dynamic-wind
              jolt-finally-in
              (lambda ()
                (let-values (((r err) (fc-win32-call win32-ok? (lambda () (get w info sd n needed)))))
                  (unless (win32-ok? r) (fc-win32-throw shown err))
                  (proc sd)))
              (lambda () (sa-foreign-free sd)))))))))
(define (win32-get-owner fp shown follow?)
  (win32-with-file-security (win32-attr-path fp follow?) shown win32-OWNER-SECURITY-INFORMATION
    (lambda (sd)
      (let ((owner (make-bytevector 8 0)) (dflt (make-bytevector 4 0)))
        ((win32-get-sd-owner) sd owner dflt)
        (when (= 0 (win32-ptr owner)) (throw-jvm 'IOException "no owner"))
        (win32-sid->principal (win32-ptr owner))))))
;; AclEntryPermission <-> the access mask bits, in the enum's order
(define win32-acl-perm-bits
  '(("READ_DATA" . #x1) ("WRITE_DATA" . #x2) ("APPEND_DATA" . #x4) ("READ_NAMED_ATTRS" . #x8)
    ("WRITE_NAMED_ATTRS" . #x10) ("EXECUTE" . #x20) ("DELETE_CHILD" . #x40)
    ("READ_ATTRIBUTES" . #x80) ("WRITE_ATTRIBUTES" . #x100) ("DELETE" . #x10000)
    ("READ_ACL" . #x20000) ("WRITE_ACL" . #x40000) ("WRITE_OWNER" . #x80000) ("SYNCHRONIZE" . #x100000)))
(define win32-acl-flag-bits
  '(("FILE_INHERIT" . #x1) ("DIRECTORY_INHERIT" . #x2) ("NO_PROPAGATE_INHERIT" . #x4) ("INHERIT_ONLY" . #x8)))
(define (win32-bits->names table bits)
  (filter (lambda (nm) nm)
          (map (lambda (e) (and (not (= 0 (bitwise-and bits (cdr e)))) (car e))) table)))
(define (win32-names->bits table names)
  (fold-left (lambda (acc nm) (bitwise-ior acc (cdr (assoc nm table)))) 0 names))
;; WindowsSecurityDescriptor.getAcl: the DACL's ALLOW and DENY entries, in
;; order; an absent DACL is none
(define (win32-get-acl fp shown follow?)
  (win32-with-file-security (win32-attr-path fp follow?) shown win32-DACL-SECURITY-INFORMATION
    (lambda (sd)
      (let ((present (make-bytevector 4 0)) (dacl (make-bytevector 8 0)) (dflt (make-bytevector 4 0)))
        ((win32-get-sd-dacl) sd present dacl dflt)
        (let ((acl (win32-ptr dacl)))
          (if (or (= 0 (win32-u32 present)) (= 0 acl))
              '()
              (let loop ((i 0) (ace (+ acl 8)) (acc '()) (count (sa-foreign-ref 'unsigned-16 acl 4)))
                (if (>= i count)
                    (reverse acc)
                    (let ((type (sa-foreign-ref 'unsigned-8 ace 0))
                          (flags (sa-foreign-ref 'unsigned-8 ace 1))
                          (size (sa-foreign-ref 'unsigned-16 ace 2))
                          (mask (sa-foreign-ref 'unsigned-32 ace 4)))
                      (loop (+ i 1) (+ ace size)
                            (if (memv type '(0 1))
                                (cons (make-acl-entry (acl-entry-type-named (if (= type 0) "ALLOW" "DENY"))
                                                      (win32-sid->principal (+ ace 8))
                                                      (map acl-entry-perm-named (win32-bits->names win32-acl-perm-bits mask))
                                                      (map acl-entry-flag-named (win32-bits->names win32-acl-flag-bits flags)))
                                      acc)
                                acc)
                            count))))))))))
(define (win32-set-security! fp shown follow? info fill!)
  (let ((sd (sa-foreign-alloc 64)))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        ((win32-initialize-sd) sd 1)
        (fill! sd)
        (win32-with-path-wstr (win32-attr-path fp follow?)
          (lambda (w)
            (let-values (((r err) (fc-win32-call win32-ok? (lambda () ((win32-set-file-security-w) w info sd)))))
              (unless (win32-ok? r) (fc-win32-throw shown err))))))
      (lambda () (sa-foreign-free sd)))))
;; WindowsSecurityDescriptor.create + SetFileSecurityW(DACL): AUDIT and ALARM
;; entries are skipped, as the JDK skips them
(define (win32-set-acl! fp shown follow? entries)
  (let* ((entries (map (lambda (e) (unless (acl-entry? e)
                                     (jolt-checkcast-fail e "java.nio.file.attribute.AclEntry"))
                         e)
                       (seq->list (jolt-seq entries))))
         (sids (map (lambda (e) (win32-principal-sid-ptr (acl-entry-who e))) entries)))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        (let* ((size (fold-left (lambda (n sid) (+ n 12 ((win32-get-length-sid) sid))) 8 sids))
               (acl (sa-foreign-alloc size)))
          (dynamic-wind
            jolt-finally-in
            (lambda ()
              ((win32-initialize-acl) acl size 2)
              (for-each
                (lambda (e sid)
                  (let ((type (acl-entry-type-name e))
                        (mask (win32-names->bits win32-acl-perm-bits (map enum-name (acl-entry-perms e))))
                        (flags (win32-names->bits win32-acl-flag-bits (map enum-name (acl-entry-flags e)))))
                    (when (member type '("ALLOW" "DENY"))
                      (unless (win32-ok? ((if (string=? type "ALLOW")
                                              (win32-add-access-allowed-ace-ex)
                                              (win32-add-access-denied-ace-ex))
                                          acl 2 flags mask sid))
                        (throw-jvm 'IOException (string-append "Failed to encode ACE: "
                                                               (win32-error-message ((win32-get-last-error)))))))))
                entries sids)
              (win32-set-security! fp shown follow? win32-DACL-SECURITY-INFORMATION
                                   (lambda (sd) ((win32-set-sd-dacl) sd 1 acl 0))))
            (lambda () (sa-foreign-free acl)))))
      (lambda () (for-each (lambda (sid) ((win32-local-free) sid)) sids)))))
;; WindowsSecurity.enablePrivilege: the privilege enabled on an impersonation
;; token of this thread while THUNK runs, and the thread back to the process's
;; token after. Without the privilege the call goes ahead anyway, as the JDK's
;; does; setting an owner other than oneself then fails as Windows decides.
(define-win32-proc win32-impersonate-self "advapi32.dll" "ImpersonateSelf" (int) int)
(define-win32-proc win32-revert-to-self "advapi32.dll" "RevertToSelf" () int)
(define-win32-proc win32-get-current-thread "kernel32.dll" "GetCurrentThread" () iptr)
(define-win32-proc win32-open-thread-token "advapi32.dll" "OpenThreadToken" (iptr unsigned-32 int u8*) int)
(define-win32-proc win32-lookup-privilege-value-w "advapi32.dll" "LookupPrivilegeValueW" (void* void* u8*) int)
(define-win32-proc win32-adjust-token-privileges
  "advapi32.dll" "AdjustTokenPrivileges" (iptr int u8* unsigned-32 void* void*) int)
(define win32-TOKEN-ADJUST-PRIVILEGES #x20)
(define win32-SE-PRIVILEGE-ENABLED 2)
(define (win32-enable-thread-privilege! name)
  (let ((open (win32-open-thread-token))
        (get-current (win32-get-current-thread))
        (close (win32-close-handle))
        (lookup (win32-lookup-privilege-value-w))
        (adjust (win32-adjust-token-privileges)))
    (and open get-current close lookup adjust
         (let ((tok (make-bytevector 8 0)))
           (and (win32-ok? (open (get-current) win32-TOKEN-ADJUST-PRIVILEGES 0 tok))
                (let ((h (bytevector-s64-ref tok 0 (endianness little)))
                      (tp (make-bytevector 16 0))
                      (luid (make-bytevector 8 0)))
                  (dynamic-wind
                    jolt-finally-in
                    (lambda ()
                      (and (win32-with-wstr name
                             (lambda (w) (win32-ok? (lookup 0 w luid))))
                           (begin
                             ;; TOKEN_PRIVILEGES: one LUID_AND_ATTRIBUTES, enabled
                             (bytevector-u32-set! tp 0 1 (endianness little))
                             (bytevector-copy! luid 0 tp 4 8)
                             (bytevector-u32-set! tp 12 win32-SE-PRIVILEGE-ENABLED (endianness little))
                             (adjust h 0 tp 16 0 0)
                             #t)))
                    (lambda () (close h)))))))))
(define (win32-with-privilege name thunk)
  ;; the OS thread's state, not the fiber's: a counted lock keeps the fiber on its
  ;; carrier, so nothing else there runs with the privilege. Setup runs inside
  ;; the body thunk, so a failure after the lock/impersonation still reaches the
  ;; after-thunk (a raise in before-thunk would skip it and leak both).
  (let ((impersonating? #f)
        (impersonate (win32-impersonate-self))
        (revert (win32-revert-to-self)))
    (dynamic-wind
      (lambda () (jolt-locks-enter!))
      (lambda ()
        (set! impersonating? (and impersonate (win32-ok? (impersonate 2))))
        (when impersonating? (win32-enable-thread-privilege! name))
        (thunk))
      (lambda ()
        (when (and impersonating? revert) (revert))
        (jolt-locks-exit!)))))
(define (win32-set-owner! fp shown follow? owner)
  (when (jolt-nil? owner) (throw-jvm 'NullPointerException "'owner' is null"))
  (let ((sid (win32-principal-sid-ptr owner)))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        ;; may need SeRestorePrivilege to set the owner
        (win32-with-privilege "SeRestorePrivilege"
          (lambda ()
            (win32-set-security! fp shown follow? win32-OWNER-SECURITY-INFORMATION
                                 (lambda (sd) ((win32-set-sd-owner) sd sid 0))))))
      (lambda () ((win32-local-free) sid)))))

;; ---- AclEntry and its enums -----------------------------------------------------
(define (acl-enum-constants tag names) (map (lambda (nm) (cons nm (make-jhost tag nm))) names))
(define acl-entry-type-constants (acl-enum-constants "acl-entry-type" '("ALLOW" "DENY" "AUDIT" "ALARM")))
(define acl-entry-perm-constants (acl-enum-constants "acl-entry-perm" (map car win32-acl-perm-bits)))
(define acl-entry-flag-constants (acl-enum-constants "acl-entry-flag" (map car win32-acl-flag-bits)))
(define (acl-entry-type-named nm) (cdr (assoc nm acl-entry-type-constants)))
(define (acl-entry-perm-named nm) (cdr (assoc nm acl-entry-perm-constants)))
(define (acl-entry-flag-named nm) (cdr (assoc nm acl-entry-flag-constants)))
(register-enum-class! "java.nio.file.attribute.AclEntryType" acl-entry-type-constants)
(register-enum-class! "java.nio.file.attribute.AclEntryPermission" acl-entry-perm-constants)
(register-enum-class! "java.nio.file.attribute.AclEntryFlag" acl-entry-flag-constants)
;; the directory spellings of three permissions are the same constants
(let ((aliases (list (cons "LIST_DIRECTORY" (acl-entry-perm-named "READ_DATA"))
                     (cons "ADD_FILE" (acl-entry-perm-named "WRITE_DATA"))
                     (cons "ADD_SUBDIRECTORY" (acl-entry-perm-named "APPEND_DATA")))))
  (register-class-statics! "AclEntryPermission" aliases)
  (register-class-statics! "java.nio.file.attribute.AclEntryPermission" aliases))

;; An AclEntry is #(type who perms flags), PERMS and FLAGS lists in ordinal
;; order (the builder keeps EnumSets). permissions() and flags() answer fresh
;; HashSets, as the JDK copies them.
(define (make-acl-entry type who perms flags) (make-jhost "acl-entry" (vector type who perms flags)))
(define-jhost-tag-pred (acl-entry? t) (string=? t "acl-entry"))
(define (acl-entry-type e) (vector-ref (jhost-state e) 0))
(define (acl-entry-type-name e) (enum-name (acl-entry-type e)))
(define (acl-entry-who e) (vector-ref (jhost-state e) 1))
(define (acl-entry-perms e) (vector-ref (jhost-state e) 2))
(define (acl-entry-flags e) (vector-ref (jhost-state e) 3))
(define (acl-ordinal-sort xs) (list-sort (lambda (a b) (< (cdr (enum-of a)) (cdr (enum-of b)))) xs))
(define (acl-hash-set xs) (make-hs "hashset" xs))
;; AclEntry.toString: "who:PERM/PERM:FLAG/FLAG:TYPE", the flags part only when
;; there are some. With no permissions the JDK's dropped slash takes the colon.
(define (acl-entry-string e)
  (define (joined xs) (let loop ((xs xs) (acc ""))
                        (if (null? xs) acc
                            (loop (cdr xs) (string-append acc (enum-name (car xs)) "/")))))
  (let* ((s (string-append (jolt-str-piece (record-method-dispatch (acl-entry-who e) "getName" (jolt-vector)))
                           ":" (joined (acl-entry-perms e))))
         (s (string-append (substring s 0 (- (string-length s) 1)) ":"))
         (s (if (null? (acl-entry-flags e))
                s
                (let ((f (joined (acl-entry-flags e))))
                  (string-append s (substring f 0 (- (string-length f) 1)) ":")))))
    (string-append s (acl-entry-type-name e))))
(define (acl-entry=? a b)
  (and (eq? (acl-entry-type a) (acl-entry-type b))
       (jolt=2 (acl-entry-who a) (acl-entry-who b))
       (equal? (map enum-name (acl-entry-perms a)) (map enum-name (acl-entry-perms b)))
       (equal? (map enum-name (acl-entry-flags a)) (map enum-name (acl-entry-flags b)))))
(define (acl-entry-hash e)
  (bitwise-and (+ (* 31 (string-hash (acl-entry-type-name e)))
                  (jolt-hash (acl-entry-who e))
                  (string-hash (apply string-append (map enum-name (acl-entry-perms e))))
                  (string-hash (apply string-append (map enum-name (acl-entry-flags e)))))
               #x7FFFFFFF))
(register-host-methods! "acl-entry"
  (list (cons "type" acl-entry-type)
        (cons "principal" acl-entry-who)
        (cons "permissions" (lambda (self) (acl-hash-set (acl-entry-perms self))))
        (cons "flags" (lambda (self) (acl-hash-set (acl-entry-flags self))))
        (cons "toString" acl-entry-string)
        (cons "equals" (lambda (self o) (and (acl-entry? o) (acl-entry=? self o))))
        (cons "hashCode" acl-entry-hash)))
(hashtable-set! jhost-tag->fqn "acl-entry" "java.nio.file.attribute.AclEntry")
(register-str-render! acl-entry? acl-entry-string)
(register-eq-arm! (lambda (a b) (and (acl-entry? a) (acl-entry? b))) acl-entry=?)
(register-hash-arm! acl-entry? acl-entry-hash)

;; AclEntry.Builder, state #(type who perms flags)
(define (acl-builder type who perms flags) (make-jhost "acl-entry-builder" (vector type who perms flags)))
(define (acl-builder-set! b i v) (vector-set! (jhost-state b) i v) b)
;; setPermissions/setFlags take a Set or the constants loose (or as an array);
;; every element must be a constant of the enum, nil being NullPointerException
(define (acl-enum-elems args tag what)
  (let ((xs (if (and (= (length args) 1) (not (jhost? (car args))))
                (seq->list (jolt-seq (car args)))
                (if (and (= (length args) 1) (jhost? (car args)) (not (string=? (jhost-tag (car args)) tag)))
                    (seq->list (jolt-seq (car args)))
                    args))))
    (for-each (lambda (x)
                (cond ((jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil))
                      ((not (and (jhost? x) (string=? (jhost-tag x) tag)))
                       (jolt-checkcast-fail x what))))
              xs)
    (acl-ordinal-sort (fold-left (lambda (acc x) (if (memq x acc) acc (cons x acc))) '() xs))))
(register-host-methods! "acl-entry-builder"
  (list (cons "setType" (lambda (self t)
                          (when (jolt-nil? t) (throw-jvm 'NullPointerException jolt-nil))
                          (acl-builder-set! self 0 t)))
        (cons "setPrincipal" (lambda (self who)
                               (when (jolt-nil? who) (throw-jvm 'NullPointerException jolt-nil))
                               (acl-builder-set! self 1 who)))
        (cons "setPermissions" (lambda (self . ps)
                                 (acl-builder-set! self 2 (acl-enum-elems ps "acl-entry-perm"
                                                                          "java.nio.file.attribute.AclEntryPermission"))))
        (cons "setFlags" (lambda (self . fs)
                           (acl-builder-set! self 3 (acl-enum-elems fs "acl-entry-flag"
                                                                    "java.nio.file.attribute.AclEntryFlag"))))
        (cons "build" (lambda (self)
                        (let ((st (jhost-state self)))
                          (unless (vector-ref st 0) (throw-jvm 'IllegalStateException "Missing type component"))
                          (unless (vector-ref st 1) (throw-jvm 'IllegalStateException "Missing who component"))
                          (make-acl-entry (vector-ref st 0) (vector-ref st 1) (vector-ref st 2) (vector-ref st 3)))))))
(hashtable-set! jhost-tag->fqn "acl-entry-builder" "java.nio.file.attribute.AclEntry$Builder")
(let ((statics
  (list (cons "newBuilder" (lambda e
                             (if (null? e)
                                 (acl-builder #f #f '() '())
                                 (let ((x (car e)))
                                   (acl-builder (acl-entry-type x) (acl-entry-who x)
                                                (acl-entry-perms x) (acl-entry-flags x)))))))))
  (register-class-statics! "AclEntry" statics)
  (register-class-statics! "java.nio.file.attribute.AclEntry" statics))

;; ---- the views as values ----------------------------------------------------------
;; A view is #(path opts follow?): what it reads and writes is decided at each
;; call, as the JDK's views open the file per call.
(define (nio-xview tag p opts)
  (make-jhost tag (vector p opts (not (nio-opts-nofollow? opts)))))
(define (nio-xview-path self) (vector-ref (jhost-state self) 0))
(define (nio-xview-fp self) (nfp (nio-xview-path self)))
(define (nio-xview-shown self) (nio-shown (nio-xview-path self)))
(define (nio-xview-follow? self) (vector-ref (jhost-state self) 2))

;; the user view's operations for this platform, path-level
(define (nio-user-list p follow?)
  (if (nio-windows?) (win32-ads-list (nfp p) (nio-shown p)) (nio-xattr-list (nfp p) (nio-shown p) follow?)))
(define (nio-user-size p follow? name)
  (if (nio-windows?) (win32-ads-size (nfp p) (nio-shown p) follow? name) (nio-xattr-size (nfp p) (nio-shown p) follow? name)))
(define (nio-user-bytes p follow? name rem)          ; at most REM bytes
  (if (nio-windows?) (win32-ads-read (nfp p) (nio-shown p) follow? name rem) (nio-xattr-read (nfp p) (nio-shown p) follow? name rem)))
(define (nio-user-write-bytes p follow? name bv)
  (if (nio-windows?) (win32-ads-write (nfp p) (nio-shown p) follow? name bv) (nio-xattr-write (nfp p) (nio-shown p) follow? name bv)))
(define (nio-user-delete p follow? name)
  (if (nio-windows?) (win32-ads-delete (nfp p) (nio-shown p) name) (nio-xattr-delete (nfp p) (nio-shown p) follow? name)))
;; read(name, ByteBuffer): into the buffer from its position, answering the count
(define (nio-user-read-into p follow? name dst)
  (unless (bb? dst) (jolt-checkcast-fail dst "java.nio.ByteBuffer"))
  (when (nb-ro? dst) (throw-jvm 'IllegalArgumentException "Read-only buffer"))
  (let* ((bv (nio-user-bytes p follow? name (max 0 (nb-remaining dst)))) (n (bytevector-length bv)))
    (nb-put dst (na-byte-array bv) 0 n)
    n))
;; write(name, ByteBuffer): the remaining bytes, the position moved past them
;; once written
(define (nio-user-write-from p follow? name src)
  (unless (bb? src) (jolt-checkcast-fail src "java.nio.ByteBuffer"))
  (let* ((pos (bb-pos src)) (rem (max 0 (nb-remaining src))) (arr (na-byte-array (make-bytevector rem 0))))
    (nb-get src arr 0 rem)
    (bb-pos! src pos)
    (nio-user-write-bytes p follow? name (na-bytearray->bv arr))
    (bb-pos! src (+ pos rem))
    rem))
;; AbstractUserDefinedFileAttributeView.setAttribute: a byte[] or a ByteBuffer
(define (nio-user-set! p follow? name value)
  (nio-user-write-from p follow? name (if (jolt-array? value) (nb-wrap-bytes value 0 (ja-len value)) value)))
;; readAttributes("user:NAMES"): "*" is every name, an empty name
;; IllegalArgumentException; each value a byte[]
(define (nio-user-read-alist p names-part follow?)
  (let ((names (let loop ((ns (nio-java-split-commas names-part)) (acc '()))
                 (cond ((null? ns) (reverse acc))
                       ((string=? (car ns) "*") (nio-user-list p follow?))
                       ((string=? (car ns) "") (throw-jvm 'IllegalArgumentException jolt-nil))
                       (else (loop (cdr ns) (cons (car ns) acc)))))))
    (map (lambda (nm)
           (let ((size (nio-user-size p follow? nm)))
             (cons nm (na-byte-array (nio-user-bytes p follow? nm size)))))
         names)))
(register-host-methods! "user-attr-view"
  (list (cons "name" (lambda (self) "user"))
        (cons "list" (lambda (self) (apply jolt-vector (nio-user-list (nio-xview-path self) (nio-xview-follow? self)))))
        (cons "size" (lambda (self name) (nio-user-size (nio-xview-path self) (nio-xview-follow? self) name)))
        (cons "read" (lambda (self name dst) (nio-user-read-into (nio-xview-path self) (nio-xview-follow? self) name dst)))
        (cons "write" (lambda (self name src) (nio-user-write-from (nio-xview-path self) (nio-xview-follow? self) name src)))
        (cons "delete" (lambda (self name) (nio-user-delete (nio-xview-path self) (nio-xview-follow? self) name) jolt-nil))))
(hashtable-set! jhost-tag->fqn "user-attr-view"
                (case (sa-os-family)
                  ((windows) "sun.nio.fs.WindowsUserDefinedFileAttributeView")
                  ((macos) "sun.nio.fs.BsdUserDefinedFileAttributeView")
                  (else "sun.nio.fs.LinuxUserDefinedFileAttributeView")))

;; dos: the basic attributes plus readonly, hidden, system and archive (and on
;; Windows the attribute word, "attributes"), from one snapshot and the DOS bits
(define nio-dos-attr-names
  (append nio-basic-attr-names '("readonly" "hidden" "system" "archive")
          (if (nio-windows?) '("attributes") '())))
(define nio-dos-READONLY 1)
(define nio-dos-HIDDEN 2)
(define nio-dos-SYSTEM 4)
(define nio-dos-ARCHIVE #x20)
;; the DOS bits of P: on Windows from the snapshot's attribute word (or the
;; target's, for a link read through), on Linux from user.DOSATTRIB
(define (nio-dos-bits p snap follow?)
  (cond ((nio-windows?)
         (if (vector-ref snap 0)
             (bytevector-u32-ref (vector-ref snap 0) 0 (endianness little))
             (win32-dos-bits (nfp p) (nio-shown p) follow?)))
        (else (nio-with-attr-fd (nfp p) (nio-shown p) follow?
                (lambda (fd) (nio-linux-dos-bits fd (nio-shown p)))))))
(define (nio-dos-ref snap bits nm)
  (define (on? b) (not (= 0 (bitwise-and bits b))))
  (cond ((string=? nm "readonly") (on? nio-dos-READONLY))
        ((string=? nm "hidden") (on? nio-dos-HIDDEN))
        ((string=? nm "system") (on? nio-dos-SYSTEM))
        ((string=? nm "archive") (on? nio-dos-ARCHIVE))
        ((string=? nm "attributes") bits)
        (else (nio-snap-ref snap nm))))
(define (nio-dos-snapshot p follow? btime?)
  (let ((snap (nio-snapshot (nfp p) follow? (nio-shown p) btime?)))
    (cons snap (nio-dos-bits p snap follow?))))
(define (nio-dos-update! p follow? flag on?)
  (if (nio-windows?)
      (win32-dos-update! (nfp p) (nio-shown p) follow? flag on?)
      (nio-linux-dos-update! (nfp p) (nio-shown p) follow? flag on?)))
(define (nio-dos-attrs-getter nm)
  (lambda (self) (let ((st (jhost-state self))) (nio-dos-ref (car st) (cdr st) nm))))
(register-host-methods! "dos-attrs"
  (append (map (lambda (nm) (cons nm (nio-dos-attrs-getter nm))) nio-basic-attr-names)
          (list (cons "isReadOnly" (nio-dos-attrs-getter "readonly"))
                (cons "isHidden" (nio-dos-attrs-getter "hidden"))
                (cons "isSystem" (nio-dos-attrs-getter "system"))
                (cons "isArchive" (nio-dos-attrs-getter "archive")))))
(hashtable-set! jhost-tag->fqn "dos-attrs"
                (if (nio-windows?) "sun.nio.fs.WindowsFileAttributes" "sun.nio.fs.LinuxDosFileAttributeView$1"))
(define (nio-dos-set-bool! p follow? nm value)
  (let ((flag (cond ((string=? nm "readonly") nio-dos-READONLY) ((string=? nm "hidden") nio-dos-HIDDEN)
                    ((string=? nm "system") nio-dos-SYSTEM) (else nio-dos-ARCHIVE))))
    (unless (boolean? value) (jolt-checkcast-fail value "java.lang.Boolean"))
    (nio-dos-update! p follow? flag value)))
(define (nio-dos-view-setter nm)
  (lambda (self v) (nio-dos-set-bool! (nio-xview-path self) (nio-xview-follow? self) nm v) jolt-nil))
(register-host-methods! "dos-attr-view"
  (list (cons "name" (lambda (self) "dos"))
        (cons "readAttributes" (lambda (self)
                                 (make-jhost "dos-attrs" (nio-dos-snapshot (nio-xview-path self) (nio-xview-follow? self) #t))))
        (cons "setTimes" (lambda (self modified access created)
                           (for-each (lambda (attr value)
                                       (unless (jolt-nil? value)
                                         (apply nio-files-call "setAttribute" (nio-xview-path self) attr value
                                                (vector-ref (jhost-state self) 1))))
                                     '("basic:lastModifiedTime" "basic:lastAccessTime" "basic:creationTime")
                                     (list modified access created))
                           jolt-nil))
        (cons "setReadOnly" (nio-dos-view-setter "readonly"))
        (cons "setHidden" (nio-dos-view-setter "hidden"))
        (cons "setSystem" (nio-dos-view-setter "system"))
        (cons "setArchive" (nio-dos-view-setter "archive"))))
(hashtable-set! jhost-tag->fqn "dos-attr-view"
                (if (nio-windows?) "sun.nio.fs.WindowsFileAttributeViews$Dos" "sun.nio.fs.LinuxDosFileAttributeView"))

;; acl: Windows' owner and DACL
(register-host-methods! "acl-attr-view"
  (list (cons "name" (lambda (self) "acl"))
        (cons "getOwner" (lambda (self) (win32-get-owner (nio-xview-fp self) (nio-xview-shown self) (nio-xview-follow? self))))
        (cons "setOwner" (lambda (self owner)
                           (win32-set-owner! (nio-xview-fp self) (nio-xview-shown self) (nio-xview-follow? self) owner)
                           jolt-nil))
        (cons "getAcl" (lambda (self)
                         (make-arraylist (win32-get-acl (nio-xview-fp self) (nio-xview-shown self) (nio-xview-follow? self)))))
        (cons "setAcl" (lambda (self acl)
                         (win32-set-acl! (nio-xview-fp self) (nio-xview-shown self) (nio-xview-follow? self) acl)
                         jolt-nil))))
(hashtable-set! jhost-tag->fqn "acl-attr-view" "sun.nio.fs.WindowsAclFileAttributeView")

;; ---- reading and writing through "view:name" specs ------------------------------
;; "view:names" -> (view . names), the view "basic" when there is no colon
(define (nio-spec-parts spec)
  (let ((colon (let loop ((j 0)) (cond ((>= j (string-length spec)) #f)
                                       ((char=? (string-ref spec j) #\:) j) (else (loop (+ j 1)))))))
    (if colon
        (cons (substring spec 0 colon) (substring spec (+ colon 1) (string-length spec)))
        (cons "basic" spec))))
;; The alist readAttributes(path, "view:names") answers for a view whose values
;; are not all in the stat snapshot -- dos, acl, user, and Windows' owner -- or #f
;; for any other view, which nio-read-attributes reads from one snapshot.
(define (nio-special-view-read p spec opts)
  (let* ((parts (nio-spec-parts spec)) (view (car parts)) (names (cdr parts))
         (follow? (not (nio-opts-nofollow? opts))))
    (cond
      ((and (string=? view "user") (nio-user-view?)) (nio-user-read-alist p names follow?))
      ((and (string=? view "dos") (nio-dos-view?))
       (let* ((ns (nio-attr-spec-names spec (lambda () #f)))
              (sb (nio-dos-snapshot p follow? (and (member "creationTime" ns) #t))))
         (map (lambda (nm) (cons nm (nio-dos-ref (car sb) (cdr sb) nm))) ns)))
      ;; AbstractAclFileAttributeView / FileOwnerAttributeViewImpl: a name they
      ;; do not have is refused with the view in the message
      ((or (and (string=? view "acl") (nio-acl-view?)) (and (string=? view "owner") (nio-windows?)))
       (let* ((allowed (if (string=? view "acl") '("acl" "owner") '("owner")))
              (want (fold-left (lambda (acc nm)
                                 (cond ((string=? nm "*") (append acc (filter (lambda (a) (not (member a acc))) allowed)))
                                       ((member nm allowed) (if (member nm acc) acc (append acc (list nm))))
                                       (else (throw-jvm 'IllegalArgumentException
                                                        (string-append "'" view ":" nm "' not recognized")))))
                               '() (nio-java-split-commas names))))
         (map (lambda (nm)
                (cons nm (if (string=? nm "acl")
                             (record-method-dispatch (nio-xview "acl-attr-view" p opts) "getAcl" (jolt-vector))
                             (win32-get-owner (nfp p) (nio-shown p) follow?))))
              want)))
      (else #f))))

;; Files.setAttribute(path, "view:name", value): AbstractFileSystemProvider
;; splits the spec, refuses an empty view with IllegalArgumentException and one
;; the platform has not with UnsupportedOperationException, and the view sets
;; the name or refuses it as "'view:name' not recognized". A view's names
;; include those of the view it extends (unix > posix > basic, dos > basic).
(define (nio-set-attribute! path attr value opts)
  (let* ((spec (npath-string-of attr)) (parts (nio-spec-parts spec))
         (view (car parts)) (nm (cdr parts))
         (follow? (not (nio-opts-nofollow? opts)))
         (unknown (lambda () (throw-jvm 'IllegalArgumentException (string-append "'" view ":" nm "' not recognized")))))
    (when (string=? view "") (throw-jvm 'IllegalArgumentException spec))
    (unless (member view (nio-host-attribute-views))
      (throw-jvm 'UnsupportedOperationException (string-append "View '" view "' not available")))
    (cond
      ((string=? view "user") (nio-user-set! path follow? nm value))
      ((string=? view "acl")
       (cond ((string=? nm "owner") (win32-set-owner! (nfp path) (nio-shown path) follow? value))
             ((string=? nm "acl") (win32-set-acl! (nfp path) (nio-shown path) follow? value))
             (else (unknown))))
      ((string=? view "owner")
       (if (string=? nm "owner") (nio-files-call "setOwner" path value) (unknown)))
      ((and (string=? view "dos") (member nm '("readonly" "hidden" "system" "archive")))
       (nio-dos-set-bool! path follow? nm value))
      ((and (member view '("posix" "unix")) (string=? nm "permissions"))
       (nio-files-call "setPosixFilePermissions" path value))
      ((and (member view '("posix" "unix")) (string=? nm "owner"))
       (nio-files-call "setOwner" path value))
      ((and (member view '("posix" "unix")) (string=? nm "group"))
       (nio-host-set-group path value))
      ((and (string=? view "unix") (string=? nm "mode"))
       (nio-chmod! path (jnum->exact value)))
      ((and (string=? view "unix") (member nm '("uid" "gid")))
       (nio-chown-ids! path (if (string=? nm "uid") (jnum->exact value) #xFFFFFFFF)
                       (if (string=? nm "gid") (jnum->exact value) #xFFFFFFFF)))
      ((member nm '("lastModifiedTime" "creationTime" "lastAccessTime"))
       (nio-set-time-attribute! path nm value opts))
      (else (unknown)))
    (->path path)))

;; ---- principals: lookup, groups -----------------------------------------------------
;; UserPrincipalLookupService. POSIX: getpwnam/getgrnam, a name with no entry
;; that reads as a number being the id itself, and anything else
;; UserPrincipalNotFoundException; the principal keeps the name it was asked
;; for. Windows: LookupAccountNameW.
(define c-getgrnam (jolt-foreign-proc-collect-safe "getgrnam" '(cstring) 'iptr))
(define (nio-lookup-principal name group?)
  (let ((n (npath-string-of name)))
    (if (nio-windows?)
        (let ((p (win32-lookup-principal n)))
          (when (and group? (not (string=? (jhost-tag p) "win-group-principal")))
            (nio-principal-not-found))
          p)
        (let ((found (if group? (and c-getgrnam (not (= 0 (c-getgrnam n)))) (and c-getpwnam (not (= 0 (c-getpwnam n)))))))
          (unless (or found (and (> (string-length n) 0) (for-all char-numeric? (string->list n))))
            (nio-principal-not-found))
          (make-jhost (if group? "group-principal" "user-principal") n)))))
(register-host-methods! "host-principal-lookup"
  (list (cons "lookupPrincipalByName" (lambda (self name) (nio-lookup-principal name #f)))
        (cons "lookupPrincipalByGroupName" (lambda (self name) (nio-lookup-principal name #t)))))
(hashtable-set! jhost-tag->fqn "host-principal-lookup"
                (if (nio-windows?) "sun.nio.fs.WindowsFileSystem$LookupService$1" "sun.nio.fs.UnixFileSystem$LookupService$1"))
;; the uid or gid a principal names: its entry's, or the number it is
(define (nio-principal-id name group?)
  (let ((e (if group? (and c-getgrnam (c-getgrnam name)) (and c-getpwnam (c-getpwnam name)))))
    (cond ((and e (not (= 0 e))) (sa-foreign-ref 'unsigned-32 e 16))
          ((string->number name) => (lambda (n) n))
          (else (nio-principal-not-found)))))
(define (nio-chown-ids! p uid gid)
  (unless c-chown (throw-jvm 'UnsupportedOperationException "chown is not supported on this host"))
  (let-values (((r err) (io-call+errno (c-chown (nfp p) uid gid))))
    (unless (= 0 r) (nio-errno-throw (nio-shown p) #f err))))
;; PosixFileAttributeView.setGroup; struct group keeps gr_gid at 16 on every
;; 64-bit host here, as struct passwd keeps pw_uid
(define (nio-host-set-group p group)
  (unless (nio-groupprin? group)
    (throw-jvm 'ClassCastException "group is not a java.nio.file.attribute.GroupPrincipal"))
  (nio-chown-ids! p #xFFFFFFFF (nio-principal-id (jhost-state group) #t)))

(register-host-methods! "nio-filesystem"
  (list (cons "supportedFileAttributeViews" (lambda (self) (apply jolt-hash-set (nio-host-attribute-views))))
        (cons "getUserPrincipalLookupService" (lambda (self) (make-jhost "host-principal-lookup" self)))))

;; ---- the default FileSystem's own members --------------------------------------
;; It is always open and writable, and close is refused, as the JDK's default
;; filesystem refuses it. The roots are File.listRoots' ("/", or the drives).
(define (nio-host-root-directories self)
  (list->cseq (map (lambda (r) (npath-get r))
                   (file-list-roots-for (nio-windows?) file-exists?))))
;; getFileStores: a store per mounted filesystem, in the order the system lists
;; them; one the process cannot read is left out, as the JDK's iterator skips a
;; mount whose store it cannot make. macOS lists mounts with getfsstat(2), which
;; fills an array of the statfs records nio-statfs-layout reads (2168 bytes each
;; with 64-bit inodes, the mount point at offset 88); Linux reads
;; /proc/self/mounts and drops an entry mounted with the "ignore" option.
(define c-getfsstat (and (eq? (sa-os-family) 'macos)
                         (or (jolt-foreign-proc-collect-safe "getfsstat$INODE64" '(buf int int) 'int)
                             (jolt-foreign-proc-collect-safe "getfsstat" '(buf int int) 'int))))
(define nio-macos-statfs-size 2168)
(define nio-MNT-NOWAIT 2)
(define (nio-host-mount-points)
  (case (sa-os-family)
    ((macos)
     (if (not c-getfsstat)
         '()
         (let ((n (c-getfsstat #f 0 nio-MNT-NOWAIT)))        ; NULL asks for the count
           (if (<= n 0)
               '()
               (let* ((buf (make-bytevector (* n nio-macos-statfs-size) 0))
                      (got (c-getfsstat buf (bytevector-length buf) nio-MNT-NOWAIT)))
                 (let loop ((i 0) (acc '()))
                   (if (>= i got)
                       (reverse acc)
                       (loop (+ i 1)
                             (cons (nio-bv-cstr buf (+ (* i nio-macos-statfs-size) (vector-ref nio-statfs-layout 7)))
                                   acc)))))))))
    ((linux)
     (let ((rows (guard (e (#t '()))
                   (call-with-input-file "/proc/self/mounts"
                     (lambda (in)
                       (let loop ((acc '()))
                         (let ((l (get-line in)))
                           (if (eof-object? l) (reverse acc) (loop (cons l acc))))))))))
       (fold-right (lambda (row acc)
                     (let ((fields (nio-split-spaces row)))
                       (if (and (>= (length fields) 4)
                                (not (member "ignore" (nio-split-commas (cadddr fields)))))
                           (cons (nio-unescape-mount (cadr fields)) acc)
                           acc)))
                   '() rows)))
    (else '())))
(define (nio-host-file-stores self)
  (unless (and c-statfs nio-statfs-layout)
    (throw-jvm 'UnsupportedOperationException
               (string-append "getFileStores is not supported on this host: " (sa-host-tag))))
  (list->cseq
   (fold-right (lambda (mnt acc)
                 (let ((st (guard (e (#t #f)) (nio-host-file-store (npath-get mnt)))))
                   (if st (cons st acc) acc)))
               '() (nio-host-mount-points))))
;; FileSystem.provider(): the default provider, whose members are the Files
;; operations; a URI is a "file" URI, and newFileSystem on one is refused because
;; the default filesystem already exists, as UnixFileSystemProvider refuses it.
(define (nio-host-check-access self path . modes)
  (let ((fp (nfp path)))
    (unless (nio-dest-present? fp) (nio-no-such-file (nio-shown path)))
    (for-each (lambda (mode)
                (let ((bit (case (and (jhost? mode) (jhost-state mode))
                             ((read) access-r-ok) ((write) access-w-ok) ((execute) access-x-ok)
                             (else #f))))
                  (when (and bit (not (file-accessible? fp bit)))
                    (nio-fs-throw "java.nio.file.AccessDeniedException" (nio-shown path)))))
              (npath-spread-args modes))
    jolt-nil))
(define (nio-host-provider-files op)
  (lambda (self . args) (apply nio-files-call op args)))
(register-host-methods! "host-file-system-provider"
  (append
   (list
    (cons "getScheme" (lambda (self) "file"))
    (cons "getFileSystem" (lambda (self uri) ((nio-provider-get-file-system default-nio-provider) uri)))
    (cons "getPath" (lambda (self uri) (npath-get uri)))
    (cons "newFileSystem"
          (lambda (self first . rest)
            (if (nio-path? first)
                (throw-jvm 'UnsupportedOperationException jolt-nil)
                (apply (nio-provider-new-file-system default-nio-provider) first rest))))
    (cons "newFileChannel" (lambda (self path . opts) (apply nio-host-file-channel path opts)))
    (cons "readAttributesIfExists"
          (lambda (self path what . opts)
            (jolt-catch-when (e ((rd-instance-of? "java.nio.file.NoSuchFileException" (jolt-unwrap-throw e)) jolt-nil))
              (apply nio-files-call "readAttributes" path what opts))))
    (cons "checkAccess" nio-host-check-access))
   (map (lambda (op) (cons op (nio-host-provider-files op)))
        '("newInputStream" "newOutputStream" "newByteChannel" "newDirectoryStream" "createDirectory"
          "createSymbolicLink" "createLink" "delete" "deleteIfExists" "readSymbolicLink" "copy"
          "move" "isSameFile" "isHidden" "getFileStore" "getFileAttributeView" "readAttributes"
          "setAttribute" "exists"))))
(hashtable-set! jhost-tag->fqn "host-file-system-provider" "java.nio.file.spi.FileSystemProvider")
(define nio-host-provider (make-jhost "host-file-system-provider" #f))
(register-host-methods! "nio-filesystem"
  (list (cons "provider" (lambda (self) nio-host-provider))
        (cons "getRootDirectories" nio-host-root-directories)
        (cons "getFileStores" nio-host-file-stores)
        (cons "isOpen" (lambda (self) #t))
        (cons "isReadOnly" (lambda (self) #f))
        (cons "close" (lambda (self) (throw-jvm 'UnsupportedOperationException jolt-nil)))))

;; getFileAttributeView: the dos, acl and user views are their own values; the
;; others the generic view over the Files operations
(define nio-host-generic-view (nio-attribute-view nio-host-attribute-views))
(define (nio-host-file-attribute-view p view . opts)
  (let ((nm (nio-view-name view)))
    (cond ((not (member nm (nio-host-attribute-views))) jolt-nil)
          ((string=? nm "dos") (nio-xview "dos-attr-view" p opts))
          ((string=? nm "acl") (nio-xview "acl-attr-view" p opts))
          ((string=? nm "user") (nio-xview "user-attr-view" p opts))
          (else (apply nio-host-generic-view p view opts)))))

(set! files-accum-chunks
      (cons (list (cons "newByteChannel" nio-host-byte-channel)
                  (cons "getFileStore" nio-host-file-store)
                  (cons "setOwner" nio-host-set-owner)
                  (cons "getFileAttributeView" nio-host-file-attribute-view))
            files-accum-chunks))

;; ---- Files operations every provider shares --------------------------------------
;; Text, streams of paths, comparison and cross-filesystem copies are built from a
;; provider's primitives -- its bytes, its directory stream, its attributes --
;; the way the JDK's Files builds them on FileSystemProvider, so one
;; implementation serves every filesystem.
;; A Charset, or a charset name.
(define (nio-charset-arg? x) (or (string? x) (and (jhost? x) (string=? (jhost-tag x) "charset"))))
(define (nio-charset-name args)
  (if (and (pair? args) (nio-charset-arg? (car args))) (string-charset-name args) "UTF-8"))
(define (nio-after-charset args)
  (if (and (pair? args) (nio-charset-arg? (car args))) (cdr args) args))
;; The provider of path P: the host's for what is no Path, but nil is refused, as the JDK's
;; provider(path) refuses it.
(define (nio-provider-of p)
  (cond ((nio-path? p) (nio-path-provider p))
        ((jolt-nil? p)
         (throw-jvm 'NullPointerException (jolt-null-invoke "java.nio.file.Path.getFileSystem()" "path")))
        (else default-nio-provider)))
(define (nio-path-bytes p) ((nio-provider-read-bytes (nio-provider-of p)) p))
;; The JDK reads and writes text with a REPORTING coder: malformed input raises
;; MalformedInputException rather than decoding to U+FFFD, and a character the
;; charset cannot hold UnmappableCharacterException rather than writing "?".
(define (nio-decode-strict bv cs-name) (charset-decode-report bv cs-name))
(define (nio-read-text p args) (nio-decode-strict (nio-path-bytes p) (nio-charset-name args)))

(define (nio-files-read-string p . args)
  (when (jolt-nil? p) (throw-jvm 'NullPointerException jolt-nil))
  (nio-read-text p args))
(define (nio-files-read-all-lines p . args)
  (make-pvec (list->vector (string-lines (nio-read-text p args)))))
;; A stream whose elements are read as they are pulled, as Files.lines and walk
;; are on the JDK: an IOException met then is UncheckedIOException, its cause the
;; IOException and its message the cause's toString, and any other throwable
;; passes as it is.
(define (unchecked-io thunk)
  (jolt-catch-when (e ((raised-io-exception e)
                       (throw-exc "java.io.UncheckedIOException" (raised-io-exception e))))
    (thunk)))
;; Files.lines: the file opened now -- a missing one is NoSuchFileException at
;; the call -- and decoded through the charset's reporting decoder as the stream
;; is consumed, a block at a time; closing the stream closes the file. UTF-8
;; decodes each block of bytes whole, cut at a character boundary, the way
;; readString decodes the file.
(define (nio-files-lines p . args)
  (let* ((in (nio-files-call "newInputStream" p))
         (bp (stream-byte-port in))
         (cs (nio-charset-name args))
         (read-chunk
          (if (string=? (charset-canonical-down cs) "utf-8")
              (let ((carry (make-bytevector 0)))
                (lambda ()
                  (let ((bv (get-bytevector-n bp 262144)))
                    (cond
                      ((and (eof-object? bv) (fx=? (bytevector-length carry) 0)) bv)
                      ((eof-object? bv)
                       (let ((last carry)) (set! carry (make-bytevector 0)) (charset-decode-report last "UTF-8")))
                      (else
                       (let* ((buf (if (fx=? (bytevector-length carry) 0)
                                       bv
                                       (let ((b (make-bytevector (fx+ (bytevector-length carry) (bytevector-length bv)))))
                                         (bytevector-copy! carry 0 b 0 (bytevector-length carry))
                                         (bytevector-copy! bv 0 b (bytevector-length carry) (bytevector-length bv))
                                         b)))
                              (n (bytevector-length buf))
                              (cut (%utf8-chunk-boundary buf 0 n))
                              (head (if (fx=? cut n) buf (let ((h (make-bytevector cut))) (bytevector-copy! buf 0 h 0 cut) h))))
                         (set! carry (if (fx=? cut n)
                                         (make-bytevector 0)
                                         (let ((t (make-bytevector (fx- n cut)))) (bytevector-copy! buf cut t 0 (fx- n cut)) t)))
                         (charset-decode-report head "UTF-8")))))))
              (let ((port (charset-input-port bp cs "lines" #t)))
                (lambda () (get-string-n port 65536)))))
         (s (make-stream 'ref (nio-chunk-lines read-chunk))))
    (vector-set! (jhost-state s) 2 (list (lambda () (close-port bp))))
    s))
;; The lines of the text READ-CHUNK hands out a block at a time (a string, or
;; the eof object at the end) as a lazy seq, split as BufferedReader.readLine
;; splits them ("\n", "\r", "\r\n").
(define (nio-chunk-lines read-chunk)
  (define (cells lines tail)          ; LINES newest first, in front of TAIL
    (fold-left (lambda (rest line) (st-cell line rest)) tail lines))
  (define (more pending skip-lf?)
    (st-lazy
     (lambda ()
       (let loop ((pending pending) (skip-lf? skip-lf?))
         (let ((chunk (unchecked-io read-chunk)))
           (if (eof-object? chunk)
               (if (string=? pending "") jolt-nil (st-cell pending jolt-nil))
               (let* ((text (if (string=? pending "") chunk (string-append pending chunk)))
                      (n (string-length text))
                      (from (if (and skip-lf? (fx>? n 0) (char=? (string-ref text 0) #\newline)) 1 0)))
                 (let scan ((i from) (start from) (acc '()))
                   (cond
                     ((fx=? i n)
                      (let ((rest (substring text start n)))
                        (if (null? acc) (loop rest #f) (cells acc (more rest #f)))))
                     ((char=? (string-ref text i) #\newline)
                      (scan (fx+ i 1) (fx+ i 1) (cons (substring text start i) acc)))
                     ((char=? (string-ref text i) #\return)
                      (let ((acc (cons (substring text start i) acc)))
                        (if (fx<? (fx+ i 1) n)
                            (let ((j (if (char=? (string-ref text (fx+ i 1)) #\newline) (fx+ i 2) (fx+ i 1))))
                              (scan j j acc))
                            ;; a "\r" ends the block: a "\n" opening the next is its
                            (cells acc (more "" #t)))))
                     (else (scan (fx+ i 1) start acc)))))))))))
  (more "" #f))
;; newBufferedReader and newBufferedWriter are the JDK's: a reader over the
;; charset's newDecoder and a writer over its newEncoder, both REPORTING.
(define (nio-files-buffered-reader p . args)
  (host-new "BufferedReader"
            (host-new "InputStreamReader" (nio-files-call "newInputStream" p)
                      (record-method-dispatch (charset-for-name (nio-charset-name args)) "newDecoder" jolt-nil))))
(define (nio-files-buffered-writer p . args)
  (host-new "BufferedWriter"
            (host-new "OutputStreamWriter"
                      (apply nio-files-call "newOutputStream" p (nio-after-charset args))
                      (record-method-dispatch (charset-for-name (nio-charset-name args)) "newEncoder" jolt-nil))))
(define (nio-files-write-string p text . args)
  (when (or (jolt-nil? p) (jolt-nil? text)) (throw-jvm 'NullPointerException jolt-nil))
  (let ((bytes (charset-encode-report (jolt-str-piece text) (nio-charset-name args))))
    (apply nio-files-call "write" p (na-bv->bytearray bytes) (nio-after-charset args))))
(define (nio-files-mismatch a b)
  (let* ((x (nio-path-bytes a)) (y (nio-path-bytes b))
         (n (min (bytevector-length x) (bytevector-length y))))
    (let loop ((i 0))
      (cond ((< i n) (if (= (bytevector-u8-ref x i) (bytevector-u8-ref y i)) (loop (+ i 1)) i))
            ((= (bytevector-length x) (bytevector-length y)) -1)
            (else n)))))

;; walk / find: pre-order, a directory's children in its directory stream's
;; order; a link is followed only under FOLLOW_LINKS. Lazy, as the JDK's
;; FileTreeIterator is: the start is checked and, being a directory, listed at
;; the call, and every directory below it is listed when the walk reaches it, an
;; IOException there arriving as UncheckedIOException (unchecked-io).
(define (nio-walk-seq start depth opts)
  (let* ((follow? (nio-opts-follow? (list->cseq (npath-spread-args opts))))
         (link-opts (if follow? '() (list fvo-nofollow)))
         (depth (nio-walk-depth depth)))
    ;; PATH at LEVEL as #(path level how keys). HOW the walk treats it: #t, go below
    ;; it; #f, don't; 'loop, a link to one of the directories above, whose KEYS these
    ;; are, its own first.
    (define (item path level keys)
      (let* ((enter? (and (< level depth) (apply nio-files-call "isDirectory" path link-opts) #t))
             (key (and enter? follow?
                       (nio-walk-key (nio-files-call "readAttributes" path
                                       (jolt-class-for "java.nio.file.attribute.BasicFileAttributes"))))))
        (vector path level (if (nio-walk-loops? key keys) 'loop enter?) (if key (cons key keys) keys))))
    ;; the items below a descended directory, in its stream's order
    (define (children it)
      (let ((level (+ (vector-ref it 1) 1)))
        (map (lambda (child) (item child level (vector-ref it 3)))
             (seq->list (jolt-seq (nio-files-call "newDirectoryStream" (vector-ref it 0)))))))
    ;; STACK is a list of sibling lists still to visit, innermost first. A file's
    ;; cell is built at once; a directory's listing waits for its rest to be asked for.
    (define (walk stack)
      (cond ((null? stack) jolt-nil)
            ((null? (car stack)) (walk (cdr stack)))
            (else
             (let ((it (caar stack)) (rest (cons (cdar stack) (cdr stack))))
               (if (eq? (vector-ref it 2) 'loop)
                   ;; what comes before it is delivered first
                   (st-lazy (lambda ()
                              (unchecked-io
                                (lambda () (jolt-throw (nio-walk-loop-exception (vector-ref it 0)))))))
                   (st-cell (vector-ref it 0)
                            (if (vector-ref it 2)
                                (st-lazy (lambda () (walk (cons (unchecked-io (lambda () (children it))) rest))))
                                (walk rest))))))))
    (unless (apply nio-files-call "exists" start link-opts)
      (nio-no-such-file (nio-shown start)))
    (let ((top (item start 0 '())))
      (st-cell start (walk (list (if (vector-ref top 2) (children top) '())))))))
(define (nio-files-list p)
  (make-stream 'ref (jolt-seq (nio-files-call "newDirectoryStream" p))))
(define (nio-files-walk p . args)
  (let-values (((depth opts) (if (and (pair? args) (number? (car args)))
                                 (values (car args) (cdr args))
                                 (values 2147483647 args))))
    (make-stream 'ref (nio-walk-seq p depth opts))))
;; Each entry's attributes are read as the walk reads them: of a link itself
;; unless following, and of the link itself when following finds no target.
(define (nio-files-find p depth predicate . opts)
  (let ((attrs-class (jolt-class-for "java.nio.file.attribute.BasicFileAttributes"))
        (follow? (nio-opts-follow? (list->cseq (npath-spread-args opts)))))
    (make-stream 'ref
      (st-filter (lambda (path)
                   (let ((attrs (unchecked-io
                                 (lambda ()
                                   (if follow?
                                       (jolt-catch-when (e ((raised-io-exception e)
                                                            (nio-files-call "readAttributes" path attrs-class fvo-nofollow)))
                                         (nio-files-call "readAttributes" path attrs-class))
                                       (nio-files-call "readAttributes" path attrs-class fvo-nofollow))))))
                     (jolt-truthy? (jolt-fi-call predicate "test" path attrs))))
                 (nio-walk-seq p depth opts)))))

;; ---- Files.probeContentType ----------------------------------------------------
;; The JDK's default detector, measured against OpenJDK 21: on Linux (and the
;; BSDs) it asks ~/.mime.types, then /etc/mime.types, then the JDK's own table
;; (URLConnection.getFileNameMap, content-types.properties); on macOS
;; ~/.mime.types, then the table (the JDK's Uniform Type Identifier lookup in
;; between is not modelled, so a type only macOS knows answers nil); on Windows
;; the table (the JDK's registry lookup is not modelled either).
;; Nothing reads the file itself, so a path that does not exist is typed by its
;; name too.

;; content-types.properties from OpenJDK 21: extension (lower case, no dot) ->
;; type. URLConnection.guessContentTypeFromName answers from this alone.
(define nio-jdk-content-types
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (p) (hashtable-set! h (car p) (cdr p)))
      '(("7z" . "application/x-7z-compressed") ("a" . "application/octet-stream")
       ("aac" . "audio/aac") ("adoc" . "text/plain")
       ("ai" . "application/postscript") ("aif" . "audio/x-aiff")
       ("aifc" . "audio/x-aiff") ("aiff" . "audio/x-aiff")
       ("arc" . "application/octet-stream") ("au" . "audio/basic")
       ("avi" . "application/x-troff-msvideo") ("bcpio" . "application/x-bcpio")
       ("bin" . "application/octet-stream") ("bmp" . "image/bmp")
       ("bz2" . "application/bz2") ("c" . "text/plain") ("c++" . "text/plain")
       ("cc" . "text/plain") ("cdf" . "application/x-netcdf")
       ("cpio" . "application/x-cpio") ("css" . "text/css") ("csv" . "text/csv")
       ("doc" . "application/msword")
       ("docx" . "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
       ("dump" . "application/octet-stream") ("dvi" . "application/x-dvi")
       ("el" . "text/plain") ("eps" . "application/postscript")
       ("etx" . "text/x-setext") ("exe" . "application/octet-stream")
       ("flac" . "audio/flac") ("fpix" . "image/vnd.fpx") ("fpx" . "image/vnd.fpx")
       ("gif" . "image/gif") ("gtar" . "application/x-gtar")
       ("gz" . "application/gzip") ("h" . "text/plain")
       ("hdf" . "application/x-hdf") ("hqx" . "application/octet-stream")
       ("htm" . "text/html") ("html" . "text/html") ("ief" . "image/ief")
       ("jar" . "application/java-archive") ("java" . "text/plain")
       ("jfif" . "image/jpeg") ("jfif-tbnl" . "image/jpeg") ("jpe" . "image/jpeg")
       ("jpeg" . "image/jpeg") ("jpg" . "image/jpeg") ("js" . "text/javascript")
       ("json" . "application/json") ("latex" . "application/x-latex")
       ("m4a" . "audio/mp4") ("m4v" . "video/mp4")
       ("man" . "application/x-troff-man") ("markdown" . "text/markdown")
       ("md" . "text/markdown") ("me" . "application/x-troff-me")
       ("mime" . "message/rfc822") ("mov" . "video/quicktime")
       ("movie" . "video/x-sgi-movie") ("mp2" . "audio/mpeg")
       ("mp3" . "audio/mpeg") ("mp4" . "video/mp4") ("mpe" . "video/mpeg")
       ("mpeg" . "video/mpeg") ("mpg" . "video/mpeg")
       ("ms" . "application/x-troff-ms") ("mv" . "video/x-sgi-movie")
       ("nc" . "application/x-netcdf") ("o" . "application/octet-stream")
       ("oda" . "application/oda")
       ("odp" . "application/vnd.oasis.opendocument.presentation")
       ("ods" . "application/vnd.oasis.opendocument.spreadsheet")
       ("odt" . "application/vnd.oasis.opendocument.text") ("oga" . "audio/ogg")
       ("ogg" . "audio/ogg") ("ogv" . "video/ogg") ("opus" . "audio/ogg")
       ("pbm" . "image/x-portable-bitmap") ("pdf" . "application/pdf")
       ("pgm" . "image/x-portable-graymap") ("php" . "text/plain")
       ("pl" . "text/plain") ("png" . "image/png")
       ("pnm" . "image/x-portable-anymap") ("ppm" . "image/x-portable-pixmap")
       ("ppt" . "application/vnd.ms-powerpoint")
       ("pptx" . "application/vnd.openxmlformats-officedocument.presentationml.presentation")
       ("ps" . "application/postscript") ("py" . "text/plain")
       ("qt" . "video/quicktime") ("rar" . "application/vnd.rar")
       ("ras" . "image/x-cmu-rast") ("rgb" . "image/x-rgb")
       ("roff" . "application/x-troff") ("rtf" . "application/rtf")
       ("saveme" . "application/octet-stream") ("sh" . "application/x-shar")
       ("shar" . "application/x-shar") ("snd" . "audio/basic")
       ("spx" . "audio/ogg") ("src" . "application/x-wais-source")
       ("sv4cpio" . "application/x-sv4cpio") ("sv4crc" . "application/x-sv4crc")
       ("svg" . "image/svg+xml") ("svgz" . "image/svg+xml")
       ("t" . "application/x-troff") ("tar" . "application/x-tar")
       ("tex" . "application/x-tex") ("texi" . "application/x-texinfo")
       ("texinfo" . "application/x-texinfo") ("text" . "text/plain")
       ("tif" . "image/tiff") ("tiff" . "image/tiff")
       ("tr" . "application/x-troff") ("tsv" . "text/tab-separated-values")
       ("txt" . "text/plain") ("ustar" . "application/x-ustar")
       ("wasm" . "application/wasm") ("wav" . "audio/x-wav")
       ("webm" . "video/webm") ("webp" . "image/webp")
       ("wsrc" . "application/x-wais-source") ("xbm" . "image/x-xbitmap")
       ("xls" . "application/vnd.ms-excel")
       ("xlsx" . "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
       ("xml" . "application/xml") ("xpm" . "image/x-xbitmap")
       ("xwd" . "image/x-xwindowdump") ("z" . "application/octet-stream")
       ("zip" . "application/zip")))
    h))

;; FileNameMap.getContentTypeFor (sun.net.www.MimeTable.findByFileName): the
;; extension is what follows the last dot, when no / or ? comes after it, once
;; anything from a # past the first character is cut; matched in any case.
(define (nio-index-of-last s ch)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) #f) ((char=? (string-ref s i) ch) i) (else (loop (- i 1))))))
(define (nio-file-name-map-type name)
  (let* ((hash (nio-index-of-last name #\#))
         (name (if (and hash (> hash 0)) (substring name 0 hash) name))
         (at (fold-left (lambda (best ch)
                          (let ((i (nio-index-of-last name ch)))
                            (if (and i (or (not best) (> i best))) i best)))
                        #f '(#\. #\/ #\?))))
    (and at (char=? (string-ref name at) #\.)
         (hashtable-ref nio-jdk-content-types
                        (ascii-string-down (substring name (+ at 1) (string-length name)))
                        #f))))

;; One mime.types file (MimeTypesFileTypeDetector), read once, the first time
;; a probe needs it: "type ext ext ..." per line, # to the end of a line a
;; comment, and a line holding = in the Solaris form "type=t exts=a,b". The
;; first entry for an extension wins; extensions match exactly, in their case.
(define (nio-mime-split s pred)
  (let loop ((i 0) (start #f) (acc '()))
    (cond ((= i (string-length s))
           (reverse (if start (cons (substring s start i) acc) acc)))
          ((pred (string-ref s i))
           (loop (+ i 1) #f (if start (cons (substring s start i) acc) acc)))
          (else (loop (+ i 1) (or start i) acc)))))
(define (nio-mime-solaris-field words key)
  (let ((k (string-length key)))
    (let loop ((ws words))
      (cond ((null? ws) #f)
            ((and (>= (string-length (car ws)) k) (string=? (substring (car ws) 0 k) key))
             (substring (car ws) k (string-length (car ws))))
            (else (loop (cdr ws)))))))
(define (nio-mime-types-load path)
  (let ((h (make-hashtable string-hash string=?))
        (text (guard (_ (#t #f))
                (and (file-regular? path)
                     (call-with-port
                       (open-file-input-port path (file-options) (buffer-mode block)
                                             (make-transcoder (utf-8-codec) (eol-style lf)
                                                              (error-handling-mode replace)))
                       get-string-all)))))
    (when (string? text)
      (for-each
        (lambda (line)
          (let* ((line (let ((c (let loop ((i 0))
                                  (cond ((= i (string-length line)) #f)
                                        ((char=? (string-ref line i) #\#) i)
                                        (else (loop (+ i 1)))))))
                         (if c (substring line 0 c) line)))
                 (words (nio-mime-split line char-whitespace?)))
            (when (pair? words)
              (let-values (((type exts)
                            (if (exists (lambda (w) (memv #\= (string->list w))) words)
                                (values (nio-mime-solaris-field words "type=")
                                        (let ((e (nio-mime-solaris-field words "exts=")))
                                          (if e (nio-mime-split e (lambda (c) (char=? c #\,))) '())))
                                (values (car words) (cdr words)))))
                (when type
                  (for-each (lambda (ext)
                              (unless (hashtable-contains? h ext) (hashtable-set! h ext type)))
                            exts))))))
        (nio-mime-split text (lambda (c) (char=? c #\newline)))))
    h))
(define nio-mime-types-cache (make-hashtable string-hash string=?))
(define nio-mime-types-mutex (make-mutex))
(define (nio-mime-types path)
  ;; The file is read outside the lock, so a slow read holds up no other prober
  ;; and nothing blocks while preemption is refused. Two threads that both miss
  ;; read it twice; the first table stored is the one every later probe uses.
  (or (jolt-with-mutex nio-mime-types-mutex (hashtable-ref nio-mime-types-cache path #f))
      (let ((h (nio-mime-types-load path)))
        (jolt-with-mutex nio-mime-types-mutex
          (or (hashtable-ref nio-mime-types-cache path #f)
              (begin (hashtable-set! nio-mime-types-cache path h) h))))))
;; The extension starts after the FIRST dot and, unmatched, gives way to the
;; rest after the next: x.tar.gz tries "tar.gz", then "gz"; .bashrc is "bashrc".
(define (nio-mime-types-type path name)
  (let ((h (nio-mime-types path)))
    (let loop ((s name))
      (let ((dot (let find ((i 0))
                   (cond ((= i (string-length s)) #f)
                         ((char=? (string-ref s i) #\.) i)
                         (else (find (+ i 1)))))))
        (and dot (< dot (- (string-length s) 1))
             (let ((ext (substring s (+ dot 1) (string-length s))))
               (or (hashtable-ref h ext #f) (loop ext))))))))

;; The user's file is under user.home, as in the JDK, so HOME set to some other
;; directory does not move it and an unset HOME does not lose it. The JDK reads the
;; property as it was at startup (-Duser.home); System/setProperty is how a jolt
;; program says the same, so a set value counts.
(define (nio-mime-files)
  (let ((home (sys-get-property "user.home")))
    ;; Path.of("", ".mime.types") is in the working directory
    (cons (if (and (string? home) (fx>? (string-length home) 0)) (string-append home "/.mime.types") ".mime.types")
          (case (sa-os-family)
            ((macos windows) '())
            (else '("/etc/mime.types"))))))

;; AbstractFileTypeDetector.parse: type/subtype, lower-cased, each an RFC 2045
;; token; anything else is no answer at all (it does not fall through).
(define (nio-mime-token? s)
  (and (> (string-length s) 0)
       (for-all (lambda (c)
                  (and (char>? c #\space) (char<? c #\delete)
                       (not (memv c '(#\( #\) #\< #\> #\@ #\, #\; #\: #\\ #\" #\/ #\[ #\] #\? #\=)))))
                (string->list s))))
(define (nio-mime-parse t)
  (let ((slash (let loop ((i 0))
                 (cond ((= i (string-length t)) #f)
                       ((char=? (string-ref t i) #\/) i)
                       (else (loop (+ i 1))))))
        (semi (let loop ((i 0))
                (cond ((= i (string-length t)) (string-length t))
                      ((char=? (string-ref t i) #\;) i)
                      (else (loop (+ i 1)))))))
    (and slash (< slash semi)
         (let ((type (ascii-string-down (nio-string-trim (substring t 0 slash))))
               (sub (ascii-string-down (nio-string-trim (substring t (+ slash 1) semi)))))
           (and (nio-mime-token? type) (nio-mime-token? sub)
                (string-append type "/" sub))))))
(define (nio-string-trim s)
  (let* ((n (string-length s))
         (a (let loop ((i 0)) (if (and (< i n) (char-whitespace? (string-ref s i))) (loop (+ i 1)) i)))
         (b (let loop ((i n)) (if (and (> i a) (char-whitespace? (string-ref s (- i 1)))) (loop (- i 1)) i))))
    (substring s a b)))

(define (nio-probe-content-type-of-name name)
  (let ((raw (or (exists (lambda (f) (nio-mime-types-type f name)) (nio-mime-files))
                 (nio-file-name-map-type name))))
    (if raw (or (nio-mime-parse raw) jolt-nil) jolt-nil)))

(define (nio-files-probe-content-type p)
  (when (jolt-nil? p) (throw-jvm 'NullPointerException "'file' is null"))
  (let ((fname (npath-file-name (npath-string-of p))))
    (if (jolt-nil? fname)
        jolt-nil
        (nio-probe-content-type-of-name (npath-string-of fname)))))

;; URLConnection.guessContentTypeFromName: the JDK's table alone.
(define (nio-content-type-of name)
  (or (nio-file-name-map-type name) jolt-nil))

;; Two paths on different providers: Files.copy and move go through the source's
;; bytes and the target's writes (CopyMoveHelper.copyToForeignTarget), and isSameFile
;; is false. The source's attributes and bytes are read before a target is replaced,
;; and a move carries the times over as COPY_ATTRIBUTES does.
(define (nio-foreign-pair? a b)
  (and (nio-path? a) (nio-path? b)
       (not (eq? (nio-path-provider a) (nio-path-provider b)))))
(define nio-foreign-times '("lastModifiedTime" "lastAccessTime" "creationTime"))
(define (nio-copy-foreign src dst syms)
  (let* ((attrs (apply nio-files-call "readAttributes" src
                       "isDirectory,isSymbolicLink,lastModifiedTime,lastAccessTime,creationTime"
                       (if (memq 'nofollow-links syms) (list fvo-nofollow) '())))
         (dir? (jolt-truthy? (jolt-get attrs "isDirectory"))))
    (when (jolt-truthy? (jolt-get attrs "isSymbolicLink"))
      (throw-jvm 'IOException "Copying of symbolic links not supported"))
    (let ((bytes (if dir? #f (na-bv->bytearray (nio-path-bytes src)))))
      (when (nio-files-call "exists" dst fvo-nofollow)
        ;; a directory that is not empty stays, and is the file that already exists
        (unless (and (memq 'replace-existing syms) (nio-foreign-deletable? dst))
          (nio-already-exists (nio-shown dst)))
        (nio-files-call "delete" dst))
      (if dir?
          (nio-files-call "createDirectory" dst)
          (nio-files-call "write" dst bytes))
      (when (memq 'copy-attributes syms)
        (nio-or-delete! dst (lambda (dst) (nio-files-call "deleteIfExists" dst))
          (lambda ()
            (for-each (lambda (name) (nio-files-call "setAttribute" dst name (jolt-get attrs name)))
                      nio-foreign-times))))
      dst)))
(define (nio-foreign-deletable? path)
  (or (not (nio-files-call "isDirectory" path fvo-nofollow))
      (jolt-nil? (jolt-seq (nio-files-call "newDirectoryStream" path)))))
(define (nio-foreign-option-syms opts)
  (nio-copy-option-syms opts 'atomic-move
    (lambda (name) (string-append "'" name "' is not a recognized copy option"))))
(define (nio-files-copy src dst . opts)
  (if (nio-foreign-pair? src dst)
      (nio-copy-foreign src dst (nio-foreign-option-syms opts))
      (apply nio-files-provider-call "copy" src dst opts)))
(define (nio-files-move src dst . opts)
  (cond
    ((not (nio-foreign-pair? src dst)) (apply nio-files-provider-call "move" src dst opts))
    ((nio-opts-have? opts copt-sym 'atomic-move)
     ;; moving between providers is a copy and a delete, which is not atomic
     (nio-fs-throw "java.nio.file.AtomicMoveNotSupportedException" #f #f
                   "Atomic move between providers is not supported"))
    (else
     (nio-copy-foreign src dst (append '(nofollow-links copy-attributes) (nio-foreign-option-syms opts)))
     (nio-files-call "delete" src)
     dst)))
(define (nio-files-same-file a b)
  (if (nio-foreign-pair? a b) #f (nio-files-provider-call "isSameFile" a b)))

;; Files.write(path, lines, charset, options): the lines encoded with a reporting
;; coder, as writeString encodes, then the provider's write of the bytes.
(define (nio-files-write p data . args)
  (if (and (pair? args) (nio-charset-arg? (car args)) (not (jolt-array? data)))
      (let ((text (nio-lines-text data)))
        (apply (nio-files-dispatcher "write") p
               (na-bv->bytearray (charset-encode-report text (nio-charset-name args)))
               (cdr args)))
      (apply (nio-files-dispatcher "write") p data args)))
(define nio-files-shared
  (list (cons "write" nio-files-write)
        (cons "readString" nio-files-read-string)
        (cons "readAllLines" nio-files-read-all-lines)
        (cons "lines" nio-files-lines)
        (cons "newBufferedReader" nio-files-buffered-reader)
        (cons "newBufferedWriter" nio-files-buffered-writer)
        (cons "writeString" nio-files-write-string)
        (cons "mismatch" nio-files-mismatch)
        (cons "list" nio-files-list)
        (cons "walk" nio-files-walk)
        (cons "find" nio-files-find)
        (cons "probeContentType" nio-files-probe-content-type)
        (cons "copy" nio-files-copy)
        (cons "move" nio-files-move)
        (cons "isSameFile" nio-files-same-file)))

;; ---- Files: dispatch to the path's provider ---------------------------------------
;; Files.x(path, ...) asks the provider of its path argument, as the JDK's
;; provider(path) does; copy(InputStream, Path) has its path second.
(define (nio-args-provider name args)
  (cond ((null? args) default-nio-provider)
        ;; these two take a nil prefix there
        ((and (jolt-nil? (car args)) (member name '("createTempFile" "createTempDirectory")))
         default-nio-provider)
        ((or (nio-path? (car args)) (jolt-nil? (car args))) (nio-provider-of (car args)))
        ((and (pair? (cdr args)) (nio-path? (cadr args))) (nio-path-provider (cadr args)))
        (else default-nio-provider)))
(define (nio-provider-op provider name)
  (or (hashtable-ref (nio-provider-files provider) name #f)
      (lambda args
        (throw-jvm 'UnsupportedOperationException
                   (string-append "Files." name " is not supported by the "
                                  (nio-provider-name provider) " filesystem provider")))))
(define (nio-files-provider-call name . args)
  (apply (nio-provider-op (nio-args-provider name args) name) args))
(define (nio-files-dispatcher name)
  (let ((host-op (nio-provider-op default-nio-provider name)))
    (lambda args
      (let ((provider (nio-args-provider name args)))
        (if (eq? provider default-nio-provider)
            (apply host-op args)
            (apply (nio-provider-op provider name) args))))))
;; The Files statics as registered, by name: what the shared operations call.
(define nio-files-table (make-hashtable string-hash string=?))
(define (nio-files-call name . args) (apply (hashtable-ref nio-files-table name #f) args))

;; One-shot Files registration: the accumulated chunks (deduplicated, last wins)
;; are the host provider's Files table; each registered static dispatches on its
;; path's provider, and the shared operations stand over all of them.
(let ((host (nio-provider-files default-nio-provider)))
  (for-each (lambda (p) (hashtable-set! host (car p) (cdr p)))
            (apply append (reverse files-accum-chunks)))
  (vector-for-each (lambda (k) (hashtable-set! nio-files-table k (nio-files-dispatcher k)))
                   (hashtable-keys host))
  (for-each (lambda (p) (hashtable-set! nio-files-table (car p) (cdr p))) nio-files-shared)
  (let-values (((ks vs) (hashtable-entries nio-files-table)))
    (let ((live (vectors->alist ks vs)))
      (register-class-statics! "Files" live)
      (register-class-statics! "java.nio.file.Files" live))))
