;; A java.nio.file FileSystem over a zip or jar file on disk, the JDK's zipfs:
;; FileSystems/newFileSystem on the archive's Path or its "jar:file:...!/" URI,
;; Paths/get on such a URI once that filesystem is open. It reads and writes:
;; the entries are a table in memory, read from the archive's central directory
;; (zip-file.ss) as they are asked for, and a filesystem that changed writes the
;; whole archive again when it closes, to a temporary file it then renames over
;; the original, as ZipFileSystem.sync does.
;;
;; The model is the JDK's: an entry is a file, or a directory when the archive
;; has an entry for it ("p/"); a directory is also there while some entry is
;; under it, and gone with the last one, as zipfs's pseudo directories are. A
;; directory lists its children newest first, the order its index nodes link
;; them in.
;;
;; The embedded resource archive (embedded-archive.ss) is the other "jar"
;; filesystem; the "jar" scheme's URIs go to it when they name its sentinel
;; archive, and here otherwise.

;; ---- the filesystem's state ------------------------------------------------------
;; names have no leading "/": "" is the root, "a/b" an entry or directory.
(define-record-type zipfs
  (fields fp            ; the archive's host path, absolute
          key           ; the URI table's key, or #f when opened by Path
          read-only?    ; the process may not write to the archive
          mu
          (mutable open?)
          (mutable dirty?)
          entries       ; name -> zent
          children      ; directory name -> its children: child name -> stamp
          reader        ; the open archive its entries are read from, (read-at! . close!), or #f for a new one
          default-time  ; the archive's mtime at open: a pseudo directory's times
          (mutable stamp)) ; the last stamp handed out; a later one lists first
  (nongenerative jolt-zipfs-v4))
;; An entry. BYTES is its content once the program has written it; until then it is what
;; the archive has at DIRENT (zip-file.ss), #f for a new entry. DIRENT also stands for the
;; rest of what the archive says about the file, its comment, mode and extra field, which
;; stay with the entry when its content is written again and go with a copy of it.
(define-record-type zent
  (fields kind bytes dirent
          mtime         ; epoch millis, or #f for the archive's own
          mode          ; the Unix mode it was given, or #f for the archive's own
          stamp)        ; from the filesystem's: the archive is written in this order
  (nongenerative jolt-zent-v2))
(define (zent-millis ent)
  (or (zent-mtime ent) (zentry-time (zentry-of (zdirent->entry (zent-dirent ent))))))
(define (zent-unix-mode ent)
  (or (zent-mode ent) (let ((de (zent-dirent ent))) (and de (zdirent-mode de)))))
(define-jhost-tag-pred (zipfs-filesystem? t) (string=? t "zip-nio-filesystem"))
(define (zfs-of fs) (jhost-state fs))
(define (zpath-zfs path) (zfs-of (nio-path-filesystem path)))
(define zipfs-open-table (make-hashtable string-hash string=?))   ; key -> filesystem
(define zipfs-open-table-mu (make-mutex))
(define (zipfs-now) (let ((t (current-time 'time-utc)))
                      (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
(define (zipfs-ensure-open! z)
  (unless (zipfs-open? z) (zip-throw "java.nio.file.ClosedFileSystemException" jolt-nil)))
(define (zipfs-ensure-writable! z)
  (when (zipfs-read-only? z) (zip-throw "java.nio.file.ReadOnlyFileSystemException" jolt-nil)))

(define (zname-parent name)
  (let loop ((i (- (string-length name) 1)))
    (cond ((< i 0) "") ((char=? (string-ref name i) #\/) (substring name 0 i)) (else (loop (- i 1))))))
;; the path's entry name: normalized, absolute, without the leading "/"
(define (zpath-name path)
  (let ((s (npath-normalize-for #f (nio-path-str path))))
    (cond ((or (string=? s "") (string=? s "/")) "")
          ((char=? (string-ref s 0) #\/) (substring s 1 (string-length s)))
          (else s))))
(define (zname-shown name) (string-append "/" name))
;; What zipfs's exceptions call PATH: its absolute path. Its attribute readers and
;; directory streams give it as the caller spelled it.
(define (zpath-shown path) (zname-shown (zpath-name path)))

;; The name the filesystem has for the archive's entry RAW: its path from the root,
;; without the empty steps of "/a" or "a//b". An entry with a "." or ".." step is not
;; where its name says, and one such as "../x" is outside the directory an archive is
;; unpacked into: the archive does not open, as on the JDK.
(define (zfs-archive-name raw)
  (define end (let ((n (string-length raw))) (if (zname-directory? raw) (- n 1) n)))
  (define (step-kind start i)
    (case (- i start)
      ((0) 'empty)
      ((1) (and (char=? (string-ref raw start) #\.) 'dots))
      ((2) (and (char=? (string-ref raw start) #\.) (char=? (string-ref raw (+ start 1)) #\.) 'dots))
      (else #f)))
  (let loop ((i 0) (start 0) (dots? #f) (empty? #f))
    (if (and (< i end) (not (char=? (string-ref raw i) #\/)))
        (loop (+ i 1) start dots? empty?)
        (let* ((kind (step-kind start i)) (dots? (or dots? (eq? kind 'dots))) (empty? (or empty? (eq? kind 'empty))))
          (if (< i end)
              (loop (+ i 1) (+ i 1) dots? empty?)
              (let ((name (if empty? (zname-without-empty-steps raw) (substring raw 0 end))))
                (when dots?
                  (zip-zerror (string-append "ZIP file can't be opened as a file system because entry \""
                                             (zname-shown name) "\" has a '.' or '..' element in its name")))
                name))))))
(define (zname-directory? raw)
  (let ((n (string-length raw))) (and (> n 0) (char=? (string-ref raw (- n 1)) #\/))))
(define (zname-without-empty-steps raw)
  (let loop ((cs (string->list raw)) (acc '()))
    (cond ((null? cs)
           (list->string (reverse (if (and (pair? acc) (char=? (car acc) #\/)) (cdr acc) acc))))
          ((and (char=? (car cs) #\/) (or (null? acc) (char=? (car acc) #\/))) (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

;; A directory's children are a table of child name -> stamp, so adding,
;; moving and dropping one is constant time; listing sorts by stamp, newest
;; first, the order zipfs's index nodes link them in.
(define (zfs-kids z dir)
  (or (hashtable-ref (zipfs-children z) dir #f)
      (let ((t (make-hashtable string-hash string=?)))
        (hashtable-set! (zipfs-children z) dir t)
        t)))
(define (zfs-has-kids? z dir)
  (let ((t (hashtable-ref (zipfs-children z) dir #f))) (and t (> (hashtable-size t) 0))))
(define (zfs-kid-names z dir)
  (let ((t (hashtable-ref (zipfs-children z) dir #f)))
    (if (not t)
        '()
        (let-values (((names stamps) (hashtable-entries t)))
          (map car (list-sort (lambda (a b) (> (cdr a) (cdr b)))
                              (vector->list (vector-map cons names stamps))))))))
;; mu held: a name joins its parent's children, and the parent its own, up to the
;; root. A directory is in the children table, empty or not, for as long as it
;; is in its parent's.
(define (zfs-link! z name)
  (unless (string=? name "")
    (let* ((parent (zname-parent name)) (kids (zfs-kids z parent)))
      (unless (hashtable-contains? kids name)
        (hashtable-set! kids name (zfs-next-stamp! z))
        (zfs-link! z parent)))))
(define (zfs-next-stamp! z)
  (zipfs-stamp-set! z (+ 1 (zipfs-stamp z)))
  (zipfs-stamp z))
(define (zfs-drop-child! z name)
  (let ((t (hashtable-ref (zipfs-children z) (zname-parent name) #f)))
    (when t (hashtable-delete! t name))))
;; mu held: ZipFileSystem.update: the entry replaces any old one, whose place in the
;; archive it takes, and moves to the front of its parent's children, the way a new
;; one goes in
(define (zfs-enter! z name kind bytes dirent mtime mode)
  (let ((old (hashtable-ref (zipfs-entries z) name #f)))
    (hashtable-set! (zipfs-entries z) name
      (make-zent kind bytes dirent mtime mode (if old (zent-stamp old) (zfs-next-stamp! z)))))
  (zfs-drop-child! z name)
  (zfs-link! z name)
  (when (eq? kind 'directory)
    (zfs-kids z name)))
;; mu held: every change to an open filesystem is one of these two.
(define (zfs-changing! z)
  (zipfs-ensure-writable! z)
  (zipfs-dirty?-set! z #t))
(define (zfs-put! z name kind bytes dirent mtime mode)
  (zfs-changing! z)
  (zfs-enter! z name kind bytes dirent mtime mode))
;; the entry leaves the tree; a directory it was the last child of stays
;; until the archive is opened again, as zipfs's pseudo directories do
(define (zfs-remove! z name)
  (zfs-changing! z)
  (hashtable-delete! (zipfs-entries z) name)
  (zfs-drop-child! z name)
  (hashtable-delete! (zipfs-children z) name))
(define (zfs-kind z name)
  (cond ((string=? name "") 'directory)
        ((hashtable-ref (zipfs-entries z) name #f) => zent-kind)
        ((hashtable-contains? (zipfs-children z) name) 'directory)
        (else #f)))
;; An entry of the archive is read through the one reader the filesystem opened it
;; with, as zipfs reads through its channel: a file that has since replaced the
;; archive, or its deletion, leaves the entries as they were.
(define (zfs-raw-bytes z dirent)
  (zipdir-raw-bytes-via (car (zipfs-reader z)) dirent))
(define (zfs-bytes z ent)
  (or (zent-bytes ent)
      (let ((de (zent-dirent ent))) (zdirent-inflate de (zfs-raw-bytes z de)))))
(define (zfs-close-reader! z)
  (when (zipfs-reader z) ((cdr (zipfs-reader z)))))

;; ---- open, close -------------------------------------------------------------------
;; env is the Map argument, when there is one; a ClassLoader beside it is ignored
(define (zipfs-env-create? env)
  (exists (lambda (m)
            (let ((v (guard (e (#t jolt-nil)) (jolt-get m "create"))))
              (or (eq? v #t) (and (string? v) (string-ci=? v "true")))))
          env))
;; A new archive is on disk from its opening, as an end record and nothing else,
;; so a directory that is not there is reported here and not at close.
(define zipfs-empty-archive
  (let ((bv (make-bytevector 22 0)))
    (bytevector-copy! (bytevector 80 75 5 6) 0 bv 0 4)
    bv))
(define (zipfs-create-archive! fp)
  (nio-fs-call fp
    (lambda () (call-with-port (open-file-output-port fp) (lambda (out) (put-bytevector out zipfs-empty-archive))))
    fp))
(define (zipfs-make fp key create?)
  (let* ((new? (not (file-exists? fp)))
         (d (cond ((not new?) (zipfs-read-directory fp))
                  (create? (zipfs-create-archive! fp) #f)
                  (else (nio-no-such-file fp))))
         (names (if d (vector-map (lambda (ent) (zfs-archive-name (zdirent-name ent))) (zipdir-order d)) (vector)))
         (z (make-zipfs fp key (not (file-accessible? fp access-w-ok)) (make-mutex) #t #f
                        (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
                        (and d (let-values (((read-at! close!) (zipdir-file-reader fp))) (cons read-at! close!)))
                        (if new? (zipfs-now) (* 1000 (quotient (sa-file-mtime-ms fp) 1000))) 0)))
    (when d
      (vector-for-each
       (lambda (name ent)
         (unless (string=? name "")
           (zfs-enter! z name (if (zname-directory? (zdirent-name ent)) 'directory 'file) #f ent #f #f)))
       names (zipdir-order d)))
    (make-jhost "zip-nio-filesystem" z)))
(define (zipfs-read-directory fp)
  (cond ((not (file-regular? fp)) (throw-jvm 'UnsupportedOperationException jolt-nil))
        ((not (file-accessible? fp access-r-ok))
         (nio-fs-throw "java.nio.file.AccessDeniedException" fp))
        ;; zip-file.ss has a message of its own for this one, which is ZipFile's
        ((= 0 (file-stat-size fp)) (zip-zerror "zip END header not found"))
        (else (zipdir-read fp #f))))
(define (zipfs-host-path p) (jfile-abs (nfp p)))
;; newFileSystem(Path[, env]): its own filesystem every time, never in the URI
;; table. What is not a zip archive is the providers' "Provider not found", unless its
;; name says it is one: then it is told what is wrong with it.
(define (zipfs-new-from-path p . env)
  (define (not-found) (zip-throw "java.nio.file.ProviderNotFoundException" "Provider not found"))
  (unless (eq? (nio-path-filesystem p) default-nio-filesystem) (not-found))
  (let ((fp (zipfs-host-path p)))
    (jolt-catch-when (e ((or (zip-thrown? e "UnsupportedOperationException")
                             (and (zip-thrown? e "ZipException") (not (zipfs-archive-name? fp))))
                         (not-found)))
      (zipfs-make fp #f (zipfs-env-create? env)))))
(define (zipfs-archive-name? fp)
  (let ((n (string-length fp)))
    (and (>= n 4) (member (substring fp (- n 4) n) '(".zip" ".jar")) #t)))

;; "jar:<file uri>[!/entry]": the archive's host path, and the entry ("/" if none)
(define (zipfs-uri-parts uri)
  (let* ((s (jolt-str-piece uri))
         (spec (if (and (>= (string-length s) 4) (string-ci=? (substring s 0 4) "jar:"))
                   (substring s 4 (string-length s))
                   s))
         (bang (let find ((i 0))
                 (cond ((>= i (string-length spec)) #f)
                       ((char=? (string-ref spec i) #\!) i)
                       (else (find (+ i 1))))))
         (file-uri (if bang (substring spec 0 bang) spec)))
    (values (jfile-abs (uri->file-path (uri-ctor file-uri)))
            (if bang (embedded-percent-decode (substring spec (+ bang 1) (string-length spec))) "/"))))
(define (zipfs-new-from-uri uri . env)
  (if (embedded-file-system-key uri)
      (apply embedded-file-system-new uri env)
      (let-values (((fp entry) (zipfs-uri-parts uri)))
        (jolt-with-mutex zipfs-open-table-mu
          (when (hashtable-ref zipfs-open-table fp #f)
            (zip-throw "java.nio.file.FileSystemAlreadyExistsException" jolt-nil))
          (let ((fs (zipfs-make fp fp (zipfs-env-create? env))))
            (hashtable-set! zipfs-open-table fp fs)
            fs)))))
(define (zipfs-get-by-uri uri)
  (if (embedded-file-system-key uri)
      (embedded-file-system-get uri)
      (let-values (((fp entry) (zipfs-uri-parts uri)))
        (or (jolt-with-mutex zipfs-open-table-mu (hashtable-ref zipfs-open-table fp #f))
            (zip-throw "java.nio.file.FileSystemNotFoundException" jolt-nil)))))
(define (zipfs-uri->path uri)
  (if (embedded-file-system-key uri)
      (embedded-uri->path uri)
      (let-values (((fp entry) (zipfs-uri-parts uri)))
        (make-nio-path-on (zipfs-get-by-uri uri) entry))))

;; ZipFileSystem.sync: every entry to a temporary file beside the archive, which only
;; its owner can open and which is given the archive's own mode before it is moved over
;; it.
(define (zipfs-sync! z)
  (let* ((fp (zipfs-fp z))
         (mode (and (not (nio-windows?)) c-chmod (bitwise-and (get-mode fp) #o777)))
         (dir (let ((d (zname-parent fp))) (if (string=? d "") "/" d)))
         (tmp (nio-path-str (nio-files-create-temp (list (make-nio-path dir) "zipfstmp" jolt-nil) #f)))
         (out #f))
    (guard (e (#t (when out (guard (_ (#t #f)) (record-method-dispatch out "close" jolt-nil)))
                  (guard (_ (#t #f)) (delete-file tmp))
                  (raise e)))
      (set! out (host-new "ZipOutputStream"
                          (host-new "BufferedOutputStream" (host-new "FileOutputStream" tmp))))
      (for-each (lambda (name) (zfs-write-entry! z out name (hashtable-ref (zipfs-entries z) name #f)))
                (zfs-write-order z))
      (record-method-dispatch out "close" jolt-nil)
      ;; Windows does not replace a file that is open
      (zfs-close-reader! z)
      (when mode (c-chmod tmp mode))
      ;; replacing the archive in one step: rename(2), or MoveFileExW on Windows,
      ;; where Chez's rename-file refuses a target that exists
      (nio-atomic-move! tmp fp tmp fp))))
;; The names in the order they were made, but a jar's manifest first, where
;; JarInputStream looks for it.
(define zfs-manifest "META-INF/MANIFEST.MF")
(define (zfs-write-order z)
  (let-values (((names ents) (hashtable-entries (zipfs-entries z))))
    (map car (list-sort (lambda (a b) (< (cdr a) (cdr b)))
                        (vector->list
                          (vector-map (lambda (name ent)
                                        (cons name (if (string=? name zfs-manifest) 0 (zent-stamp ent))))
                                      names ents))))))
;; An entry nobody rewrote is copied as the archive holds it, its compressed bytes under
;; its own method, sizes and CRC, as the JDK's zipfs copies it: no inflate and deflate per
;; entry, and a STORED one (an EPUB's or ODF's mimetype must be) stays STORED.
(define (zfs-write-entry! z out name ent)
  (let* ((de (zent-dirent ent)) (bytes (zent-bytes ent))
         (dir? (eq? (zent-kind ent) 'directory))
         (e (if de (zdirent->entry de) (make-zip-entry-named name)))
         (ze (zentry-of e))
         (sizes! (lambda (method size crc)
                   (zentry-method-set! ze method)
                   (zentry-size-set! ze size)
                   (zentry-csize-set! ze size)
                   (zentry-crc-set! ze crc))))
    (zentry-name-set! ze (if dir? (string-append name "/") name))
    (zentry-mode-set! ze (zent-unix-mode ent))
    (when (zent-mtime ent)
      (record-method-dispatch e "setLastModifiedTime" (list->cseq (list (make-file-time (zent-mtime ent))))))
    (cond (bytes
           (sizes! zip-deflated -1 -1)
           (record-method-dispatch out "putNextEntry" (list->cseq (list e)))
           (record-method-dispatch out "write" (list->cseq (list (na-bv->bytearray bytes))))
           (record-method-dispatch out "closeEntry" jolt-nil))
          (de (zipout-put-raw-entry! out (zout-of out) e (zfs-raw-bytes z de)))
          (else
           (sizes! zip-stored 0 0)
           (zipout-put-raw-entry! out (zout-of out) e (make-bytevector 0))))))
;; The filesystem is closed and out of the URI table whatever happens next. An
;; archive deleted while it was open is a NoSuchFileException, changed or not, and
;; is not written anew.
(define (zipfs-close fs)
  (let ((z (zfs-of fs)))
    (when (jolt-with-mutex (zipfs-mu z)
            (and (zipfs-open? z) (begin (zipfs-open?-set! z #f) #t)))
      (when (zipfs-key z)
        (jolt-with-mutex zipfs-open-table-mu
          (when (eq? fs (hashtable-ref zipfs-open-table (zipfs-key z) #f))
            (hashtable-delete! zipfs-open-table (zipfs-key z)))))
      (dynamic-wind
        jolt-finally-in
        (lambda ()
          (unless (file-exists? (zipfs-fp z)) (nio-no-such-file (zipfs-fp z)))
          (when (zipfs-dirty? z) (zipfs-sync! z)))
        (lambda () (zfs-close-reader! z)))))
  jolt-nil)

;; ---- reading -----------------------------------------------------------------------
;; Each op takes the filesystem's mutex for its own look at the table, and refuses
;; a closed filesystem first, as zipfs's ensureOpen does.
(define-syntax with-zfs
  (syntax-rules ()
    ((_ (z path) body ...)
     (let ((z (zpath-zfs path)))
       (jolt-with-mutex (zipfs-mu z) (zipfs-ensure-open! z) body ...)))))
;; The same around a call that changes the archive.
(define-syntax with-zfs-write
  (syntax-rules ()
    ((_ (z path) body ...)
     (with-zfs (z path) (zipfs-ensure-writable! z) body ...))))
(define (zpath-kind path) (with-zfs (z path) (zfs-kind z (zpath-name path))))
(define (zpath-require path)
  (or (zpath-kind path) (nio-no-such-file (nio-path-str path))))
;; isSameFile, toRealPath and checkAccess call the archive missing when the entry is.
(define (zpath-check-access path)
  (or (zpath-kind path) (nio-no-such-file (zipfs-fp (zpath-zfs path)))))
;; The content, for a stream. A read of the whole file goes by a channel on the JDK, which
;; says of a directory that there is no such file.
(define (zpath-bytes path)
  (if (eq? (zpath-kind path) 'directory)
      (nio-fs-detail (zpath-shown path) "is a directory")
      (zpath-all-bytes path)))
(define (zpath-all-bytes path)
  (with-zfs (z path)
    (let ((name (zpath-name path)))
      (if (eq? (zfs-kind z name) 'file)
          (zfs-bytes z (hashtable-ref (zipfs-entries z) name #f))
          (nio-no-such-file (zname-shown name))))))
(define (zpath-children path)
  (with-zfs (z path)
    (let ((name (zpath-name path)))
      (unless (eq? (zfs-kind z name) 'directory)
        (nio-fs-throw "java.nio.file.NotDirectoryException" (nio-path-str path)))
      (let* ((raw (npath-normalize-for #f (nio-path-str path)))
             (base (cond ((string=? raw "") "") ((string=? raw "/") "/") (else (string-append raw "/")))))
        (map (lambda (child)
               (let ((leaf (substring child (if (string=? name "") 0 (+ 1 (string-length name)))
                                      (string-length child))))
                 (npath-like path (string-append base leaf))))
             (zfs-kid-names z name))))))
(define (zpath-attribute path attr)
  (with-zfs (z path)
    (let* ((name (zpath-name path)) (kind (zfs-kind z name))
           (ent (hashtable-ref (zipfs-entries z) name #f)))
      (unless kind (nio-no-such-file (nio-path-str path)))
      (cond ((member attr '("lastModifiedTime" "lastAccessTime" "creationTime"))
             (make-file-time (if ent (zent-millis ent) (zipfs-default-time z))))
            ((string=? attr "size") (if (and ent (eq? kind 'file))
                                        (if (zent-bytes ent)
                                            (bytevector-length (zent-bytes ent))
                                            (zdirent-size (zent-dirent ent)))
                                        0))
            ((string=? attr "isDirectory") (eq? kind 'directory))
            ((string=? attr "isRegularFile") (eq? kind 'file))
            ((member attr '("isSymbolicLink" "isOther")) #f)
            (else jolt-nil)))))
(define (make-zip-basic-attrs path)
  (zpath-require path)
  (make-jhost "zip-basic-attrs" path))
(register-host-methods! "zip-basic-attrs"
  (map (lambda (name) (cons name (lambda (self) (zpath-attribute (jhost-state self) name))))
       '("isDirectory" "isRegularFile" "isSymbolicLink" "isOther" "size"
         "lastModifiedTime" "lastAccessTime" "creationTime" "fileKey")))
(hashtable-set! jhost-tag->fqn "zip-basic-attrs" "jdk.nio.zipfs.ZipFileAttributes")
(jch-register-supers! "jdk.nio.zipfs.ZipFileAttributes" '("java.nio.file.attribute.BasicFileAttributes"))
;; The basic and zip views, ZipFileAttributeView's: every name it knows, the zip
;; ones answering nil through the basic view; a name it does not know is
;; left out, not refused.
(define zfs-attr-ids
  '("size" "creationTime" "lastAccessTime" "lastModifiedTime" "isDirectory" "isRegularFile"
    "isSymbolicLink" "isOther" "fileKey" "compressedSize" "crc" "method" "owner" "group" "permissions"))
(define (zfs-view-split what)
  (let* ((text (npath-string-of what))
         (colon (let find ((i 0))
                  (cond ((>= i (string-length text)) #f)
                        ((char=? (string-ref text i) #\:) i)
                        (else (find (+ i 1))))))
         (view (if colon (substring text 0 colon) "basic"))
         (names (if colon (substring text (+ colon 1) (string-length text)) text)))
    (unless (member view '("basic" "zip"))
      (throw-jvm 'UnsupportedOperationException (string-append "view <" view "> is not supported")))
    (values (string=? view "zip") names)))
;; the deflated length, as ZipOutputStream will write it at the default level
(define (zfs-compressed-size bv)
  (let ((d (host-new "Deflater" -1 #t))
        (buf (make-jolt-array (make-bytevector 65536) 'byte)))
    (record-method-dispatch d "setInput" (list->cseq (list (na-bv->bytearray bv))))
    (record-method-dispatch d "finish" jolt-nil)
    (let loop ((n 0))
      (if (jolt-truthy? (record-method-dispatch d "finished" jolt-nil))
          (begin (record-method-dispatch d "end" jolt-nil) n)
          (loop (+ n (jnum->exact (record-method-dispatch d "deflate" (list->cseq (list buf))))))))))
(define (zpath-zip-attribute path id zip?)
  (if (member id '("compressedSize" "crc" "method"))
      (if (not zip?)
           jolt-nil
           (with-zfs (z path)
             (let* ((name (zpath-name path)) (ent (hashtable-ref (zipfs-entries z) name #f)))
               (unless (zfs-kind z name) (nio-no-such-file (nio-path-str path)))
               (cond ((or (not ent) (eq? (zent-kind ent) 'directory)) 0)
                     ((not (zent-bytes ent))
                      (let ((de (zent-dirent ent)))
                        (cond ((string=? id "compressedSize") (zdirent-csize de))
                              ((string=? id "crc") (zdirent-crc de))
                              (else (zdirent-method de)))))
                     ((string=? id "compressedSize") (zfs-compressed-size (zent-bytes ent)))
                     ((string=? id "crc") (zlib-crc32 0 (zent-bytes ent) 0 (bytevector-length (zent-bytes ent))))
                     (else 8)))))
      (cond ((and zip? (string=? id "permissions")) (zpath-permissions path))
            ((member id '("owner" "group" "permissions")) jolt-nil)
            (else (zpath-attribute path id)))))
;; null for an entry the archive has no mode for
(define (zpath-permissions path)
  (with-zfs (z path)
    (let* ((ent (hashtable-ref (zipfs-entries z) (zpath-name path) #f))
           (mode (and ent (zent-unix-mode ent))))
      (if mode (nio-mode->perm-set mode) jolt-nil))))
(define (zpath-read-attributes path what . opts)
  (if (jclass? what)
      (if (member (jclass-name what) '("java.nio.file.attribute.BasicFileAttributes" "jdk.nio.zipfs.ZipFileAttributes"))
          (make-zip-basic-attrs path)
          (throw-jvm 'UnsupportedOperationException
                     (string-append "Attributes of type " (jclass-name what) " not supported")))
      (let-values (((zip? names) (zfs-view-split what)))
        (zpath-require path)
        (fold-left (lambda (m id)
                     (if (member id zfs-attr-ids)
                         (jolt-assoc m id (zpath-zip-attribute path id zip?))
                         m))
                   empty-pmap
                   (if (string=? names "*") zfs-attr-ids (nio-split-commas names))))))
(define (zpath-get-attribute path what . opts)
  (zpath-require path)
  (let-values (((zip? name) (zfs-view-split what)))
    (if (member name zfs-attr-ids)
        (zpath-zip-attribute path name zip?)
        jolt-nil)))
(define (zpath-set-mtime! path ms)
  (zpath-re-enter! path (lambda (ent) (values ms (zent-mode ent)))))
(define (zpath-set-permissions! path perms)
  (zpath-re-enter! path
    (lambda (ent)
      (values (zent-mtime ent)
              (bitwise-ior (bitwise-and (or (zent-unix-mode ent) 0) #xf000) (posix-set->mode perms))))))
;; The entry at PATH with the time and mode that WITH gives for it. A directory only
;; implied by the entries under it has neither.
(define (zpath-re-enter! path with)
  (with-zfs-write (z path)
    (let* ((name (zpath-name path)) (ent (hashtable-ref (zipfs-entries z) name #f)))
      (unless ent (nio-no-such-file (zname-shown name)))
      (let-values (((mtime mode) (with ent)))
        (zfs-put! z name (zent-kind ent) (zent-bytes ent) (zent-dirent ent) mtime mode)))))
(define (zpath-set-attribute path what value . opts)
  (let-values (((zip? name) (zfs-view-split what)))
    (unless (member name zfs-attr-ids)
      (throw-jvm 'UnsupportedOperationException (string-append "'" name "' is unknown or read-only attribute")))
    (cond ((string=? name "lastModifiedTime")
           (zpath-set-mtime! path (record-method-dispatch value "toMillis" jolt-nil)))
          ((string=? name "permissions") (zpath-set-permissions! path value))
          (else (zpath-require path)))
    path))

;; ---- writing -----------------------------------------------------------------------
(define (zfs-check-writable-parent! z path name)
  (let ((parent (zname-parent name)))
    (unless (eq? (zfs-kind z parent) 'directory)
      (nio-no-such-file (zname-shown parent)))))
;; mu held: NAME's content is BV from now on. An entry that was there keeps its time,
;; mode and comment, as on the JDK; MODE is a new one's, #f for none.
(define (zfs-store! z name bv mode)
  (let ((old (hashtable-ref (zipfs-entries z) name #f)))
    (if old
        (zfs-put! z name 'file bv (zent-dirent old) (zent-mtime old) (zent-mode old))
        (zfs-put! z name 'file bv #f (zipfs-now) mode))))
(define (zfs-put-directory! z name mode) (zfs-put! z name 'directory #f #f (zipfs-now) mode))
;; The open options a write honours, as zipfs's newOutputStream checks them: the
;; bytes to start from (#f for none), after creating or refusing as asked.
(define (zfs-open-for-write! z path syms)
  (let* ((name (zpath-name path)) (kind (zfs-kind z name)) (shown (zname-shown name)))
    (when (memq 'read syms) (throw-jvm 'IllegalArgumentException "READ not allowed"))
    (when (and (memq 'append syms) (memq 'truncate-existing syms))
      (throw-jvm 'IllegalArgumentException "APPEND + TRUNCATE_EXISTING not allowed"))
    (cond ((and kind (or (eq? kind 'directory) (memq 'create-new syms))) (nio-already-exists shown))
          ((and (not kind) (not (memq 'create syms)) (not (memq 'create-new syms)))
           (nio-no-such-file shown))
          ((not kind) (zfs-check-writable-parent! z path name) #f)
          ((memq 'append syms) (zfs-bytes z (hashtable-ref (zipfs-entries z) name #f)))
          (else #f))))
(define (zfs-write-syms opts)
  (let ((syms (filter symbol? (map oopt-sym (npath-spread-args opts)))))
    (if (null? syms) '(create truncate-existing write) syms)))
(define (zpath-input-stream path . opts)
  (for-each (lambda (opt)
              (unless (eq? (oopt-sym opt) 'read)
                (throw-jvm 'UnsupportedOperationException (string-append "'" (jolt-str-piece opt) "' not allowed"))))
            (npath-spread-args opts))
  (make-in-stream (open-bytevector-input-port (zpath-bytes path))))
;; An OutputStream whose bytes become the entry when it closes.
(define (zpath-output-stream path . opts)
  (let ((syms (zfs-write-syms opts)) (z (zpath-zfs path)) (name (zpath-name path)))
    (let ((start (with-zfs-write (z path) (zfs-open-for-write! z path syms))))
      (let-values (((acc extract) (open-bytevector-output-port)))
        (when start (put-bytevector acc start))
        (let ((closed? #f))
          (make-out-stream
           (make-custom-binary-output-port
            (nio-path-str path)
            (lambda (bv s n) (put-bytevector acc bv s n) n)
            #f #f
            (lambda ()
              (unless closed?
                (set! closed? #t)
                (let ((bv (extract)))
                  (zipfs-ensure-open! z)
                  (jolt-with-mutex (zipfs-mu z) (zfs-store! z name bv #f))))))))))))
(define (zpath-write path data . rest)
  (let* ((lines? (not (jolt-array? data)))
         (opts (if lines? (nio-after-charset rest) rest))
         (bv (if lines?
                 (let ((sep (if (nio-windows?) "\r\n" "\n")))
                   (charset-encode-report
                    (strings-append (map (lambda (l) (string-append (jolt-str-piece l) sep))
                                              (seq->list data)))
                    (nio-charset-name rest)))
                 (na-bytearray->bv data)))
         (syms (zfs-write-syms opts)))
    (with-zfs-write (z path)
      (let ((start (zfs-open-for-write! z path syms)))
        (zfs-store! z (zpath-name path)
                    (if start (let ((b (make-bytevector (+ (bytevector-length start) (bytevector-length bv)))))
                                (bytevector-copy! start 0 b 0 (bytevector-length start))
                                (bytevector-copy! bv 0 b (bytevector-length start) (bytevector-length bv))
                                b)
                        bv)
                    #f)))
    path))
(define (zpath-create-directory path . attrs)
  (with-zfs-write (z path)
    (let ((name (zpath-name path)))
      (when (zfs-kind z name) (nio-already-exists (zname-shown name)))
      (zfs-check-writable-parent! z path name)
      (zfs-put-directory! z name (nio-attrs-mode attrs #f))))
  path)
(define (zpath-create-directories path . attrs)
  (with-zfs-write (z path)
    (let loop ((name (zpath-name path)))
      (let ((kind (zfs-kind z name)))
        (cond ((eq? kind 'directory) #t)
              (kind (nio-already-exists (zname-shown name)))
              (else (loop (zname-parent name))
                    (zfs-put-directory! z name (nio-attrs-mode attrs #f)))))))
  path)
(define (zpath-create-file path . attrs)
  (with-zfs-write (z path)
    (let ((name (zpath-name path)))
      (when (zfs-kind z name) (nio-already-exists (zname-shown name)))
      (zfs-check-writable-parent! z path name)
      (zfs-store! z name (make-bytevector 0) (nio-attrs-mode attrs #f))))
  path)
;; mu held
(define (zfs-delete! z path)
  (let* ((name (zpath-name path)) (kind (zfs-kind z name)))
    (cond ((not kind) (nio-no-such-file (zname-shown name)))
          ((zfs-has-kids? z name)
           (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" (zname-shown name)))
          (else (zfs-remove! z name)))))
(define (zpath-delete path) (with-zfs-write (z path) (zfs-delete! z path)) jolt-nil)
(define (zpath-delete-if-exists path)
  (with-zfs-write (z path)
    (and (zfs-kind z (zpath-name path)) (begin (zfs-delete! z path) #t))))
;; copy(Path, Path), copy(InputStream, Path), copy(Path, OutputStream), within a
;; zip filesystem or between two of them.
(define (zpath-copy src dst . opts)
  (cond
    ((not (nio-path? dst))
     (let ((bytes (zpath-bytes src)))
       (record-method-dispatch dst "write" (list->cseq (list (na-bv->bytearray bytes))))
       (bytevector-length bytes)))
    ((not (nio-path? src))
     (zipfs-ensure-writable! (zpath-zfs dst))
     (let ((bv (na-bytearray->bv (record-method-dispatch src "readAllBytes" jolt-nil))))
       (zfs-copy-in! dst opts (lambda (z name) (zfs-store! z name bv #f)))
       (bytevector-length bv)))
    (else (zfs-copy-path! src dst opts #f) dst)))
;; ENTER! puts the new entry in, once the way is clear for it.
(define (zfs-copy-in! dst opts enter!)
  (with-zfs-write (z dst)
    (let* ((name (zpath-name dst)) (kind (zfs-kind z name)))
      (when kind
        (unless (nio-opts-have? opts copt-sym 'replace-existing) (nio-already-exists (zname-shown name)))
        (zfs-delete! z dst))
      (zfs-check-writable-parent! z dst name)
      (enter! z name))))
(define (zfs-copy-path! src dst opts move?)
  (zipfs-ensure-writable! (zpath-zfs dst))
  (let* ((kind (or (zpath-kind src) (nio-no-such-file (zpath-shown src))))
         (same-fs? (eq? (nio-path-filesystem src) (nio-path-filesystem dst))))
    (unless (and same-fs? (string=? (zpath-name src) (zpath-name dst)))
      (when (and move? (eq? kind 'directory)
                 (with-zfs (z src) (zfs-has-kids? z (zpath-name src))))
        (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" (zpath-shown src)))
      (zfs-copy-in! dst opts
        (cond ((eq? kind 'directory) (lambda (z name) (zfs-put-directory! z name #f)))
              (same-fs? (zfs-copy-of src opts))
              (else (let ((bv (zpath-bytes src))) (lambda (z name) (zfs-store! z name bv #f))))))
      (when move? (zpath-delete src)))))
;; A copy within one archive has all the first entry has, but its time: that is now,
;; unless COPY_ATTRIBUTES asks for it too.
(define (zfs-copy-of src opts)
  (let ((ent (with-zfs (z src) (hashtable-ref (zipfs-entries z) (zpath-name src) #f))))
    (lambda (z name)
      (zfs-put! z name 'file (zent-bytes ent) (zent-dirent ent)
                (if (nio-opts-have? opts copt-sym 'copy-attributes) (zent-mtime ent) (zipfs-now))
                (zent-mode ent)))))
(define (zpath-move src dst . opts)
  (if (nio-path? src) (zfs-copy-path! src dst opts #t) (apply zpath-copy src dst opts))
  dst)

;; ---- byte channels -------------------------------------------------------------------
;; #(bytes size position open? store! mutex), the JDK's ByteArrayChannel. One that writes has
;; bytes of its own, none at first unless it appends, and can read them back; STORE! makes
;; them the entry's when it closes, and is #f for one that only reads.
(define (zch-bytes st) (vector-ref st 0))
(define (zch-size st) (vector-ref st 1))
(define (zch-position st) (vector-ref st 2))
(define-syntax with-open-zch
  (syntax-rules ()
    ((_ (st c) body ...)
     (let ((st (jhost-state c)))
       (jolt-with-mutex (vector-ref st 5)
         (unless (vector-ref st 3) (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
         body ...)))))
(define (zch-check-writable! c)
  (unless (vector-ref (jhost-state c) 4) (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil)))
(define (zch-grow! st need)
  (let ((bv (zch-bytes st)))
    (when (> need (bytevector-length bv))
      (let ((nb (make-bytevector (max need (* 2 (bytevector-length bv))) 0)))
        (bytevector-copy! bv 0 nb 0 (zch-size st))
        (vector-set! st 0 nb)))))
;; zipfs's checkOptions
(define (zfs-open-option o)
  (cond ((oopt-sym o))
        ((jolt-nil? o) (throw-jvm 'NullPointerException jolt-nil))
        (else (throw-jvm 'IllegalArgumentException jolt-nil))))
(define (zpath-byte-channel path . opts)
  (let-values (((options attrs) (fc-split-args opts)))
    (let ((syms (map zfs-open-option options)))
      (if (or (memq 'write syms) (memq 'append syms))
          (let ((start (with-zfs-write (z path) (zfs-open-for-write! z path (remq 'read syms)))))
            (zfs-make-channel (if start (bytevector-copy start) (make-bytevector 0))
                              (and start (bytevector-length start))
                              (lambda (bv)
                                (with-zfs (z path)
                                  (zfs-store! z (zpath-name path) bv (nio-attrs-mode attrs #f))))))
          (zfs-make-channel (zpath-all-bytes path) #f #f)))))
(define (zfs-make-channel bytes position store!)
  (make-jhost "zip-byte-channel"
              (vector bytes (bytevector-length bytes) (or position 0) #t store! (make-mutex))))
(register-host-methods! "zip-byte-channel"
  (list
   (cons "read" (lambda (c buffer)
                  (with-open-zch (st c)
                    (let* ((pos (zch-position st)) (n (min (- (zch-size st) pos) (nb-remaining buffer))))
                      (if (= pos (zch-size st))
                          -1
                          (let ((slice (make-bytevector n)))
                            (bytevector-copy! (zch-bytes st) pos slice 0 n)
                            (nb-put buffer (na-byte-array slice) 0 n)
                            (vector-set! st 2 (+ pos n))
                            n))))))
   (cons "write" (lambda (c buffer)
                   (zch-check-writable! c)
                   (with-open-zch (st c)
                     (let* ((n (nb-remaining buffer)) (pos (zch-position st))
                            (arr (make-jolt-array (make-bytevector n) 'byte)))
                       (nb-get buffer arr 0 n)
                       (zch-grow! st (+ pos n))
                       (bytevector-copy! (na-bytearray->bv arr) 0 (zch-bytes st) pos n)
                       (vector-set! st 1 (max (zch-size st) (+ pos n)))
                       (vector-set! st 2 (+ pos n))
                       n))))
   ;; a position past the end is the end
   (cons "position" (case-lambda
                      ((c) (with-open-zch (st c) (zch-position st)))
                      ((c p) (with-open-zch (st c)
                               (let ((p (jnum->exact p)))
                                 (unless (<= 0 p 2147483646)
                                   (throw-jvm 'IllegalArgumentException
                                              (string-append "Illegal position " (number->string p))))
                                 (vector-set! st 2 (min p (zch-size st)))))
                             c)))
   (cons "size" (lambda (c) (with-open-zch (st c) (zch-size st))))
   (cons "truncate" (lambda (c size)
                      (zch-check-writable! c)
                      (with-open-zch (st c) (throw-jvm 'UnsupportedOperationException jolt-nil))))
   (cons "isOpen" (lambda (c) (vector-ref (jhost-state c) 3)))
   (cons "close" (lambda (c)
                   (let* ((st (jhost-state c))
                          (written (jolt-with-mutex (vector-ref st 5)
                                     (and (vector-ref st 3)
                                          (begin (vector-set! st 3 #f)
                                                 (and (vector-ref st 4)
                                                      (bytevector-head (zch-bytes st) (zch-size st))))))))
                     (when written ((vector-ref st 4) written)))
                   jolt-nil))))
(define (bytevector-head bv n)
  (let ((b (make-bytevector n))) (bytevector-copy! bv 0 b 0 n) b))
(hashtable-set! jhost-tag->fqn "zip-byte-channel" "java.nio.channels.SeekableByteChannel")

;; ---- the provider ---------------------------------------------------------------------
(define (zipfs-file-store fs) (make-jhost "zip-file-store" fs))
(register-host-methods! "zip-file-store"
  (list (cons "name" (lambda (s) (zipfs-fp (zfs-of (jhost-state s)))))
        (cons "type" (lambda (s) "zipfs"))
        (cons "isReadOnly" (lambda (s) (zipfs-read-only? (zfs-of (jhost-state s)))))
        (cons "supportsFileAttributeView" (lambda (s view) (and (member (nio-view-name view) '("basic" "zip")) #t)))
        (cons "getTotalSpace" (lambda (s) 0))
        (cons "getUsableSpace" (lambda (s) 0))
        (cons "getUnallocatedSpace" (lambda (s) 0))))
(hashtable-set! jhost-tag->fqn "zip-file-store" "jdk.nio.zipfs.ZipFileStore")
(jch-register-supers! "jdk.nio.zipfs.ZipFileStore" '("java.nio.file.FileStore"))
(define (zpath-same-file? a b)
  (and (nio-path? b)
       (eq? (nio-path-filesystem a) (nio-path-filesystem b))
       (or (string=? (zpath-name a) (zpath-name b))
           (begin (zpath-check-access a) (zpath-check-access b) #f))))
(define zipfs-files-ops
  (list
   (cons "exists" (lambda (path . opts) (and (zpath-kind path) #t)))
   (cons "notExists" (lambda (path . opts) (not (zpath-kind path))))
   (cons "isDirectory" (lambda (path . opts) (eq? (zpath-kind path) 'directory)))
   (cons "isRegularFile" (lambda (path . opts) (eq? (zpath-kind path) 'file)))
   (cons "isSymbolicLink" (lambda (path) #f))
   (cons "isReadable" (lambda (path) (and (zpath-kind path) #t)))
   (cons "isWritable" (lambda (path) (and (zpath-kind path) (not (zipfs-read-only? (zpath-zfs path))))))
   (cons "isExecutable" (lambda (path) #f))
   (cons "isHidden" (lambda (path) #f))
   (cons "size" (lambda (path) (zpath-require path) (zpath-attribute path "size")))
   (cons "readAllBytes" (lambda (path) (na-bv->bytearray (zpath-all-bytes path))))
   (cons "newInputStream" zpath-input-stream)
   (cons "newOutputStream" zpath-output-stream)
   (cons "write" zpath-write)
   (cons "newByteChannel" zpath-byte-channel)
   (cons "newDirectoryStream" (lambda (path . filter-arg)
                                (let ((keep? (nio-child-filter #f filter-arg)))
                                  (make-dir-stream (filter keep? (zpath-children path))))))
   (cons "readAttributes" zpath-read-attributes)
   (cons "getAttribute" zpath-get-attribute)
   (cons "setAttribute" zpath-set-attribute)
   (cons "getLastModifiedTime" (lambda (path . opts) (zpath-attribute path "lastModifiedTime")))
   (cons "setLastModifiedTime" (lambda (path ft) (zpath-set-mtime! path (record-method-dispatch ft "toMillis" jolt-nil)) path))
   (cons "createDirectory" zpath-create-directory)
   (cons "createDirectories" zpath-create-directories)
   (cons "createFile" zpath-create-file)
   (cons "delete" zpath-delete)
   (cons "deleteIfExists" zpath-delete-if-exists)
   (cons "copy" zpath-copy)
   (cons "move" zpath-move)
   (cons "isSameFile" zpath-same-file?)
   (cons "getFileStore" (lambda (path) (zpath-require path) (zipfs-file-store (nio-path-filesystem path))))
   (cons "walkFileTree" (lambda (start . args)
                          (nio-walk-tree start args zpath-require zpath-children make-zip-basic-attrs)))))
(define zip-nio-provider
  (make-nio-provider
   "jar"
   (lambda () #f)
   (lambda (s) s)
   (nio-alist->table zipfs-files-ops)
   (nio-alist->table
    (list
     (cons "toAbsolutePath" (lambda (path) (npath-like path (zname-shown (zpath-name path)))))
     (cons "toRealPath" (lambda (path . opts) (zpath-check-access path) (npath-like path (zpath-shown path))))
     (cons "toFile" (lambda (path) (throw-jvm 'UnsupportedOperationException jolt-nil)))
     (cons "toUri" (lambda (path)
                     (let ((z (zpath-zfs path)))
                       (uri-ctor (string-append "jar:"
                                                (jolt-str-piece (nio-path->uri (nio-windows?) (zipfs-fp z)))
                                                "!" (embedded-uri-encode (zname-shown (zpath-name path))))))))
     (cons "register" (lambda (path . args) (throw-jvm 'UnsupportedOperationException jolt-nil)))))
   zipfs-uri->path
   zipfs-new-from-uri
   zipfs-get-by-uri
   zpath-all-bytes))
(register-nio-provider! "zip-nio-filesystem" zip-nio-provider)
(set! nio-new-file-system-from-path zipfs-new-from-path)

(register-host-methods! "zip-file-system-provider"
  (append
   (list (cons "getScheme" (lambda (self) "jar"))
         (cons "newFileSystem" (lambda (self first . env)
                                 (if (nio-path? first)
                                     (apply zipfs-new-from-path first env)
                                     (apply zipfs-new-from-uri first env))))
         (cons "getFileSystem" (lambda (self uri) (zipfs-get-by-uri uri)))
         (cons "getPath" (lambda (self uri) (zipfs-uri->path uri)))
         (cons "checkAccess" (lambda (self path . modes) (zpath-check-access path) jolt-nil)))
   (map (lambda (op) (cons op (lambda (self . args) (apply nio-files-call op args))))
        '("newInputStream" "newOutputStream" "newByteChannel" "newDirectoryStream" "createDirectory"
          "delete" "deleteIfExists" "copy" "move" "isSameFile" "isHidden" "getFileStore"
          "readAttributes" "setAttribute"))))
(hashtable-set! jhost-tag->fqn "zip-file-system-provider" "jdk.nio.zipfs.ZipFileSystemProvider")
(jch-register-supers! "jdk.nio.zipfs.ZipFileSystemProvider" '("java.nio.file.spi.FileSystemProvider"))
(hashtable-set! jhost-tag->fqn "zip-nio-filesystem" "jdk.nio.zipfs.ZipFileSystem")
(jch-register-supers! "jdk.nio.zipfs.ZipFileSystem" '("java.nio.file.FileSystem"))
;; One provider for every zip filesystem, as FileSystemProvider.installedProviders
;; holds one ZipFileSystemProvider.
(define zip-file-system-provider (make-jhost "zip-file-system-provider" #f))
(register-host-methods! "zip-nio-filesystem"
  (list
   (cons "provider" (lambda (fs) zip-file-system-provider))
   (cons "getPath" (lambda (fs first . more) (npath-get-strings-on fs first more)))
   (cons "getPathMatcher" (lambda (fs spec) (npath-make-matcher-on #f spec)))
   (cons "getSeparator" (lambda (fs) "/"))
   (cons "getRootDirectories" (lambda (fs) (list->cseq (list (make-nio-path-on fs "/")))))
   (cons "getFileStores" (lambda (fs) (list->cseq (list (zipfs-file-store fs)))))
   (cons "supportedFileAttributeViews" (lambda (fs) (jolt-hash-set "basic" "zip")))
   (cons "newWatchService" (lambda (fs) (throw-jvm 'UnsupportedOperationException jolt-nil)))
   (cons "isReadOnly" (lambda (fs) (zipfs-read-only? (zfs-of fs))))
   (cons "isOpen" (lambda (fs) (zipfs-open? (zfs-of fs))))
   (cons "close" zipfs-close)
   (cons "toString" (lambda (fs) (zipfs-fp (zfs-of fs))))))
(register-str-render! zipfs-filesystem? (lambda (fs) (zipfs-fp (zfs-of fs))))
(let ((prev jolt-close))
  (set! jolt-close (lambda (x) (if (zipfs-filesystem? x) (zipfs-close x) (prev x))))
  (def-var! "clojure.core" "__close" jolt-close))
