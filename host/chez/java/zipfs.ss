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
          mu
          (mutable open?)
          (mutable dirty?)
          entries       ; name -> zent
          children      ; directory name -> its children: child name -> stamp
          (mutable order) ; names in the order they were made, newest first
          reader        ; the open archive its entries are read from, (read-at! . close!), or #f for a new one
          default-time  ; the archive's mtime at open: a pseudo directory's times
          (mutable stamp)) ; the last stamp handed out; a later one lists first
  (nongenerative jolt-zipfs-v3))
(define-record-type zent
  (fields kind (mutable bytes) dirent (mutable mtime))
  (nongenerative jolt-zent-v1))
(define-jhost-tag-pred (zipfs-filesystem? t) (string=? t "zip-nio-filesystem"))
(define (zfs-of fs) (jhost-state fs))
(define (zpath-zfs path) (zfs-of (nio-path-filesystem path)))
(define zipfs-open-table (make-hashtable string-hash string=?))   ; key -> filesystem
(define zipfs-open-table-mu (make-mutex))
(define (zipfs-now) (let ((t (current-time 'time-utc)))
                      (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
(define (zipfs-ensure-open! z)
  (unless (zipfs-open? z) (zip-throw "java.nio.file.ClosedFileSystemException" jolt-nil)))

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
        (zipfs-stamp-set! z (+ 1 (zipfs-stamp z)))
        (hashtable-set! kids name (zipfs-stamp z))
        (zfs-link! z parent)))))
(define (zfs-drop-child! z name)
  (let ((t (hashtable-ref (zipfs-children z) (zname-parent name) #f)))
    (when t (hashtable-delete! t name))))
;; mu held: ZipFileSystem.update: the entry replaces any old one and moves to
;; the front of its parent's children, the way a new one goes in
(define (zfs-put! z name ent)
  (unless (hashtable-ref (zipfs-entries z) name #f)
    (zipfs-order-set! z (cons name (zipfs-order z))))
  (hashtable-set! (zipfs-entries z) name ent)
  (zfs-drop-child! z name)
  (zfs-link! z name)
  (when (eq? (zent-kind ent) 'directory)
    (zfs-kids z name)))
;; mu held: the entry leaves the tree; a directory it was the last child of stays
;; until the archive is opened again, as zipfs's pseudo directories do
(define (zfs-remove! z name)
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
  (let* ((exists? (file-exists? fp))
         ;; an empty file is an empty archive, as zipfs takes it
         (d (cond (exists? (if (and (file-regular? fp) (= 0 (file-length-of fp))) #f (zipdir-read fp #f)))
                  (create? (zipfs-create-archive! fp) #f)
                  (else (nio-no-such-file fp))))
         (z (make-zipfs fp key (make-mutex) #t #f
                        (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
                        '() (and d (let-values (((read-at! close!) (zipdir-file-reader fp))) (cons read-at! close!)))
                        (if exists? (* 1000 (quotient (sa-file-mtime-ms fp) 1000)) (zipfs-now)) 0)))
    (when d
      (vector-for-each
       (lambda (ent)
         (let* ((raw (zdirent-name ent)) (n (string-length raw))
                (dir? (and (> n 0) (char=? (string-ref raw (- n 1)) #\/)))
                (name (if dir? (substring raw 0 (- n 1)) raw)))
           (unless (string=? name "")
             (zfs-put! z name (make-zent (if dir? 'directory 'file) #f ent
                                         (zip-xdostime->java (zdirent-xdostime ent)))))))
       (zipdir-order d)))
    (make-jhost "zip-nio-filesystem" z)))
(define (file-length-of fp) (guard (e (#t 0)) (let ((p (open-file-input-port fp))) (let ((n (port-length p))) (close-port p) n))))
(define (zipfs-host-path p) (jfile-abs (nfp p)))
;; newFileSystem(Path[, env]): its own filesystem every time, never in the URI
;; table. A file that is not a zip is the providers' "Provider not found".
(define (zipfs-new-from-path p . env)
  (unless (eq? (nio-path-filesystem p) default-nio-filesystem)
    (zip-throw "java.nio.file.ProviderNotFoundException" "Provider not found"))
  (jolt-catch-when (e ((zip-thrown? e "ZipException")
                       (zip-throw "java.nio.file.ProviderNotFoundException" "Provider not found")))
    (zipfs-make (zipfs-host-path p) #f (zipfs-env-create? env))))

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

;; ZipFileSystem.sync: every entry in the order it was made, to a temporary file
;; beside the archive, moved over it as Files.move REPLACE_EXISTING does.
(define (zipfs-sync! z)
  (let* ((fp (zipfs-fp z))
         (tmp (string-append fp ".tmp" (number->string (random 1000000000))))
         (out (host-new "ZipOutputStream"
                        (host-new "BufferedOutputStream" (host-new "FileOutputStream" tmp))))
         (seen (make-hashtable string-hash string=?)))
    (guard (e (#t (guard (_ (#t #f)) (record-method-dispatch out "close" jolt-nil))
                  (guard (_ (#t #f)) (delete-file tmp))
                  (raise e)))
      (for-each
       (lambda (name)
         (let ((ent (hashtable-ref (zipfs-entries z) name #f)))
           (when (and ent (not (hashtable-ref seen name #f)))
             (hashtable-set! seen name #t)
             (let ((ze (host-new "ZipEntry" (if (eq? (zent-kind ent) 'directory) (string-append name "/") name))))
               (record-method-dispatch ze "setTime" (list->cseq (list (zent-mtime ent))))
               ;; an entry nobody rewrote is copied as the archive holds it, its
               ;; compressed bytes under its own method, sizes and CRC, as the
               ;; JDK's zipfs copies it: no inflate and deflate per entry, and a
               ;; STORED one (an EPUB's or ODF's mimetype must be) stays STORED
               (let ((de (and (eq? (zent-kind ent) 'file) (not (zent-bytes ent)) (zent-dirent ent))))
                 (if de
                     (begin
                       (record-method-dispatch ze "setMethod" (list->cseq (list (zdirent-method de))))
                       (record-method-dispatch ze "setSize" (list->cseq (list (zdirent-size de))))
                       (record-method-dispatch ze "setCompressedSize" (list->cseq (list (zdirent-csize de))))
                       (record-method-dispatch ze "setCrc" (list->cseq (list (zdirent-crc de))))
                       (zipout-put-raw-entry! out (zout-of out) ze (zfs-raw-bytes z de)
                                             (zdirent-flag de)))
                     (begin
                       (record-method-dispatch out "putNextEntry" (list->cseq (list ze)))
                       (when (eq? (zent-kind ent) 'file)
                         (record-method-dispatch out "write" (list->cseq (list (na-bv->bytearray (zfs-bytes z ent))))))
                       (record-method-dispatch out "closeEntry" jolt-nil))))))))
       (reverse (zipfs-order z)))
      (record-method-dispatch out "close" jolt-nil)
      ;; Windows does not replace a file that is open
      (zfs-close-reader! z)
      ;; replacing the archive in one step: rename(2), or MoveFileExW on Windows,
      ;; where Chez's rename-file refuses a target that exists
      (nio-atomic-move! tmp fp tmp fp))))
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
(define (zpath-kind path) (with-zfs (z path) (zfs-kind z (zpath-name path))))
(define (zpath-require path)
  (or (zpath-kind path) (nio-no-such-file (nio-path-str path))))
(define (zpath-bytes path)
  (with-zfs (z path)
    (let* ((name (zpath-name path)) (kind (zfs-kind z name)))
      (cond ((not kind) (nio-no-such-file (nio-path-str path)))
            ((eq? kind 'directory) (nio-fs-detail (nio-path-str path) "is a directory"))
            (else (zfs-bytes z (hashtable-ref (zipfs-entries z) name #f)))))))
(define (zpath-children path)
  (with-zfs (z path)
    (let ((name (zpath-name path)))
      (unless (eq? (zfs-kind z name) 'directory)
        (if (zfs-kind z name)
            (nio-fs-throw "java.nio.file.NotDirectoryException" (nio-path-str path))
            (nio-no-such-file (nio-path-str path))))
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
             (make-file-time (if ent (zent-mtime ent) (zipfs-default-time z))))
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
      (if (member id '("owner" "group" "permissions")) jolt-nil (zpath-attribute path id))))
(define (zpath-read-attributes path what . opts)
  (zpath-require path)
  (if (jclass? what)
      (if (member (jclass-name what) '("java.nio.file.attribute.BasicFileAttributes"))
          (make-zip-basic-attrs path)
          (throw-jvm 'UnsupportedOperationException jolt-nil))
      (let-values (((zip? names) (zfs-view-split what)))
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
  (with-zfs (z path)
    (let* ((name (zpath-name path)) (ent (hashtable-ref (zipfs-entries z) name #f)))
      (unless (zfs-kind z name) (nio-no-such-file (nio-path-str path)))
      (when ent
        (zent-mtime-set! ent ms)
        (zfs-put! z name ent)
        (zipfs-dirty?-set! z #t)))))
(define (zpath-set-attribute path what value . opts)
  (let-values (((zip? name) (zfs-view-split what)))
    (unless (member name zfs-attr-ids)
      (throw-jvm 'UnsupportedOperationException (string-append "'" name "' is unknown or read-only attribute")))
    (zpath-require path)
    (when (string=? name "lastModifiedTime")
      (zpath-set-mtime! path (record-method-dispatch value "toMillis" jolt-nil)))
    path))

;; ---- writing -----------------------------------------------------------------------
(define (zfs-check-writable-parent! z path name)
  (let ((parent (zname-parent name)))
    (unless (eq? (zfs-kind z parent) 'directory)
      (nio-no-such-file (zname-shown parent)))))
;; mu held: NAME's content is BV from now on
(define (zfs-store! z name bv)
  (zfs-put! z name (make-zent 'file bv #f (zipfs-now)))
  (zipfs-dirty?-set! z #t))
;; The open options a write honours, as zipfs's newOutputStream checks them: the
;; bytes to start from (#f for none), after creating or refusing as asked.
(define (zfs-open-for-write! z path syms)
  (let* ((name (zpath-name path)) (kind (zfs-kind z name)) (shown (nio-path-str path)))
    (when (memq 'read syms) (throw-jvm 'IllegalArgumentException "READ not allowed"))
    (cond ((eq? kind 'directory) (nio-fs-detail shown "is a directory"))
          ((and kind (memq 'create-new syms)) (nio-already-exists shown))
          ((and (not kind) (not (memq 'create syms)) (not (memq 'create-new syms)))
           (nio-no-such-file shown))
          ((not kind) (zfs-check-writable-parent! z path name) #f)
          ((memq 'append syms) (zfs-bytes z (hashtable-ref (zipfs-entries z) name #f)))
          (else #f))))
(define (zfs-write-syms opts)
  (let ((syms (filter symbol? (map oopt-sym (npath-spread-args opts)))))
    (if (null? syms) '(create truncate-existing write) syms)))
;; An OutputStream whose bytes become the entry when it closes.
(define (zpath-output-stream path . opts)
  (let ((syms (zfs-write-syms opts)) (z (zpath-zfs path)) (name (zpath-name path)))
    (let ((start (with-zfs (z path) (zfs-open-for-write! z path syms))))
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
                  (jolt-with-mutex (zipfs-mu z) (zfs-store! z name bv))))))))))))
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
    (with-zfs (z path)
      (let ((start (zfs-open-for-write! z path syms)))
        (zfs-store! z (zpath-name path)
                    (if start (let ((b (make-bytevector (+ (bytevector-length start) (bytevector-length bv)))))
                                (bytevector-copy! start 0 b 0 (bytevector-length start))
                                (bytevector-copy! bv 0 b (bytevector-length start) (bytevector-length bv))
                                b)
                        bv))))
    path))
(define (zpath-create-directory path . attrs)
  (with-zfs (z path)
    (let ((name (zpath-name path)))
      (when (zfs-kind z name) (nio-already-exists (nio-path-str path)))
      (zfs-check-writable-parent! z path name)
      (zfs-put! z name (make-zent 'directory #f #f (zipfs-now)))
      (zipfs-dirty?-set! z #t)))
  path)
(define (zpath-create-directories path . attrs)
  (with-zfs (z path)
    (let loop ((name (zpath-name path)))
      (let ((kind (zfs-kind z name)))
        (cond ((eq? kind 'directory) #t)
              (kind (nio-already-exists (zname-shown name)))
              (else (loop (zname-parent name))
                    (zfs-put! z name (make-zent 'directory #f #f (zipfs-now)))
                    (zipfs-dirty?-set! z #t))))))
  path)
(define (zpath-create-file path . attrs)
  (with-zfs (z path)
    (let ((name (zpath-name path)))
      (when (zfs-kind z name) (nio-already-exists (nio-path-str path)))
      (zfs-check-writable-parent! z path name)
      (zfs-store! z name (make-bytevector 0))))
  path)
;; mu held
(define (zfs-delete! z path)
  (let* ((name (zpath-name path)) (kind (zfs-kind z name)))
    (cond ((not kind) (nio-no-such-file (nio-path-str path)))
          ((zfs-has-kids? z name)
           (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" (nio-path-str path)))
          (else (zfs-remove! z name) (zipfs-dirty?-set! z #t)))))
(define (zpath-delete path) (with-zfs (z path) (zfs-delete! z path)) jolt-nil)
(define (zpath-delete-if-exists path)
  (with-zfs (z path)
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
     (let ((bv (na-bytearray->bv (record-method-dispatch src "readAllBytes" jolt-nil))))
       (zfs-copy-in! dst bv #f opts)
       (bytevector-length bv)))
    (else (zfs-copy-path! src dst opts #f) dst)))
(define (zfs-copy-in! dst bv dir? opts)
  (with-zfs (z dst)
    (let* ((name (zpath-name dst)) (kind (zfs-kind z name)))
      (when kind
        (unless (nio-opts-have? opts copt-sym 'replace-existing) (nio-already-exists (nio-path-str dst)))
        (zfs-delete! z dst))
      (zfs-check-writable-parent! z dst name)
      (if dir?
          (begin (zfs-put! z name (make-zent 'directory #f #f (zipfs-now))) (zipfs-dirty?-set! z #t))
          (zfs-store! z name bv)))))
(define (zfs-copy-path! src dst opts move?)
  (let* ((kind (zpath-require src))
         (same? (and (eq? (nio-path-filesystem src) (nio-path-filesystem dst))
                     (string=? (zpath-name src) (zpath-name dst)))))
    (unless same?
      (when (and move? (eq? kind 'directory)
                 (with-zfs (z src) (zfs-has-kids? z (zpath-name src))))
        (nio-fs-throw "java.nio.file.DirectoryNotEmptyException" (nio-path-str src)))
      (zfs-copy-in! dst (and (eq? kind 'file) (zpath-bytes src)) (eq? kind 'directory) opts)
      (when move? (zpath-delete src)))))
(define (zpath-move src dst . opts)
  (if (nio-path? src) (zfs-copy-path! src dst opts #t) (apply zpath-copy src dst opts))
  dst)

;; ---- byte channels -------------------------------------------------------------------
;; #(bytes size position open? readable? writable? path append?): written back on close
(define (zch-st c) (jhost-state c))
(define (zch-open! c)
  (unless (vector-ref (zch-st c) 3) (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil)))
(define (zch-grow! st need)
  (let ((bv (vector-ref st 0)))
    (when (> need (bytevector-length bv))
      (let ((nb (make-bytevector (max need (* 2 (bytevector-length bv))) 0)))
        (bytevector-copy! bv 0 nb 0 (vector-ref st 1))
        (vector-set! st 0 nb)))))
(define (zpath-byte-channel path . opts)
  (let* ((raw (filter symbol? (map oopt-sym (npath-spread-args opts))))
         (write? (or (memq 'write raw) (memq 'append raw)))
         (start (if write?
                    (with-zfs (z path) (zfs-open-for-write! z path (remq 'read raw)))
                    (zpath-bytes path)))
         (bytes (or (and start (bytevector-copy start)) (make-bytevector 0))))
    (when (and (memq 'append raw) (memq 'read raw))
      (throw-jvm 'IllegalArgumentException "READ + APPEND not allowed"))
    (when write?
      ;; created now, as the JDK's channel creates the entry at open
      (with-zfs (z path)
        (unless (and start (zfs-kind z (zpath-name path))) (zfs-store! z (zpath-name path) bytes))))
    (make-jhost "zip-byte-channel"
                (vector bytes (bytevector-length bytes)
                        (if (memq 'append raw) (bytevector-length bytes) 0)
                        #t (or (not write?) (and (memq 'read raw) #t)) (and write? #t) path
                        (and (memq 'append raw) #t)))))
(register-host-methods! "zip-byte-channel"
  (list
   (cons "read" (lambda (c buffer)
                  (zch-open! c)
                  (let* ((st (zch-st c)) (pos (vector-ref st 2))
                         (n (min (- (vector-ref st 1) pos) (nb-remaining buffer))))
                    (unless (vector-ref st 4) (throw-jvm 'java.nio.channels.NonReadableChannelException jolt-nil))
                    (cond ((= (nb-remaining buffer) 0) 0)
                          ((<= n 0) -1)
                          (else (let ((slice (make-bytevector n)))
                                  (bytevector-copy! (vector-ref st 0) pos slice 0 n)
                                  (nb-put buffer (na-byte-array slice) 0 n)
                                  (vector-set! st 2 (+ pos n))
                                  n))))))
   (cons "write" (lambda (c buffer)
                   (zch-open! c)
                   (let* ((st (zch-st c)) (n (nb-remaining buffer))
                          (pos (if (vector-ref st 7) (vector-ref st 1) (vector-ref st 2)))
                          (arr (make-jolt-array (make-bytevector n) 'byte)))
                     (unless (vector-ref st 5) (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil))
                     (nb-get buffer arr 0 n)
                     (zch-grow! st (+ pos n))
                     (bytevector-copy! (na-bytearray->bv arr) 0 (vector-ref st 0) pos n)
                     (vector-set! st 1 (max (vector-ref st 1) (+ pos n)))
                     (vector-set! st 2 (+ pos n))
                     n)))
   (cons "position" (case-lambda
                      ((c) (zch-open! c) (vector-ref (zch-st c) 2))
                      ((c p) (zch-open! c)
                       (when (< (jnum->exact p) 0) (throw-jvm 'IllegalArgumentException jolt-nil))
                       (vector-set! (zch-st c) 2 (jnum->exact p)) c)))
   (cons "size" (lambda (c) (zch-open! c) (vector-ref (zch-st c) 1)))
   (cons "truncate" (lambda (c size)
                      (zch-open! c)
                      (let ((st (zch-st c)) (size (jnum->exact size)))
                        (unless (vector-ref st 5) (throw-jvm 'java.nio.channels.NonWritableChannelException jolt-nil))
                        (when (< size (vector-ref st 1)) (vector-set! st 1 size))
                        (when (> (vector-ref st 2) size) (vector-set! st 2 size))
                        c)))
   (cons "isOpen" (lambda (c) (vector-ref (zch-st c) 3)))
   (cons "close" (lambda (c)
                   (let ((st (zch-st c)))
                     (when (vector-ref st 3)
                       (vector-set! st 3 #f)
                       (when (vector-ref st 5)
                         (let ((path (vector-ref st 6)))
                           (with-zfs (z path)
                             (zfs-store! z (zpath-name path) (bytevector-truncate-copy (vector-ref st 0) (vector-ref st 1))))))))
                   jolt-nil))))
(define (bytevector-truncate-copy bv n)
  (let ((b (make-bytevector n))) (bytevector-copy! bv 0 b 0 n) b))
(hashtable-set! jhost-tag->fqn "zip-byte-channel" "java.nio.channels.SeekableByteChannel")

;; ---- the provider ---------------------------------------------------------------------
(define (zipfs-file-store fs) (make-jhost "zip-file-store" fs))
(register-host-methods! "zip-file-store"
  (list (cons "name" (lambda (s) (zipfs-fp (zfs-of (jhost-state s)))))
        (cons "type" (lambda (s) "zipfs"))
        (cons "isReadOnly" (lambda (s) #f))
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
           (begin (zpath-require a) (zpath-require b) #f))))
(define zipfs-files-ops
  (list
   (cons "exists" (lambda (path . opts) (and (zpath-kind path) #t)))
   (cons "notExists" (lambda (path . opts) (not (zpath-kind path))))
   (cons "isDirectory" (lambda (path . opts) (eq? (zpath-kind path) 'directory)))
   (cons "isRegularFile" (lambda (path . opts) (eq? (zpath-kind path) 'file)))
   (cons "isSymbolicLink" (lambda (path) #f))
   (cons "isReadable" (lambda (path) (and (zpath-kind path) #t)))
   (cons "isWritable" (lambda (path) (and (zpath-kind path) #t)))
   (cons "isExecutable" (lambda (path) (and (zpath-kind path) #t)))
   (cons "isHidden" (lambda (path) #f))
   (cons "size" (lambda (path) (zpath-require path) (zpath-attribute path "size")))
   (cons "readAllBytes" (lambda (path) (na-bv->bytearray (zpath-bytes path))))
   (cons "newInputStream" (lambda (path . opts) (make-in-stream (open-bytevector-input-port (zpath-bytes path)))))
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
     (cons "toRealPath" (lambda (path . opts) (zpath-require path) (npath-like path (zname-shown (zpath-name path)))))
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
   zpath-bytes))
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
         (cons "checkAccess" (lambda (self path . modes) (zpath-require path) jolt-nil)))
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
(define (zfs-open-fs fs) (zipfs-ensure-open! (zfs-of fs)) fs)
(register-host-methods! "zip-nio-filesystem"
  (list
   (cons "provider" (lambda (fs) zip-file-system-provider))
   (cons "getPath" (lambda (fs first . more) (zfs-open-fs fs) (npath-get-strings-on fs first more)))
   (cons "getPathMatcher" (lambda (fs spec) (zfs-open-fs fs) (npath-make-matcher-on #f spec)))
   (cons "getSeparator" (lambda (fs) "/"))
   (cons "getRootDirectories" (lambda (fs) (zfs-open-fs fs) (list->cseq (list (make-nio-path-on fs "/")))))
   (cons "getFileStores" (lambda (fs) (zfs-open-fs fs) (list->cseq (list (zipfs-file-store fs)))))
   (cons "supportedFileAttributeViews" (lambda (fs) (jolt-hash-set "basic" "zip")))
   (cons "newWatchService" (lambda (fs) (throw-jvm 'UnsupportedOperationException jolt-nil)))
   (cons "isReadOnly" (lambda (fs) #f))
   (cons "isOpen" (lambda (fs) (zipfs-open? (zfs-of fs))))
   (cons "close" zipfs-close)
   (cons "toString" (lambda (fs) (zipfs-fp (zfs-of fs))))))
(register-str-render! zipfs-filesystem? (lambda (fs) (zipfs-fp (zfs-of fs))))
(let ((prev jolt-close))
  (set! jolt-close (lambda (x) (if (zipfs-filesystem? x) (zipfs-close x) (prev x))))
  (def-var! "clojure.core" "__close" jolt-close))
