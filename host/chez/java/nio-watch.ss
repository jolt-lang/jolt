;; java.nio.file.WatchService for the host filesystem: the JDK's
;; PollingWatchService (the one it uses on macOS), on every host. Each
;; registered directory is listed every period, 2 seconds unless a
;; com.sun.nio.file.SensitivityWatchEventModifier says 10 or 30, and the listing
;; is compared with the last one by name and modification time: a new name is
;; ENTRY_CREATE (ENTRY_MODIFY when only that is registered), a changed time
;; ENTRY_MODIFY, a missing name ENTRY_DELETE. A directory that can no longer be
;; listed cancels its key and signals it, so the caller sees it invalid.
;;
;; The keys, their events and the service's queue of signalled keys follow
;; AbstractWatchKey and AbstractWatchService: a key is READY until an event
;; signals it, which queues it once; reset makes it READY again, or queues it
;; again when events came in since pollEvents; a repeat of the last event, or a
;; second ENTRY_MODIFY for a name whose last event is one, only counts up; past
;; 512 events the pending ones become one OVERFLOW.
;;
;; One daemon thread per service does the listing, started by the first
;; register and ended by close. Everything a key holds but its listing is under
;; the service's mutex, which take and poll wait on as BlockingQueue's take does
;; (jolt-cv-wait-interruptibly), so an interrupt or a close ends the wait. The
;; listing itself happens outside the mutex: only the polling thread touches it
;; after register made it.

;; ---- WatchEvent.Kind ---------------------------------------------------------------
(define (wk-name k) (vector-ref (jhost-state k) 0))
(define-jhost-tag-pred (watch-kind? t) (string=? t "watch-event-kind"))
(define (make-watch-kind name type) (make-jhost "watch-event-kind" (vector name type)))
(define wk-create (make-watch-kind "ENTRY_CREATE" "java.nio.file.Path"))
(define wk-modify (make-watch-kind "ENTRY_MODIFY" "java.nio.file.Path"))
(define wk-delete (make-watch-kind "ENTRY_DELETE" "java.nio.file.Path"))
(define wk-overflow (make-watch-kind "OVERFLOW" "java.lang.Object"))
(register-host-methods! "watch-event-kind"
  (list (cons "name" wk-name)
        (cons "type" (lambda (k) (jolt-class-for (vector-ref (jhost-state k) 1))))
        (cons "toString" wk-name)))
(register-str-render! watch-kind? wk-name)
(hashtable-set! jhost-tag->fqn "watch-event-kind" "java.nio.file.StandardWatchEventKinds$StdWatchEventKind")
(jch-register-supers! "java.nio.file.StandardWatchEventKinds$StdWatchEventKind" '("java.nio.file.WatchEvent$Kind"))
(let ((kinds (list (cons "ENTRY_CREATE" wk-create) (cons "ENTRY_MODIFY" wk-modify)
                   (cons "ENTRY_DELETE" wk-delete) (cons "OVERFLOW" wk-overflow))))
  (register-class-statics! "java.nio.file.StandardWatchEventKinds" kinds)
  (register-class-statics! "StandardWatchEventKinds" kinds))

;; ---- com.sun.nio.file.SensitivityWatchEventModifier ------------------------------
;; The polling period, in seconds, a register may ask for; JDK 20's values.
(define-jhost-tag-pred (watch-modifier? t) (string=? t "watch-sensitivity"))
(define (make-watch-sensitivity name secs) (make-jhost "watch-sensitivity" (vector name secs)))
(register-host-methods! "watch-sensitivity"
  (list (cons "name" (lambda (m) (vector-ref (jhost-state m) 0)))
        (cons "toString" (lambda (m) (vector-ref (jhost-state m) 0)))
        (cons "sensitivityValueInSeconds" (lambda (m) (vector-ref (jhost-state m) 1)))))
(register-str-render! watch-modifier? (lambda (m) (vector-ref (jhost-state m) 0)))
(hashtable-set! jhost-tag->fqn "watch-sensitivity" "com.sun.nio.file.SensitivityWatchEventModifier")
(jch-register-supers! "com.sun.nio.file.SensitivityWatchEventModifier" '("java.nio.file.WatchEvent$Modifier"))
(let ((mods (list (cons "HIGH" (make-watch-sensitivity "HIGH" 2))
                  (cons "MEDIUM" (make-watch-sensitivity "MEDIUM" 10))
                  (cons "LOW" (make-watch-sensitivity "LOW" 30)))))
  (register-class-statics! "com.sun.nio.file.SensitivityWatchEventModifier" mods)
  (register-class-statics! "SensitivityWatchEventModifier" mods))

;; ---- WatchEvent: #(kind context count) -----------------------------------------
(define (make-watch-event kind context) (make-jhost "watch-event" (vector kind context 1)))
(define (we-kind e) (vector-ref (jhost-state e) 0))
(define (we-context e) (vector-ref (jhost-state e) 1))
(define (we-increment! e) (vector-set! (jhost-state e) 2 (+ 1 (vector-ref (jhost-state e) 2))))
(register-host-methods! "watch-event"
  (list (cons "kind" we-kind)
        (cons "context" we-context)
        (cons "count" (lambda (e) (vector-ref (jhost-state e) 2)))))
(hashtable-set! jhost-tag->fqn "watch-event" "sun.nio.fs.AbstractWatchKey$Event")
(jch-register-supers! "sun.nio.fs.AbstractWatchKey$Event" '("java.nio.file.WatchEvent"))

;; ---- the service and its keys ---------------------------------------------------------
;; service: open?, the signalled keys in order, the keys by file key, the polling
;; thread's state, all under mu; cv wakes takers and the polling thread alike.
(define-record-type watch-service-state
  (fields mu cv (mutable open?) (mutable queue) keys (mutable thread?) (mutable gen))
  (nongenerative jolt-watch-service-v1))
;; key: everything but entries/tick is the service mutex's; entries (name ->
;; modification time) and tick only the polling thread's once the key exists.
(define-record-type watch-key-state
  (fields service dir fp file-key
          (mutable valid?) (mutable signalled?) (mutable events) (mutable last-modify)
          (mutable kinds) (mutable period) (mutable due) (mutable enabled?)
          entries (mutable tick) (mutable pin))
  (nongenerative jolt-watch-key-v2))
(define-jhost-tag-pred (watch-service? t) (string=? t "watch-service"))
(define (ws-st ws) (jhost-state ws))
(define (wkey-st k) (jhost-state k))
(define watch-max-events 512)
(define (watch-closed!) (jolt-throw (jolt-host-throwable "java.nio.file.ClosedWatchServiceException" jolt-nil)))

(define (new-watch-service fs)
  (make-jhost "watch-service"
              (make-watch-service-state (make-mutex) (jolt-make-cv) #t '()
                                        (make-hashtable equal-hash equal?) #f 0)))

;; Queue K's key (mu held) and wake whoever waits on the service.
(define (watch-enqueue! st key)
  (watch-service-state-queue-set! st (append (watch-service-state-queue st) (list key)))
  (jolt-cv-wake! (watch-service-state-cv st)))
(define (watch-signal! key)
  (let ((ks (wkey-st key)))
    (unless (watch-key-state-signalled? ks)
      (watch-key-state-signalled?-set! ks #t)
      (watch-enqueue! (ws-st (watch-key-state-service ks)) key))))
;; AbstractWatchKey.signalEvent, mu held. EVENTS is newest first.
(define (watch-signal-event! key kind context)
  (let* ((ks (wkey-st key)) (evs (watch-key-state-events ks)) (name (nio-path-str context)))
    (define (add! kind context)
      (let ((ev (make-watch-event kind context)))
        (cond ((eq? kind wk-modify) (hashtable-set! (watch-key-state-last-modify ks) name ev))
              ((eq? kind wk-overflow)
               (watch-key-state-events-set! ks '())
               (hashtable-clear! (watch-key-state-last-modify ks))))
        (watch-key-state-events-set! ks (cons ev (watch-key-state-events ks)))
        (watch-signal! key)))
    (if (null? evs)
        (add! kind context)
        (let ((prev (car evs)) (lm (watch-key-state-last-modify ks)))
          (cond ((or (eq? (we-kind prev) wk-overflow)
                     (and (eq? kind (we-kind prev)) (string=? name (nio-path-str (we-context prev)))))
                 (we-increment! prev))
                ((and (eq? kind wk-modify) (hashtable-ref lm name #f)) => we-increment!)
                (else
                 (unless (eq? kind wk-modify) (hashtable-delete! lm name))
                 (if (>= (length evs) watch-max-events)
                     (add! wk-overflow jolt-nil)
                     (add! kind context))))))))

;; The directory's names and their modification times, the link's own for a
;; link; #f when it cannot be listed. A name that vanishes mid-listing is skipped.
(define (watch-list-dir fp)
  (guard (e (#t #f))
    (let ((names (directory-list fp)))
      (let loop ((ns names) (acc '()))
        (if (null? ns)
            acc
            (let ((t (guard (e (#t #f)) (nio-read-time (string-append fp "/" (car ns)) "lastModifiedTime" #f))))
              (loop (cdr ns)
                    (if t (cons (cons (car ns) (file-time-ns t)) acc) acc))))))))

;; PollingWatchKey.poll, on the polling thread.
(define (watch-poll-key! key)
  (let* ((ks (wkey-st key)) (st (ws-st (watch-key-state-service ks)))
         (listing (watch-list-dir (watch-key-state-fp ks)))
         (entries (watch-key-state-entries ks))
         (tick (+ 1 (watch-key-state-tick ks)))
         (dir (watch-key-state-dir ks)))
    (watch-key-state-tick-set! ks tick)
    (jolt-with-mutex (watch-service-state-mu st)
      (when (watch-key-state-valid? ks)
        (if (not listing)
            (begin (watch-cancel-locked! key) (watch-signal! key))
            (let ((kinds (watch-key-state-kinds ks)))
              (for-each
               (lambda (e)
                 (let ((name (car e)) (mtime (cdr e)))
                   (let ((cached (hashtable-ref entries name #f)))
                     (cond ((not cached)
                            (cond ((memq wk-create kinds) (watch-signal-event! key wk-create (npath-like dir name)))
                                  ((memq wk-modify kinds) (watch-signal-event! key wk-modify (npath-like dir name)))))
                           ((and (not (equal? (car cached) mtime)) (memq wk-modify kinds))
                            (watch-signal-event! key wk-modify (npath-like dir name))))
                     (hashtable-set! entries name (cons mtime tick)))))
               listing)
              (let-values (((names vals) (hashtable-entries entries)))
                (vector-for-each
                 (lambda (name v)
                   (unless (= (cdr v) tick)
                     (hashtable-delete! entries name)
                     (when (memq wk-delete kinds)
                       (watch-signal-event! key wk-delete (npath-like dir name)))))
                 names vals))))))))

;; The polling thread: wait for the earliest due key, list every due one, again
;; until the service closes. A register or a close bumps gen and wakes it to look
;; again; the wait takes mu itself, so gen is what tells it something changed
;; between the look and the wait.
(define (watch-now-ms)
  (let ((now (current-time 'time-monotonic)))
    (+ (* 1000 (time-second now)) (quotient (time-nanosecond now) 1000000))))
(define (watch-changed! st)
  (watch-service-state-gen-set! st (+ 1 (watch-service-state-gen st)))
  (jolt-cv-wake! (watch-service-state-cv st)))
;; (values due-keys next-due-ms gen), mu taken here; due-keys #f once closed
(define (watch-due st)
  (jolt-with-mutex (watch-service-state-mu st)
    (if (not (watch-service-state-open? st))
        (values #f #f 0)
        (let* ((now (watch-now-ms))
               (keys (filter (lambda (k) (watch-key-state-enabled? (wkey-st k)))
                             (vector->list (hashtable-values (watch-service-state-keys st)))))
               (ready (filter (lambda (k) (<= (watch-key-state-due (wkey-st k)) now)) keys)))
          (for-each (lambda (k)
                      (let ((ks (wkey-st k)))
                        (watch-key-state-due-set! ks (+ now (* 1000 (watch-key-state-period ks))))))
                    ready)
          (values ready
                  (and (pair? keys) (apply min (map (lambda (k) (watch-key-state-due (wkey-st k))) keys)))
                  (watch-service-state-gen st))))))
(define (watch-thread-loop ws)
  (let ((st (ws-st ws)))
    (let loop ()
      (let-values (((ready next gen) (watch-due st)))
        (when ready
          (if (pair? ready)
              (for-each (lambda (k) (guard (e (#t #f)) (watch-poll-key! k))) ready)
              (jolt-cv-wait-interruptibly "WatchService poller"
                (watch-service-state-mu st) (watch-service-state-cv st)
                (and next (ms->timeout (max 1 (- next (watch-now-ms)))))
                (lambda (timed-out?)
                  (if (or timed-out? (not (= gen (watch-service-state-gen st)))) #t jolt-cv-again))))
          (loop))))))

(define (watch-ensure-thread! ws)
  (let ((st (ws-st ws)))
    (unless (watch-service-state-thread? st)
      (watch-service-state-thread?-set! st #t)
      (fork-thread/daemon #t (lambda () (watch-thread-loop ws))))))

;; The key a directory registers under: its file key, as PollingWatchService
;; keys it, with its birth time. Linux hands a deleted directory's inode to the
;; next one made, and the file key alone would answer the dead directory's key
;; (signalled, so its events never queue); inotify gives the new directory a new
;; watch. A renamed directory keeps both, and its key, as under inotify. The
;; birth time alone does not settle it: tmpfs on older kernels and Android's
;; filesystems have none, so each key also holds its directory open (watch-pin),
;; and an inode something holds open is never handed to another file.
;; A descriptor on the directory for as long as its key lives, on POSIX; #f on
;; Windows, whose file key is the path. O_RDONLY|O_CLOEXEC.
(define watch-O-pin (case (sa-os-family) ((macos) #x1000000) ((linux) #x80000) (else #f)))
(define (watch-pin fp)
  (and watch-O-pin c-fc-open c-close-fd
       (let ((fd (c-fc-open fp watch-O-pin 0))) (and (>= fd 0) fd))))
(define (watch-unpin! ks)
  (let ((fd (watch-key-state-pin ks)))
    (when fd
      (watch-key-state-pin-set! ks #f)
      (c-close-fd fd))))
(define (watch-dir-identity fp)
  (let ((k (nio-file-key fp #t))
        (born (nio-read-time fp "creationTime" #t)))
    (cons (if (jolt-nil? k) (jfile-abs fp) (jhost-state k))
          (if born (file-time-ns born) 0))))

;; PollingWatchService.register, Path.register's answer on the host filesystem.
(define (watch-register path ws . rest)
  (let* ((args (map (lambda (x) (if (jolt-array? x) (ja->list x) (list x))) rest))
         (kinds-in (if (pair? args) (car args) '()))
         (mods (if (and (pair? args) (pair? (cdr args))) (apply append (cdr args)) '())))
    (unless (watch-service? ws)
      (jolt-throw (jolt-host-throwable "java.nio.file.ProviderMismatchException" jolt-nil)))
    (let ((kinds
           (let loop ((ks kinds-in) (acc '()))
             (cond ((null? ks) (reverse acc))
                   ((memq (car ks) (list wk-create wk-modify wk-delete))
                    (loop (cdr ks) (if (memq (car ks) acc) acc (cons (car ks) acc))))
                   ((eq? (car ks) wk-overflow) (loop (cdr ks) acc))
                   ((jolt-nil? (car ks)) (throw-jvm 'NullPointerException "An element in event set is 'null'"))
                   (else (throw-jvm 'UnsupportedOperationException
                                    (if (watch-kind? (car ks)) (wk-name (car ks)) jolt-nil)))))))
      (when (null? kinds) (throw-jvm 'IllegalArgumentException "No events to register"))
      (let ((period
             (fold-left (lambda (p m)
                          (cond ((jolt-nil? m) (throw-jvm 'NullPointerException jolt-nil))
                                ((watch-modifier? m) (vector-ref (jhost-state m) 1))
                                (else (throw-jvm 'UnsupportedOperationException "Modifier not supported"))))
                        2 mods))
            (st (ws-st ws)))
        (unless (watch-service-state-open? st) (watch-closed!))
        (let* ((fp (nfp path)) (shown (nio-shown path)))
          (unless (or (file-exists? fp) (nio-is-symlink? fp)) (nio-no-such-file shown))
          (unless (file-directory? fp) (nio-fs-throw "java.nio.file.NotDirectoryException" shown))
          (let* ((fk (watch-dir-identity fp))
                 (existing (jolt-with-mutex (watch-service-state-mu st)
                             (hashtable-ref (watch-service-state-keys st) fk #f)))
                 (built (or existing
                          (let ((entries (make-hashtable string-hash string=?)))
                            (for-each (lambda (e) (hashtable-set! entries (car e) (cons (cdr e) 0)))
                                      (or (watch-list-dir fp) '()))
                            (make-jhost "watch-key"
                                        (make-watch-key-state ws path fp fk #t #f '()
                                                              (make-hashtable string-hash string=?)
                                                              kinds period 0 #f entries 0
                                                              (watch-pin fp)))))))
            ;; the key was built with the mutex released, so another register of
            ;; the same directory may have put one in first: that one is THE key
            ;; (the JDK's register answers the same key to both), and ours,
            ;; never published, gives its pin back
            (let ((key
                   (jolt-with-mutex (watch-service-state-mu st)
                     (unless (watch-service-state-open? st)
                       (unless existing (watch-unpin! (wkey-st built)))
                       (watch-closed!))
                     (let* ((raced (and (not existing)
                                        (hashtable-ref (watch-service-state-keys st) fk #f)))
                            (key (if raced (begin (watch-unpin! (wkey-st built)) raced) built))
                            (ks (wkey-st key)) (now (current-time 'time-monotonic)))
                       (hashtable-set! (watch-service-state-keys st) fk key)
                       (watch-key-state-kinds-set! ks kinds)
                       (watch-key-state-period-set! ks period)
                       (watch-key-state-due-set! ks (+ (* 1000 (time-second now)) (quotient (time-nanosecond now) 1000000)
                                                       (* 1000 period)))
                       (watch-key-state-enabled?-set! ks #t)
                       (watch-changed! st)
                       key))))
              (watch-ensure-thread! ws)
              key)))))))
(hashtable-set! (nio-provider-path-ops default-nio-provider) "register" watch-register)

;; ---- WatchKey -----------------------------------------------------------------------
(define (watch-cancel-locked! key)
  (let* ((ks (wkey-st key)) (st (ws-st (watch-key-state-service ks))))
    (watch-unpin! ks)
    (watch-key-state-valid?-set! ks #f)
    (watch-key-state-enabled?-set! ks #f)
    (when (eq? key (hashtable-ref (watch-service-state-keys st) (watch-key-state-file-key ks) #f))
      (hashtable-delete! (watch-service-state-keys st) (watch-key-state-file-key ks)))))
(define (wkey-mu key) (watch-service-state-mu (ws-st (watch-key-state-service (wkey-st key)))))
(register-host-methods! "watch-key"
  (list (cons "isValid" (lambda (k) (jolt-with-mutex (wkey-mu k) (watch-key-state-valid? (wkey-st k)))))
        (cons "watchable" (lambda (k) (watch-key-state-dir (wkey-st k))))
        (cons "cancel" (lambda (k) (jolt-with-mutex (wkey-mu k) (watch-cancel-locked! k)) jolt-nil))
        (cons "pollEvents"
              (lambda (k)
                (let ((evs (jolt-with-mutex (wkey-mu k)
                             (let* ((ks (wkey-st k)) (evs (reverse (watch-key-state-events ks))))
                               (watch-key-state-events-set! ks '())
                               (hashtable-clear! (watch-key-state-last-modify ks))
                               evs))))
                  ((hashtable-ref class-ctors-tbl "ArrayList" #f) (list->cseq evs)))))
        (cons "reset"
              (lambda (k)
                (jolt-with-mutex (wkey-mu k)
                  (let ((ks (wkey-st k)))
                    (when (and (watch-key-state-signalled? ks) (watch-key-state-valid? ks))
                      (if (null? (watch-key-state-events ks))
                          (watch-key-state-signalled?-set! ks #f)
                          (watch-enqueue! (ws-st (watch-key-state-service ks)) k)))
                    (watch-key-state-valid? ks)))))))
(hashtable-set! jhost-tag->fqn "watch-key" "sun.nio.fs.PollingWatchService$PollingWatchKey")
(jch-register-supers! "sun.nio.fs.PollingWatchService$PollingWatchKey" '("java.nio.file.WatchKey"))

;; ---- WatchService -------------------------------------------------------------------
;; take and poll check open first, then wait; a close while waiting is
;; ClosedWatchServiceException, as the JDK's CLOSE_KEY makes it.
(define (watch-dequeue ws timeout)
  (let ((st (ws-st ws)))
    (unless (watch-service-state-open? st) (watch-closed!))
    (let ((r (jolt-cv-wait-interruptibly "WatchService.take"
               (watch-service-state-mu st) (watch-service-state-cv st) timeout
               (lambda (timed-out?)
                 (cond ((not (watch-service-state-open? st)) 'closed)
                       ((pair? (watch-service-state-queue st))
                        (let ((k (car (watch-service-state-queue st))))
                          (watch-service-state-queue-set! st (cdr (watch-service-state-queue st)))
                          k))
                       (timed-out? jolt-nil)
                       (else jolt-cv-again))))))
      (if (eq? r 'closed) (watch-closed!) r))))
(register-host-methods! "watch-service"
  (list (cons "poll" (case-lambda
                       ((ws)
                        (let ((st (ws-st ws)))
                          (jolt-with-mutex (watch-service-state-mu st)
                            (unless (watch-service-state-open? st) (watch-closed!))
                            (let ((q (watch-service-state-queue st)))
                              (if (null? q)
                                  jolt-nil
                                  (begin (watch-service-state-queue-set! st (cdr q)) (car q)))))))
                       ((ws n unit) (watch-dequeue ws (ms->timeout (max 0 (tu-args->ms (list n unit))))))))
        (cons "take" (lambda (ws) (watch-dequeue ws #f)))
        (cons "close" (lambda (ws)
                        (let ((st (ws-st ws)))
                          (jolt-with-mutex (watch-service-state-mu st)
                            (when (watch-service-state-open? st)
                              (watch-service-state-open?-set! st #f)
                              (vector-for-each (lambda (k)
                                                 (watch-unpin! (wkey-st k))
                                                 (watch-key-state-enabled?-set! (wkey-st k) #f)
                                                 (watch-key-state-valid?-set! (wkey-st k) #f))
                                               (hashtable-values (watch-service-state-keys st)))
                              (hashtable-clear! (watch-service-state-keys st))
                              (watch-service-state-queue-set! st '())
                              (watch-changed! st))))
                        jolt-nil))))
(hashtable-set! jhost-tag->fqn "watch-service" "sun.nio.fs.PollingWatchService")
(jch-register-supers! "sun.nio.fs.PollingWatchService" '("java.nio.file.WatchService"))
(jch-register-supers! "java.nio.file.WatchService" '("java.io.Closeable"))
(register-host-methods! "nio-filesystem" (list (cons "newWatchService" new-watch-service)))
(let ((prev jolt-close))
  (set! jolt-close (lambda (x)
                     (if (watch-service? x)
                         (record-method-dispatch x "close" jolt-nil)
                         (prev x))))
  (def-var! "clojure.core" "__close" jolt-close))
