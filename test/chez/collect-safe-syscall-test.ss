;; test/chez/collect-safe-syscall-test.ss — libc calls that can block do not
;; hold up the stop-the-world collector, and still report their own errno.
;; Run: chez --script test/chez/collect-safe-syscall-test.ss (in `make fibers`).
;;
;; A plain foreign call keeps its thread active for the collector until C
;; returns, so one blocked call (open(2) of a FIFO with no writer, any path call
;; on a dead network filesystem, a slow fsync) made every collection wait for
;; it, and every thread with it. These calls are bound with
;; jolt-foreign-proc-collect-safe (rt.ss):
;;   1. an open blocked on a FIFO lets a collection through
;;   2. errno is the call's own while collections run during the calls
;;   3. a caller's buffer is filled (stat through an immobile copy)
;;   4. no path call in io.ss / nio-file.ss / process.ss is bound plain again

(import (chezscheme))
(load "host/chez/gate-boot.ss")
(define (ev s) (jolt-compile-eval s "user"))

(define total 0)
(define fails 0)
(define (ok label v)
  (set! total (+ total 1))
  (if v
      (printf "  ok   ~a\n" label)
      (begin (set! fails (+ fails 1)) (printf "  FAIL ~a\n" label))))
(define (now-ms)
  (let ((t (current-time 'time-monotonic)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
(define (pause ms) (sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(when (eq? (sa-os-family) 'windows)
  (printf "collect-safe-syscall-test: SKIP (POSIX calls)\n")
  (exit 0))

(define dir (format "/tmp/collect-safe-test-~a-~a" (now-ms) (random 1000000)))
(mkdir dir)
(define O-RDONLY 0)
(define O-RDWR 2)
(define c-mkfifo (jolt-foreign-proc-safe "mkfifo" '(string int) 'int))
(define c-close (jolt-foreign-proc-safe "close" '(int) 'int))

;; --- 1. a blocked open ----------------------------------------------------------
(printf "\n== 1. an open blocked on a FIFO lets a collection through ==\n")
(define fifo (string-append dir "/fifo"))
(ok "1a. mkfifo" (= 0 (c-mkfifo fifo #o600)))
(define reader-fd #f)
(define reader-err #f)
;; c-fc-open is FileChannel/Files' open(2): blocks until a writer opens the FIFO
(fork-thread
 (lambda ()
   (let-values (((fd err) (io-call+errno (c-fc-open fifo O-RDONLY 0))))
     (set! reader-err err)
     (set! reader-fd fd))))
(pause 150)                             ; the reader is inside open(2) by now
(ok "1b. the reader is still blocked" (not reader-fd))
;; With a plain open the collection below waits for the reader, which waits for
;; a writer, and no thread of this process can open one: any of them would stop
;; in the same collection. So another process opens it after 3 s, so a failing
;; run ends. O_RDWR on a FIFO does not block, whether or not a reader remains.
(define writer-fd #f)
(system (format "(sleep 3; exec 3<>'~a') >/dev/null 2>&1 &" fifo))
(define gc-start (now-ms))
(collect-rendezvous)
(define gc-ms (- (now-ms) gc-start))
(ok (format "1c. a collection during the blocked open finished in ~ams" gc-ms) (< gc-ms 1000))
(set! writer-fd (c-fc-open fifo O-RDWR 0))   ; never blocks, and lets the reader through
(let wait ((n 0)) (when (and (not reader-fd) (< n 400)) (pause 5) (wait (+ n 1))))
(ok (format "1d. the reader's open returned (fd ~a)" reader-fd) (and reader-fd (>= reader-fd 0)))
(when (and reader-fd (>= reader-fd 0)) (c-close reader-fd))
(when (and writer-fd (>= writer-fd 0)) (c-close writer-fd))

;; --- 2. errno ---------------------------------------------------------------------
(printf "\n== 2. errno is the call's own while collections run ==\n")
;; A collection can land inside a collect-safe call, and the thread rejoins it
;; on the way back, running libc code that can overwrite errno. Another thread
;; allocates hard so collections keep coming while this one fails on purpose.
;; This passes on macOS with the macro's errno restore taken out too (no
;; clobber in 40000 calls there), so it guards the plumbing rather than proving
;; the restore; the restore is there because Chez documents __errno for exactly
;; this, and #1529 lost errno the same way on the allocation path.
(define churn? #t)
(define churner
  (fork-thread (lambda () (let loop () (when churn? (make-vector 4096) (loop))))))
(define missing (string-append dir "/missing/x"))
(define wrong
  (let loop ((i 0) (wrong 0))
    (if (= i 20000)
        wrong
        (let-values (((r1 e1) (io-call+errno (c-mkdir dir #o755)))
                     ((r2 e2) (io-call+errno (c-access missing 0))))
          (loop (+ i 1)
                (+ wrong
                   (if (and (= r1 -1) (= e1 17)) 0 1)      ; EEXIST
                   (if (and (= r2 -1) (= e2 2)) 0 1)))))))  ; ENOENT
(set! churn? #f)
(ok (format "2a. 40000 failing calls, ~a with the wrong errno" wrong) (= wrong 0))

;; --- 3. buffers -------------------------------------------------------------------
(printf "\n== 3. a caller's buffer is filled ==\n")
(ok "3a. File.isDirectory reads the stat buffer"
    (eq? #t (ev (format "(.isDirectory (java.io.File. ~s))" dir))))
(ok "3b. File.length reads the stat buffer"
    (begin (call-with-output-file (string-append dir "/f") (lambda (p) (display "12345" p)))
           (equal? 5 (ev (format "(.length (java.io.File. ~s))" (string-append dir "/f"))))))
(ok "3c. Files/readSymbolicLink fills readlink's buffer"
    (begin (ev (format "(java.nio.file.Files/createSymbolicLink (java.nio.file.Path/of ~s (into-array String [])) (java.nio.file.Path/of \"f\" (into-array String [])) (into-array java.nio.file.attribute.FileAttribute []))"
                       (string-append dir "/l")))
           (equal? "f" (ev (format "(str (java.nio.file.Files/readSymbolicLink (java.nio.file.Path/of ~s (into-array String []))))"
                                   (string-append dir "/l"))))))

;; --- 4. the bindings --------------------------------------------------------------
(printf "\n== 4. no path call is bound plain ==\n")
;; A plain binding with a `string` argument is a path call that blocks the
;; collector while it waits; jolt-foreign-proc-collect-safe takes the path as
;; `cstring`. posix_spawn and the spawn-actions chdir stay plain: they run on
;; the forking thread before the child exists, and Chez refuses a `string`
;; argument to a collect-safe call, so binding them collect-safe needs their
;; argument vectors in foreign memory first.
(define allowed '("posix_spawn" "posix_spawn_file_actions_addchdir_np"))
(define (file->lines f)
  (call-with-input-file f
    (lambda (p) (let loop ((acc '())) (let ((l (get-line p))) (if (eof-object? l) (reverse acc) (loop (cons l acc))))))))
(define (contains? hay needle)
  (let ((n (string-length hay)) (m (string-length needle)))
    (let loop ((i 0))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring hay i (+ i m)) needle) #t)
            (else (loop (+ i 1)))))))
(define (quoted-name line)
  (let loop ((cs (string->list line)) (in #f) (acc '()))
    (cond ((null? cs) #f)
          ((char=? (car cs) #\")
           (if in (list->string (reverse acc)) (loop (cdr cs) #t '())))
          (in (loop (cdr cs) #t (cons (car cs) acc)))
          (else (loop (cdr cs) #f acc)))))
(define plain-path-bindings
  (apply append
         (map (lambda (f)
                (let loop ((ls (file->lines f)) (n 1) (acc '()))
                  (if (null? ls)
                      (reverse acc)
                      (let ((l (car ls)))
                        (loop (cdr ls) (+ n 1)
                              (if (and (or (contains? l "(jolt-foreign-proc-safe")
                                           (contains? l "(jolt-foreign-proc-blocking"))
                                       (contains? l "'(")
                                       (let ((args (substring l (let find ((i 0)) (if (contains? (substring l 0 (+ i 2)) "'(") i (find (+ i 1)))) (string-length l))))
                                         (or (contains? args "'(string ") (contains? args " string ")
                                             (contains? args " string)")))
                                       (not (member (quoted-name l) allowed)))
                                  (cons (format "~a:~a ~a" f n (quoted-name l)) acc)
                                  acc))))))
              '("host/chez/java/io.ss" "host/chez/java/nio-file.ss" "host/chez/java/process.ss"))))
(for-each (lambda (b) (printf "       plain: ~a\n" b)) plain-path-bindings)
(ok "4a. every path call in io/nio-file/process is collect-safe" (null? plain-path-bindings))
(define (bound-collect-safe? f name)
  (let loop ((ls (file->lines f)))
    (and (pair? ls)
         (or (and (contains? (car ls) "(jolt-foreign-proc-collect-safe")
                  (contains? (car ls) (string-append "\"" name "\"")))
             (loop (cdr ls))))))
;; collect-safe calls whose errno is read: the macro is what keeps it theirs
(ok "4b. fsync, the lock wait and the pipe pump read their errno through the macro"
    (and (bound-collect-safe? "host/chez/java/nio-file.ss" "fsync")
         (bound-collect-safe? "host/chez/java/nio-file.ss" "fcntl")
         (bound-collect-safe? "host/chez/java/process.ss" "read")
         (bound-collect-safe? "host/chez/java/process.ss" "write")))

(system (format "rm -rf '~a'" dir))
(printf "\ncollect-safe-syscall-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "collect-safe-syscall-test: PASS — blocking calls let the collector run\n") (exit 0))
    (exit 1))
