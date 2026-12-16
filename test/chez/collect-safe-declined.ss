;; A collect request its handler declines (host/chez/scheme-adapter-runtime.ss
;; sa-collect-deferred?) ends with no collection. The next request must still
;; deactivate the threads sitting in collect-safe calls on their behalf, or the
;; rendezvous waits for a thread that only its own call returning can bring: a
;; program with a poller or an acceptor blocked in C hung for good. A stalled
;; rendezvous stops every thread that could report it, so a child process ends
;; each one after 3s: a failure prints instead of hanging.
(load-shared-object #f)
(define c-pipe (foreign-procedure "pipe" (void*) int))
(define c-read (foreign-procedure __collect_safe "read" (int void* size_t) ssize_t))
(define c-write (foreign-procedure "write" (int void* size_t) ssize_t))
(define c-system (foreign-procedure "system" (string) int))
(define fds (foreign-alloc 8))
(c-pipe fds)
(define in (foreign-ref 'int fds 0))
(define out (foreign-ref 'int fds 4))
(define buf (foreign-alloc 8))
(define reads 0)
(define (nap ms) (sleep (make-time 'time-duration (* ms 1000000) 0)))
;; bring the reader back to Scheme, where it counts itself in, and into C again
(define (cycle-reader!)
  (let ([before reads])
    (c-write out buf 1)
    (let wait () (when (= reads before) (nap 1) (wait)))
    (nap 50)))

(fork-thread
  (lambda ()
    (let loop ()
      (c-read in buf 1)
      (set! reads (+ reads 1))
      (loop))))
(nap 100)                               ; the reader is in C

(define rounds 5)
(define slow 0)
(do ([i 0 (+ i 1)]) ((= i rounds))
  ;; declined: the reader is counted out for this request, and nothing collected
  (cycle-reader!)
  (collect-request-handler void)
  (collect-rendezvous)
  (cycle-reader!)
  ;; a byte 3s from now, from outside this process's threads, frees a stall
  (c-system (format "(sleep 3; printf x >&~a) </dev/null >/dev/null 2>&1 &" out))
  (collect-request-handler collect)
  (let ([t0 (current-time 'time-monotonic)])
    (collect-rendezvous)
    (let ([d (time-difference (current-time 'time-monotonic) t0)])
      (when (> (+ (time-second d) (/ (time-nanosecond d) 1e9)) 2.0)
        (set! slow (+ slow 1))))))
(if (zero? slow)
    (begin (printf "collect-safe-declined: ~a declined requests, no stall\n" rounds) (exit 0))
    (begin (printf "collect-safe-declined: ~a of ~a collections after a declined request waited for a thread in C\n" slow rounds)
           (exit 1)))
