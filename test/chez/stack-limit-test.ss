;; test/chez/stack-limit-test.ss — the stack depth limit (rt.ss
;; jolt-install-stack-limit!, the adapter's sa-current-stack-bytes and
;; sa-gc-install-after-rendezvous!). Run:
;;   chez --script test/chez/stack-limit-test.ss   (wired into `make stacklimit`)
;;
;; The pieces a process-level run cannot reach on every host: JOLT_STACK_LIMIT's
;; parser, the default's precedence (RLIMIT_AS, then RLIMIT_DATA, then physical
;; RAM; macOS refuses `ulimit -v` and `ulimit -d`, so only Linux can drive the
;; real thing from a shell), and that the measurement tracks depth. The
;; end-to-end behaviour (the throw, its class, catching it, carrying on after)
;; is test/stack_limit_test.clj, run against the binary by the same gate.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

;; --- 1. JOLT_STACK_LIMIT's spelling ------------------------------------------
(printf "== 1. parsing ==\n")
(for-each
  (lambda (c)
    (let ((got (jolt-stack-limit-parse (car c))))
      (ok (format "1. ~s -> ~s (got ~s)" (car c) (cdr c) got) (equal? got (cdr c)))))
  `(("1048576" . 1048576)
    ("64k" . 65536) ("64K" . 65536)
    ("512m" . 536870912) ("512M" . 536870912)
    ("2g" . 2147483648) ("2G" . 2147483648)
    ;; off, the spellings JOLT_MAX_HEAP takes plus -1
    ("-1" . off) ("0" . off) ("off" . off) ("OFF" . off) ("none" . off) ("None" . off)
    ;; everything else is a configuration error, refused by name at startup
    ("" . #f) ("abc" . #f) ("0m" . #f) ("-2" . #f) ("-1m" . #f)
    ("1.5g" . #f) ("12x" . #f) ("m" . #f) ("2gb" . #f) (" 2g" . #f) ("offf" . #f)))

;; --- 2. the default: an eighth of the heap ceiling or memory limit, 64MB to 1GB --
(printf "== 2. default precedence ==\n")
(define mib (* 1024 1024))
(define gib (* 1024 mib))
(ok "2-. an eighth of the base, up to 1GB"
    (and (= (jolt-stack-limit-default (* 2 gib) #f #f #f) (* 256 mib))
         (= (jolt-stack-limit-default (* 4 gib) #f #f #f) (* 512 mib))
         (= (jolt-stack-limit-default (* 8 gib) #f #f #f) gib)
         (= (jolt-stack-limit-default (* 64 gib) #f #f #f) gib)))
(ok "2-'. never under 64MB, unless 80% of the base is"
    (and (= (jolt-stack-limit-default (* 256 mib) #f #f #f) (* 64 mib))
         (= (jolt-stack-limit-default (* 80 mib) #f #f #f) (* 64 mib))
         (= (jolt-stack-limit-default (* 40 mib) #f #f #f) (* 32 mib))))
(ok "2a. a heap ceiling wins over every rlimit and RAM"
    (= (jolt-stack-limit-default (* 2 gib) (* 7 gib) (* 4 gib) (* 6 gib)) (* 256 mib)))
(ok "2b. no ceiling: RLIMIT_AS wins over RLIMIT_DATA and RAM"
    (= (jolt-stack-limit-default #f (* 6 gib) (* 4 gib) (* 2 gib)) (* 768 mib)))
(ok "2c. RLIMIT_DATA when RLIMIT_AS is unlimited"
    (= (jolt-stack-limit-default #f #f (* 4 gib) (* 2 gib)) (* 512 mib)))
(ok "2d. physical RAM when neither rlimit is set"
    (= (jolt-stack-limit-default #f #f #f (* 6 gib)) (* 768 mib)))
(ok "2e. nothing readable: 256MB"
    (= (jolt-stack-limit-default #f #f #f #f) (* 256 mib)))
(ok "2e'. an exact integer, floored"
    (eqv? (jolt-stack-limit-default 1001 #f #f #f) 800))

;; The default follows the heap ceiling actually in force, whichever of the two
;; is installed first: the stack limit's default is recomputed when the
;; collector policy installs or drops its ceiling.
(define saved-ceiling jolt-heap-ceiling-bytes)
(define saved-installed jolt-gc-policy-installed?)
;; no collector policy (source mode): the base is the ceiling a built program
;; would get, never physical RAM
(set! jolt-gc-policy-installed? #f)
(jolt-stack-limit-install-default!)
(ok (format "2l. no policy installed: from the default ceiling (~a)" (jolt-stack-limit))
    (equal? (jolt-stack-limit)
            (jolt-stack-limit-default (heap-ceiling-wanted) (jolt-rlimit-bytes 'as)
                                      (jolt-rlimit-bytes 'data) (heap-phys-from-sysconf))))
(set! jolt-gc-policy-installed? #t)
(set! jolt-heap-ceiling-bytes #f)
(jolt-stack-limit-install-default!)
(define no-ceiling-default (jolt-stack-limit))
(set! jolt-heap-ceiling-bytes (* 1 gib))
(jolt-stack-limit-heap-ceiling-changed!)
(ok (format "2i. a ceiling installed after the stack limit is seen (~a)" (jolt-stack-limit))
    (= (jolt-stack-limit) (* 128 mib)))
(set! jolt-heap-ceiling-bytes #f)
(jolt-stack-limit-heap-ceiling-changed!)
(ok "2j. and a dropped one falls back to the memory limit"
    (equal? (jolt-stack-limit) no-ceiling-default))
(jolt-stack-limit-set! (* 64 1024 1024))
(set! jolt-heap-ceiling-bytes (* 1 gib))
(jolt-stack-limit-heap-ceiling-changed!)
(ok "2k. an explicit limit is not replaced by the ceiling's default"
    (= (jolt-stack-limit) (* 64 1024 1024)))
(set! jolt-heap-ceiling-bytes saved-ceiling)
(set! jolt-gc-policy-installed? saved-installed)

;; The real readings on this host: each an exact positive integer or #f.
(define (reading? x) (or (not x) (and (exact? x) (integer? x) (> x 0))))
(ok "2f. RLIMIT_AS reads as bytes or #f" (reading? (jolt-rlimit-bytes 'as)))
(ok "2g. RLIMIT_DATA reads as bytes or #f" (reading? (jolt-rlimit-bytes 'data)))
(ok "2h. the default on this host is a number (physical RAM is readable)"
    (let ((d (jolt-stack-limit-default #f (jolt-rlimit-bytes 'as) (jolt-rlimit-bytes 'data)
                                       (heap-phys-from-sysconf))))
      (and (exact? d) (> d 0))))

;; --- 3. the measurement follows depth -----------------------------------------
(printf "== 3. measurement ==\n")
(define (depth-probe n)
  (if (= n 0)
      (sa-current-stack-bytes)
      (let ((r (depth-probe (- n 1)))) r)))
(let ((shallow (sa-current-stack-bytes))
      (deep (depth-probe 1000000)))
  (ok (format "3a. a 1M-frame recursion measures deeper (~a -> ~a bytes)" shallow deep)
      (and (integer? shallow) (integer? deep) (> (- deep shallow) (* 4 1024 1024)))))
;; the memo: the same depth read twice answers the same, and a read after the
;; recursion returned is back near the start
(let* ((a (depth-probe 200000)) (b (depth-probe 200000)) (c (sa-current-stack-bytes)))
  ;; within a segment: where the splits fall can differ between two runs
  (ok (format "3b. repeatable (~a, ~a)" a b) (< (abs (- a b)) 65536))
  (ok (format "3c. unwound (~a)" c) (< c (quotient a 2))))

;; a one-shot continuation that returned normally is reused by the next
;; call/1cc with a new link and length, so the memo's segment identity alone
;; does not vouch for its total: a memo naming this very segment with another
;; link must be walked past, not added
(let ((m (call/1cc
           (lambda (k)
             (let ((top (#%$current-stack-link)))
               (sa-stack-memo (weak-cons top (vector 1000000000 (weak-cons 'elsewhere #f)
                                                     (#%$continuation-stack-clength top)
                                                     (sa-segment-words top))))
               (sa-current-stack-bytes))))))
  (ok (format "3d. a memo whose segment was relinked is not trusted (~a)" m)
      (< m (* 1024 1024))))

;; A parked fiber's stack ends in the one-shot continuation it left by. That one
;; is used, and a collection copies it without its link, leaving whatever was in
;; that memory, so a walk has to stop there. BODY runs on such a stack, with the
;; answer going out by DONE. No collection comes in between: the link then still
;; leads to the stack below, and following it shows every time.
(define (on-parked-stack body)
  (let ((parked #f))
    (parameterize ((collect-request-handler void))
      (call/cc
        (lambda (done)
          (call/1cc
            (lambda (leave)
              (call/1cc (lambda (k) (set! parked k) (leave #f)))
              (done (body))))
          (parked #f))))))
(define (chain-end)
  (let loop ((k (#%$current-stack-link)))
    (cond ((eq? k #%$null-continuation) 'bottom)
          ((fx<? (#%$continuation-stack-length k) 0) 'used)
          (else (loop (#%$continuation-link k))))))
(ok "3h. the stack of a parked fiber ends in a used continuation"
    (eq? 'used (on-parked-stack chain-end)))
(let ((below (depth-probe 200000))
      (m (let deep ((n 200000))
           (if (= n 0)
               (begin (sa-stack-memo #f) (on-parked-stack sa-current-stack-bytes))
               (let ((r (deep (- n 1)))) r)))))
  (ok (format "3i. what is below it isn't counted (~a against ~a)" m below)
      (and (integer? m) (< m (* 256 1024)) (> below (* 1024 1024)))))

;; A try's call/1cc reserves headroom, then loses it to a call/cc at depth: both
;; count for what they hold, not for the few bytes of frames in them.
(define probe-k #f)                      ; k has to escape, or Chez drops the call/cc
(define (try-probe n at-bottom)
  (if (= n 0)
      (at-bottom)
      (let ((r (call/1cc (lambda (k) (jolt-guard-body k (try-probe (- n 1) at-bottom)))))) r)))
;; no collection meanwhile: one takes the headroom from the trys already there
(parameterize ((collect-request-handler void))
 (let* ((base (sa-current-stack-bytes))
       (roomy (- (try-probe 10000 sa-current-stack-bytes) base))
       (bare (- (try-probe 10000 (lambda () (call/cc (lambda (k) (set! probe-k k) (sa-current-stack-bytes))))) base))
       ;; the memo was made while the headroom was there
       (memo (- (try-probe 10000 (lambda ()
                                   (sa-current-stack-bytes)
                                   (call/cc (lambda (k) (set! probe-k k) (sa-current-stack-bytes)))))
                base)))
  (set! probe-k #f)
  (ok (format "3e. nested trys count their headroom (~a bytes a level)" (quotient roomy 10000))
      (> roomy (* 10000 2000)))
  (ok (format "3f. ...and without it their continuations and handlers (~a)" (quotient bare 10000))
      (< (* 10000 192) bare (* 10000 1000)))
  (ok (format "3g. a memo from before the headroom went is not trusted (~a against ~a)" memo bare)
      (< (abs (- memo bare)) (* 64 1024)))))

;; --- 4. enforcement, in process -------------------------------------------------
(printf "== 4. enforcement ==\n")
(define (runaway n) (+ 1 (runaway n)))
(define (caught-class thunk)
  (guard (e (#t (let ((v (jolt-unwrap-throw e)))
                    (if (jolt-ex-info-record? v) (jolt-ex-info-record-class-name v) v))))
    (thunk)
    'returned))
(jolt-stack-limit-set! (* 32 1024 1024))
(ok "4a. installed" (= (jolt-stack-limit) (* 32 1024 1024)))
(let ((c (caught-class (lambda () (runaway 1)))))
  (ok (format "4b. runaway recursion raises StackOverflowError (got ~s)" c)
      (equal? c "java.lang.StackOverflowError")))
(let ((c (caught-class (lambda () (runaway 1)))))
  (ok (format "4c. and again after the first unwound (got ~s)" c)
      (equal? c "java.lang.StackOverflowError")))
(ok "4d. ordinary depth still works under the limit" (= 100000 (let d ((n 100000)) (if (= n 0) 0 (+ 1 (d (- n 1)))))))
(jolt-stack-limit-set! #f)
(ok "4e. disabled" (not (jolt-stack-limit)))
(ok "4f. disabled: a recursion past the old limit completes"
    (= 3000000 (let d ((n 3000000)) (if (= n 0) 0 (+ 1 (d (- n 1)))))))

;; 4g. The error can land while a try is being left: its winder is off the chain and
;; the winder's exit, which puts the handler stack back, has not run. The try's own
;; handler takes it then, and its rethrow has to reach the next one out. It came back
;; to the same handler for ever. The body here leaves the chains in that state.
(let* ((v (make-jolt-ex-info-record "java.lang.StackOverflowError" "x" jolt-nil jolt-nil 0))
       (inner 0)
       (r (call/1cc
            (lambda (k0)
              (jolt-guard-body k0
                (let ((r (call/1cc
                           (lambda (k)
                             (jolt-guard-body k
                               (begin (sa-winders-set! (cdr (sa-winders)))
                                      (jolt-throw v)))))))
                  (set! inner (+ inner 1))
                  (if (< inner 5) (jolt-throw (jolt-unwrap-throw (jolt-caught-val r))) 'looped)))))))
  (ok (format "4g. a throw while a try is being left reaches the outer one (inner caught ~a)" inner)
      (and (= inner 1) (jolt-caught? r) (eq? v (jolt-unwrap-throw (jolt-caught-val r))))))

(printf "\n~a checks, ~a failed\n" total fails)
(when (> fails 0) (exit 1))
(printf "stack-limit gate: PASS\n")
