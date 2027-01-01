;; An unhinted method call allocates the call-site argument vector and, at
;; most, one Scheme list of those arguments — never a seq walk per arm.
;;
;; record-method-dispatch walks the registered arms in priority order and each
;; arm answers or 'passes. An arm that converted the rest args BEFORE testing
;; whether the receiver was its own (seq->list: a cseq plus a cons per arg)
;; charged every receiver below it for the conversion: a 2-arg (.region m a b)
;; on a Matcher — priority 42, under the dotform arm at 30 — allocated 576
;; bytes in dispatch alone, before the method ran. standard-clojure-style's
;; parser makes 18k such calls per 78 KB file. Bytes are deterministic where
;; nanoseconds are not, so the invariant is a byte ceiling per call, measured
;; over many calls in one process.
;;   chez --script test/chez/method-dispatch-alloc-test.ss
(import (chezscheme))
(load "host/chez/rt.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define n 200000)
(define (bytes-per thunk)
  (thunk)
  (let ((b0 (sstats-bytes (statistics))))
    (do ((i 0 (fx+ i 1))) ((fx= i n)) (thunk))
    (quotient (- (sstats-bytes (statistics)) b0) n)))

(define txt (make-string 4096 #\a))
(define m (jolt-re-matcher (jolt-regex "^a+") txt))
(define args2 (jolt-vector 0 100))

;; what the call site itself pays: the argument vector
(define site (bytes-per (lambda () (jolt-vector 0 100))))
(define region (bytes-per (lambda () (record-method-dispatch m "region" (jolt-vector 0 100)))))
(define region-count (bytes-per (lambda () (record-method-dispatch m "regionStart" jolt-nil))))
(printf "bytes/call: arg vector ~a, .region ~a, .regionStart ~a\n" site region region-count)

(ok ".region on a Matcher allocates the arg vector plus at most one arg list (<= site + 64)"
    (<= region (+ site 64)))
(ok "a no-arg method on a late-arm receiver allocates nothing in dispatch"
    (= region-count 0))
;; the arms still answer
(ok ".region set the region"
    (and (record-method-dispatch m "region" (jolt-vector 3 100))
         (= 3 (record-method-dispatch m "regionStart" jolt-nil))))

;; The regex arm sits right after strings, so a Matcher call no longer walks the
;; arms that only ever pass on one (stream, dotform, date, file). Nanoseconds are
;; not a gate, so pin the order, and that what used to reach the arm late —
;; a dashed name, an unknown method — still fails the same way early.
(ok "the regex arm is tried before every arm that passes on a Matcher"
    (< arm-priority-string arm-priority-regex
       (min arm-priority-stream arm-priority-dotform arm-priority-date arm-priority-file)))
(define (failure thunk)
  (guard (e (#t (record-method-dispatch e "getMessage" jolt-nil))) (thunk) #f))
(ok "a dashed field read on a Matcher is still No matching field"
    (equal? (failure (lambda () (record-method-dispatch m "-foo" jolt-nil)))
            "No matching field found: foo for class java.util.regex.Matcher"))
(ok "an unknown Matcher method still misses"
    (string? (failure (lambda () (record-method-dispatch m "nope" jolt-nil)))))

;; A fn is no collection: its methods answer with none of a collection's tests asked,
;; which made (.run f) a third dearer.
(define coll-tests 0)
(define coll-test dot-coll?)
(set! dot-coll? (lambda (x) (set! coll-tests (fx+ coll-tests 1)) (coll-test x)))
(define fn2 (lambda args (length args)))
(ok "a fn's own methods answer"
    (equal? (list (record-method-dispatch fn2 "invoke" args2)
                  (record-method-dispatch fn2 "applyTo" (jolt-vector args2))
                  (record-method-dispatch fn2 "compare" args2)
                  (record-method-dispatch fn2 "call" jolt-nil)
                  (record-method-dispatch fn2 "run" jolt-nil))
            (list 2 2 2 0 jolt-nil)))
(ok "a fn's own methods ask no collection test" (= coll-tests 0))
(set! dot-coll? coll-test)

;; A resolved call casts an argument for an array parameter by the array's kind. The general
;; cast builds the name of the array's class first, which cost more than Arrays/copyOf did.
(define longs (make-jolt-array (fxvector 1 2) 'long))
(define (cast-bytes kind to x) (bytes-per (lambda () (jolt-checkcast-kind kind to x))))
(ok "the cast to an array parameter allocates nothing, for a String[] as an Object[] too"
    (equal? '(0 0 0)
            (list (cast-bytes 'long "[J" longs)
                  (cast-bytes 'object "[Ljava.lang.Object;" (make-jolt-array (vector 1) 'object))
                  (cast-bytes 'object "[Ljava.lang.Object;" (make-jolt-array (vector "a") "java.lang.String")))))
(ok "...and refuses an array of primitives for an Object[]"
    (string? (failure (lambda () (jolt-checkcast-kind 'object "[Ljava.lang.Object;" longs)))))

(printf "method-dispatch-alloc: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
