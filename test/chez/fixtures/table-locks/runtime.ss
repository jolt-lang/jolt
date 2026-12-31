;; Tables for table-lock-check.ss to judge (sh host/chez/table-lock-check.sh). Each one
;; named bad-… can be written by two threads at once, or read while it is, in one of the
;; ways the runtime could do it, and has to be reported; each one named ok-… must not be.
(define mu (make-mutex))
(define other-mu (make-mutex))

(define bad-plain (make-hashtable string-hash string=?))
(define (plain! k) (hashtable-set! bad-plain k #t))

(define ok-plain (make-hashtable string-hash string=?))
(define (ok-plain! k) (jolt-with-mutex mu (hashtable-set! ok-plain k #t)))
(define (ok-plain-ref k) (hashtable-ref ok-plain k #f))

(define ok-boot (make-hashtable string-hash string=?))
(for-each (lambda (k) (hashtable-set! ok-boot k #t)) '("a" "b"))
(define (ok-boot-row! k) (hashtable-set! ok-boot k #t))
(ok-boot-row! "c")

(define bad-two-locks (make-hashtable string-hash string=?))
(define (two-locks-put! k) (jolt-with-mutex mu (hashtable-set! bad-two-locks k #t)))
(define (two-locks-drop! k) (jolt-with-mutex other-mu (hashtable-delete! bad-two-locks k)))

;; a helper its callers take the lock for
(define ok-helper (make-hashtable string-hash string=?))
(define (ok-helper-put!/locked k) (hashtable-set! ok-helper k #t))
(define (ok-helper-put! k) (jolt-with-mutex mu (ok-helper-put!/locked k)))

(define bad-one-caller (make-hashtable string-hash string=?))
(define (one-caller-put!/locked k) (hashtable-set! bad-one-caller k #t))
(define (one-caller-put! k) (jolt-with-mutex mu (one-caller-put!/locked k)))
(define (one-caller-forgets k) (one-caller-put!/locked k))

;; a lock taken and given back by hand
(define ok-by-hand (make-hashtable string-hash string=?))
(define (ok-by-hand! k)
  (jolt-lock! mu)
  (hashtable-set! ok-by-hand k #t)
  (jolt-unlock! mu)
  (when (jolt-lock! mu #f)
    (hashtable-delete! ok-by-hand k)
    (jolt-unlock! mu)))

(define bad-after-unlock (make-hashtable string-hash string=?))
(define (after-unlock! k)
  (jolt-lock! mu)
  (hashtable-ref bad-after-unlock k #f)
  (jolt-unlock! mu)
  (hashtable-set! bad-after-unlock k #t))

;; a procedure that runs its argument under a lock, and a macro that takes one
(define (with-the-lock thunk) (jolt-with-mutex mu (thunk)))
(define ok-runner (make-hashtable string-hash string=?))
(define (ok-runner! k) (with-the-lock (lambda () (hashtable-set! ok-runner k #t))))

(define-syntax with-mu (syntax-rules () ((_ body ...) (jolt-with-mutex mu body ...))))
(define ok-macro (make-hashtable string-hash string=?))
(define (ok-macro! k) (with-mu (hashtable-set! ok-macro k #t)))

(define (runs-it-bare thunk) (thunk))
(define bad-runner (make-hashtable string-hash string=?))
(define (bad-runner! k) (runs-it-bare (lambda () (hashtable-set! bad-runner k #t))))

;; a table handed to a procedure that writes it
(define (put-in! table lock k) (jolt-with-mutex lock (hashtable-set! table k #t)))
(define ok-handed (make-hashtable string-hash string=?))
(define (ok-handed! k) (put-in! ok-handed mu k))

(define (put-in-bare! table k) (hashtable-set! table k #t))
(define bad-handed (make-hashtable string-hash string=?))
(define (bad-handed! k) (put-in-bare! bad-handed k))

;; a closure made under the lock and called after it is given back
(define bad-kept (make-hashtable string-hash string=?))
(define (kept k) (jolt-with-mutex mu (lambda () (hashtable-set! bad-kept k #t))))

;; a table only the closure over it can reach
(define bad-let-bound
  (let ((seen (make-hashtable string-hash string=?)))
    (lambda (k) (hashtable-set! seen k #t))))

;; read by address, which a resize moves
(define bad-identity-read (make-weak-eq-hashtable))
(define (identity-put! k) (jolt-with-mutex mu (hashtable-set! bad-identity-read k #t)))
(define (identity-get k) (hashtable-ref bad-identity-read k #f))

(define ok-looks-again (make-weak-eq-hashtable))
(define (ok-looks-again! k)
  (or (hashtable-ref ok-looks-again k #f)
      (jolt-with-mutex mu
        (or (hashtable-ref ok-looks-again k #f)
            (begin (hashtable-set! ok-looks-again k #t) #t)))))

;; called at boot here, and by code the compiler emits (compiler.clj)
(define bad-emitted (make-hashtable string-hash string=?))
(define (emitted-register! k) (hashtable-set! bad-emitted k #t))
(emitted-register! "a")

(define bad-lazy (make-hashtable string-hash string=?))
(define (lazy-row! k) (jolt-with-mutex mu (hashtable-set! bad-lazy k #t)))
(define ok-lazy (make-hashtable string-hash string=?))
(define (ok-lazy-row! k) (jolt-with-mutex lazy-shims-mu (hashtable-set! ok-lazy k #t)))
(lazy-load "test/chez/fixtures/table-locks/lazy.ss")
