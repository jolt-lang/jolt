;; A dirty card of old weak pairs or ephemerons records the youngest generation
;; any of its cars or cdrs reaches after a collection (chez-patches/0017;
;; jolt-lang/jolt#2266).
;;
;; Chez 10.4.1 under-recorded it in two places, and a collection of the missed
;; generation then skipped the card, so the car was neither redirected when its
;; object moved nor broken when it died, and was left pointing into a freed
;; segment. In jolt that was the string hash cache's admission buckets.
;;
;;  weak pairs   resweep_dirty_weak_pairs assigned the card's youngest for a car
;;               marked in place. Even pairs point at strings in generation 2,
;;               odd pairs at strings in generation 3, on the same cards, and
;;               (collect 3 1 4) marks the first into 3 and the second into 4:
;;               the card recorded 4, its own generation, so it read clean.
;;  ephemerons   check_dirty_ephemeron counted only the value when the key was
;;               already reached. Young keys held in a stack frame are forwarded
;;               before the dirty cards are swept, and with an immediate value
;;               the card read clean.
;;
;; Chez's heap verifier checks every card after each collection here, and aborts
;; the process with "!!! INVALID dirty byte" lines at one that under-records.
(define n 4000)
(define (strings k)
  (let ([v (make-vector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) v)
      (vector-set! v i (make-string 24 (integer->char (+ 65 k)))))))
(define (fail what i)
  (printf "dirty-card-youngest: FAIL: ~a ~a lost its car\n" what i)
  (exit 1))
(in-place-minimum-generation 2)

;; weak pairs
(define pairs
  (let ([v (make-vector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) v) (vector-set! v i (weak-cons #f i)))))
(collect 0 1) (collect 1 2) (collect 2 3) (collect 3 4)
(define older (strings 1))
(collect 0 1) (collect 1 2) (collect 2 3)
(define younger (strings 0))
(collect 0 1) (collect 1 2)
(do ([i 0 (fx+ i 1)]) ((fx= i n))
  (set-car! (vector-ref pairs i) (vector-ref (if (fxeven? i) younger older) i)))
(#%$enable-check-heap #t)
(collect 3 1 4)
(collect 0 1 1)
(#%$enable-check-heap #f)
(do ([i 0 (fx+ i 1)]) ((fx= i n))
  (unless (eq? (car (vector-ref pairs i)) (vector-ref (if (fxeven? i) younger older) i))
    (fail "weak pair" i)))

;; ephemerons
(define ephs
  (let ([v (make-vector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) v) (vector-set! v i (ephemeron-cons #f i)))))
(collect 0 1) (collect 1 2) (collect 2 3) (collect 3 4)
(define (with-keys k0 k1 k2 k3)
  (define (key i) (case (fxand i 3) [(0) k0] [(1) k1] [(2) k2] [else k3]))
  (do ([i 0 (fx+ i 1)]) ((fx= i n)) (set-car! (vector-ref ephs i) (key i)))
  (#%$enable-check-heap #t)
  (collect 0 1 1)
  (collect 1 1 2)
  (collect 0 1 1)
  (#%$enable-check-heap #f)
  (do ([i 0 (fx+ i 1)]) ((fx= i n))
    (unless (eq? (car (vector-ref ephs i)) (key i)) (fail "ephemeron" i)))
  ;; the keys stay live in this frame across the collections
  (list k0 k1 k2 k3))
(with-keys (make-string 24 #\a) (make-string 24 #\b) (make-string 24 #\c) (make-string 24 #\d))

(display "dirty-card-youngest: OK\n")
