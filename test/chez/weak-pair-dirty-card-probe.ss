;; A dirty card of old weak pairs whose referents a collection marks in place
;; into two different generations keeps the younger one in its dirty byte
;; (chez-patches/0017; jolt-lang/jolt#2266).
;;
;; resweep_dirty_weak_pairs assigned the card's youngest generation for a car
;; marked in place, where its other arms take the minimum. Here even pairs
;; point at strings in generation 2 and odd pairs at strings in generation 3,
;; on the same cards, and (collect 3 1 4) marks the first into 3 and the second
;; into 4: an unpatched kernel records 4 (the pairs' own generation, so the card
;; reads clean), the next collection of generation 3 skips it, and the even cars
;; are never redirected or broken when their strings move or die. In jolt that
;; was the string hash cache's admission buckets pointing into freed segments.
;;
;; The heap verifier checks the cards after the collection, and aborts the
;; process with "!!! INVALID dirty byte" lines when one under-records.
(define n 4000)
(define (strings k)
  (let ([v (make-vector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) v)
      (vector-set! v i (make-string 24 (integer->char (+ 65 k)))))))
(in-place-minimum-generation 2)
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
;; the cars still name their strings
(do ([i 0 (fx+ i 1)]) ((fx= i n))
  (unless (eq? (car (vector-ref pairs i)) (vector-ref (if (fxeven? i) younger older) i))
    (printf "weak-pair-dirty-card: FAIL: pair ~a lost its car\n" i)
    (exit 1)))
(display "weak-pair-dirty-card: OK\n")
