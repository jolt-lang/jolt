;; hash-js-parity.scm — inputs for host/gambit/hash-js-parity.sh.
;;
;; hasheq.ss's hot hash entry points have a JS body on the js target and the
;; Scheme body everywhere else (on-js-target). Nothing but a gsc -target js
;; compile ever runs the JS bodies, so the driver loads the hash section of
;; hasheq.ss with this file once under gsi (the Scheme bodies, which gambitcheck
;; pins against the Chez build) and once compiled to js under node, and diffs
;; the two outputs. Each line is an entry point and its answers on one input.

(define (jolt-nil? x) #f)
(define (show tag v) (write (cons tag v)) (newline))

;; edges of the js fixnum (30-bit) and of int32/uint32, longs, bignums, and a
;; spread of int32s from a fixed LCG
(define ints
  (append (list 0 1 -1 2 7 31 -31 255 65535 65536 #x1FFFFFFF (- #x20000000) #x20000000
                #x7FFFFFFF (- #x80000000) #x80000000 #xFFFFFFFF #x100000000 123456789
                -987654321 (expt 2 40) (- (expt 2 40)) (expt 2 62) (expt 2 70))
          (let loop ((i 0) (x 17) (acc '()))
            (if (= i 200) acc
                (loop (+ i 1) (modulo (+ (* x 1103515245) 12345) 4294967296)
                      (cons (- x 2147483648) acc))))))

;; empty, odd and even lengths, astral chars (a surrogate pair in Java), U+10FFFF
(define strs
  (list "" "a" "ab" "abc" "clojure.core" "map" "some-long-keyword-name-here" "ns/x"
        (string #\a (integer->char #x1F600) #\b) (string (integer->char #x1F600))
        (string (integer->char #xE9) #\x (integer->char #x10FFFF))))

(for-each
 (lambda (i)
   (show 'mix-k1 (list i (murmur3-mix-k1 i)))
   (show 'mix-h1 (list i (murmur3-mix-h1 i 12345) (murmur3-mix-h1 -77 i)))
   (show 'fmix (list i (murmur3-fmix i 4) (murmur3-fmix i 8)))
   (show 'hash-int (list i (murmur3-hash-int i)))
   (show 'hash-long (list i (murmur3-hash-long i)))
   (show 'mix-coll-hash (list i (mix-coll-hash i 3)))
   (show 'hash-combine (list i (hash-combine i 99) (hash-combine -5 i))))
 ints)

;; the fixnum entry points: on js fewer of the inputs are fixnums, so the driver
;; checks these rows are a subset of gsi's rather than equal to them
(for-each
 (lambda (i)
   (if (fixnum? i)
       (show 'fixnum (list i (murmur3-hash-fixnum-u32 i) (murmur3-hash-long-flat i)))))
 ints)

;; strings print differently on the two hosts, so they are numbered
(let loop ((k 0) (ss strs))
  (when (pair? ss)
    (let ((s (car ss)))
      (show 'string (list k (java-string-hashcode s) (murmur3-hash-unencoded-chars s)
                          (compute-keyword-hasheq #f s) (compute-keyword-hasheq "user" s)
                          (compute-symbol-hasheq '() s) (compute-symbol-hasheq "clojure.core" s))))
    (loop (+ k 1) (cdr ss))))
