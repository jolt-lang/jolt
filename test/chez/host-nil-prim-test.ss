;; A nil where every overload of a static takes a primitive fits none of them,
;; so the Reflector refuses the call: (Character/isDigit (identity nil)) is
;; "No matching method isDigit found taking 1 args", an IllegalArgumentException,
;; where the shims answered a NullPointerException (jolt#1928).
;;
;; What this pins, over the registries as the runtime leaves them:
;;
;;   - every row of host-static-nil-prim-rows (host-static.ss) names a member
;;     registered at that argument count, so the table cannot rot into rows for
;;     members that moved or were renamed
;;   - each row's member, called from compiled code with an untyped nil at each
;;     of its positions, raises the Reflector's exception and message
;;   - a member with one overload at the count keeps the JVM's NullPointerException
;;
;; Loads the runtime through compile-eval.ss (gate-boot.ss).
;;   chez --script test/chez/host-nil-prim-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")
(lazy-shims-load-all!)

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (ev source) (jolt-compile-eval source "user"))

;; vars, so the compiler types neither argument and the call is the Reflector's
(ev "(def n nil)")
(ev "(def z 0)")
;; and a value no primitive overload takes, whatever the kinds (jolt-0gxit)
(ev "(def s \"a\")")
;; what a call answers or raises, as a string
(define (outcome form)
  (ev (string-append "(try (pr-str " form ") (catch Throwable t (str (.getName (class t)) \": \" (ex-message t))))")))
(define (refusal member n)
  (string-append "java.lang.IllegalArgumentException: No matching method " member
                 " found taking " (number->string n) " args"))
(define (npe? s) (and (string? s) (> (string-length s) 30)
                      (string=? (substring s 0 30) "java.lang.NullPointerException")))

(for-each
  (lambda (r)
    (let* ((key (car r)) (m (cadr r)) (n (caddr r)) (ps (map car (cdddr r)))
           (h (hashtable-ref class-statics-tbl key #f))
           (f (and h (hashtable-ref h m #f))))
      (ok (format "row ~a/~a names nothing registered at ~a args" key m n)
          (and (procedure? f) (host-arity-ok? f n #f)))
      (when (procedure? f)
        (for-each
          (lambda (i)
            (let* ((args (let loop ((j 0) (acc '()))
                           (if (= j n) (reverse acc) (loop (+ j 1) (cons (if (= j i) " n" " z") acc)))))
                   (form (apply string-append "(" key "/" m args))
                   (got (outcome (string-append form ")"))))
              (ok (format "~a) refuses nil at position ~a: ~a" form i got)
                  (equal? got (refusal m n)))
              (let* ((form (apply string-append "(" key "/" m
                                  (map (lambda (a) (if (string=? a " n") " s" a)) args)))
                     (got (outcome (string-append form ")"))))
                (ok (format "~a) refuses a String at position ~a: ~a" form i got)
                    (equal? got (refusal m n))))))
          ps))))
  host-static-nil-prim-rows)

;; the report's cases, through the FQN as well as the simple name
(ok "java.lang.Character/isDigit nil"
    (equal? (outcome "(java.lang.Character/isDigit n)") (refusal "isDigit" 1)))
(ok "Character/toString nil" (equal? (outcome "(Character/toString n)") (refusal "toString" 1)))
(ok "Math/max nil second" (equal? (outcome "(Math/max 1 n)") (refusal "max" 2)))
(ok "a local bound to nil" (equal? (outcome "(let [f (fn [x] (Character/isLetter x))] (f n))")
                                   (refusal "isLetter" 1)))
;; one overload at the count: the JVM compiler resolves it, and the unbox fails
(ok "Character/valueOf nil stays an NPE" (npe? (outcome "(Character/valueOf n)")))
(ok "Character/isAlphabetic nil stays an NPE" (npe? (outcome "(Character/isAlphabetic n)")))
(ok "Long/numberOfLeadingZeros nil stays an NPE" (npe? (outcome "(Long/numberOfLeadingZeros n)")))
;; a ^Character hint resolves the char overload, so the nil fails unboxing: the
;; JVM compiler's NullPointerException, not the Reflector's refusal
(ok "^Character nil to isDigit is an NPE" (npe? (outcome "(let [^Character c n] (Character/isDigit c))")))
(ok "^Character nil to toString is an NPE" (npe? (outcome "(let [^Character c n] (Character/toString c))")))
(ok "^Character nil to digit is an NPE" (npe? (outcome "(let [^Character c n] (Character/digit c 10))")))
(ok "^Character \\7 to isDigit" (equal? (outcome "(let [^Character c \\7] (Character/isDigit c))") "true"))
(ok "Character/isHighSurrogate nil is an NPE" (npe? (outcome "(Character/isHighSurrogate n)")))
(ok "Double/isNaN nil is an NPE" (npe? (outcome "(Double/isNaN n)")))
;; the Reflector's other refusals and its intValue (jolt-0gxit): a double or a
;; Ratio fits no char or int overload, a char no numeric one, and a long given
;; an int parameter wraps
(ok "Character/getType 1.5 refuses" (equal? (outcome "(Character/getType (identity 1.5))") (refusal "getType" 1)))
(ok "Character/isDigit 1/2 refuses" (equal? (outcome "(Character/isDigit (identity 1/2))") (refusal "isDigit" 1)))
(ok "Math/abs \\a refuses" (equal? (outcome "(Math/abs (identity \\a))") (refusal "abs" 1)))
(ok "Character/isLetter wraps a long to 97" (equal? (outcome "(Character/isLetter (identity 4294967393))") "true"))
(ok "Character/digit wraps the radix" (equal? (outcome "(Character/digit \\7 (identity 4294967306))") "7"))
(ok "Math/abs keeps a long a long" (equal? (outcome "(Math/abs (identity -4294967393))") "4294967393"))
;; and a guarded member still answers, at its own arities only
(ok "Character/isDigit \\7" (equal? (outcome "(Character/isDigit \\7)") "true"))
(ok "Character/isDigit through a var" (equal? (outcome "(let [c \\x] (Character/isDigit (identity c)))") "false"))
(ok "Character/digit \\7 10" (equal? (outcome "(Character/digit \\7 10)") "7"))
(ok "Math/max 1 2" (equal? (outcome "(Math/max z 2)") "2"))
(ok "Math/max keeps its arity" (not (host-arity-ok? (host-static-ref "Math" "max") 3 #f)))

(printf "host nil-primitive gate: ~a/~a passed\n" (- total fails) total)
(exit (if (zero? fails) 0 1))
