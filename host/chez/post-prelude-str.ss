;; post-prelude-str.ss — Chez-only native overrides over clojure.string.
;; Loaded right after post-prelude.ss on the CHEZ boot (cli.ss / bootstrap /
;; build prologues) but NOT part of the Gambit cross-mint boot: these bind
;; natives from java/natives-str.ss, which the Gambit boot excludes along with
;; the rest of the java/ tail. Gambit keeps the overlay versions.

;; --- hot-path natives over prelude-baked Clojure wrappers --------------------
;; clojure.string's wrappers are compiled into the seed prelude as chained
;; overlay calls (to-str -> count -> subs -> =, ~400-500ns/call, allocating a
;; substring per invocation) over the ~40ns natives. Replace the vars with
;; single-proc natives (natives-str.ss) carrying the same semantics. Calls
;; already compiled against these vars pick the new values up through the var
;; cells, so no remint is needed.
;;
;; A nil s puns here as it does in the overlay (stdlib/clojure/string.clj): a
;; predicate answers false, a search or a transform nil. The natives themselves
;; keep the NullPointerException, since .startsWith / .endsWith interop compiles
;; to them (backend_scheme/interop.clj) and a method call on nil still raises.
(def-var! "clojure.string" "starts-with?"
  (lambda (s p) (if (jolt-nil? s) #f (str-starts-with? s p))))
(def-var! "clojure.string" "ends-with?"
  (lambda (s p) (if (jolt-nil? s) #f (str-ends-with? s p))))
(def-var! "clojure.string" "includes?"
  (lambda (s p) (if (jolt-nil? s) #f (str-includes? s p))))
(def-var! "clojure.string" "index-of"
  (case-lambda
    ((s v) (if (jolt-nil? s) jolt-nil (str-index-of* s v)))
    ((s v from) (if (jolt-nil? s) jolt-nil (str-index-of* s v from)))))
(def-var! "clojure.string" "upper-case"
  (lambda (s) (if (jolt-nil? s) jolt-nil (str-upper-c s))))
(def-var! "clojure.string" "lower-case"
  (lambda (s) (if (jolt-nil? s) jolt-nil (str-lower-c s))))
;; clojure.string/replace with a STRING pattern and STRING replacement is a
;; literal replace-all (JVM semantics) — the common "-" -> "_" / quoting case.
;; The overlay replace routes through to-str + str-replace-all's pattern-type
;; dispatch (~400ns). String replacements also pass through the regex wrapper
;; unchanged. Leave callable replacements there for its IFn and nil checks.
(define jolt-string-replace
  (let ((ov-replace (var-deref "clojure.string" "replace")))
    (case-lambda
      ((s match replacement)
       (cond
         ((jolt-nil? s) jolt-nil)
         ((and (string? match) (string? replacement))
          (str-replace-literal (str-coerce s) match replacement))
         ((and (jolt-regex? match) (string? replacement))
          (str-replace-all match replacement (str-coerce s)))
         (else (jolt-invoke ov-replace s match replacement)))))))
(def-var! "clojure.string" "replace" jolt-string-replace)
;; clojure.string/split, split-lines, and join: bypass the prelude's Clojure
;; wrappers (split -> split* -> int -> str-split -> vec -> peek/pop, and
;; join -> str-join varargs) and go straight to the direct-pvec splitters and
;; pre-sized join in natives-str.ss.
;; split takes a Pattern and nothing else; a string separator is the caller's bug.
;; The reference casts the Pattern, then the CharSequence, then the limit, and
;; only then calls split on the Pattern, so the first bad one is what it names.
(define (str-split-checked s re limit)
  (if (and (string? s) (jolt-regex? re) (fixnum? limit))
      (str-split-pvec re s (jolt-int-cast limit))
      (begin
        (unless (or (jolt-nil? re) (jolt-regex? re)) (jolt-cast-throw re "java.util.regex.Pattern"))
        (if (jolt-nil? s)
            jolt-nil
            (let* ((text (char-seq-cast s ""))
                   (n (str-split-limit limit)))
              (if (jolt-nil? re)
                  (throw-jvm 'NullPointerException
                             (jolt-null-invoke "java.util.regex.Pattern.split(java.lang.CharSequence)" "re"))
                  (str-split-pvec re text n)))))))
(define (str-split-limit n)
  (if (or (jolt-nil? n) (number? n) (jolt-num-slow? n) (jfloat? n)) (jolt-int-cast n) (jolt-num-cast-throw n)))
(def-var! "clojure.string" "split"
  (case-lambda
    ((s re) (str-split-checked s re 0))
    ((s re limit) (str-split-checked s re limit))))
(def-var! "clojure.string" "split-lines"
  (lambda (s) (if (jolt-nil? s) jolt-nil (str-split-crlf-pvec (char-seq-cast s "") 0))))
(def-var! "clojure.string" "join"
  (case-lambda
    ((coll) (str-join-2 coll ""))
    ((sep coll) (str-join-2 coll (jolt-str-piece sep)))))

;; A confined reduce-kv whose callback only hands its accumulator to a final
;; (assoc acc K V); jolt.passes.facts/reducer-confinement-at proves that shape.
;; The emitter passes `step`, the same callback with that assoc re-targeted
;; to jolt-reduce-kv-collect, and the whole fold runs through it. It evaluates
;; every key and value expression in order, as the ordinary fold does, and
;; accumulates the computed entries as an immutable list, so a continuation
;; that re-enters the fold carries its own entries. A builder then writes them
;; with interrupts off; nothing in that region calls user code. The first key
;; that cannot be hashed natively freezes the entries so far, and from there
;; the collector is the ordinary step's assoc on a persistent map.

;; The builder region is bounded so a fiber, signal or GC can run again soon.
(define pmap-builder-max-entries 256)
(define (pmap-builder-key? k)
  (or (keyword-t? k) (and (string? k) (fx<=? (string-length k) 128))
      (fixnum? k) (char? k) (jolt-nil? k)))

(define (jolt-reduce-kv-builder-source? source)
  (and (pmap? source)
       ;; For one or two writes the ordinary array copies cost less than setup.
       (fx<=? 3 (pmap-cnt source) pmap-builder-max-entries)))

(define (reduce-kv-entries? acc) (or (pair? acc) (null? acc)))

(define (reduce-kv-freeze entries)
  (if (null? entries)
      empty-pmap
      (let ((entries (reverse entries)))
        (dynamic-wind
          disable-interrupts
          (lambda ()
            (let ((t (pmap-builder-new (length entries))))
              (for-each (lambda (e) (pmap-builder-put! t (car e) (cdr e))) entries)
              (jolt-persistent! t)))
          enable-interrupts))))

(define (jolt-reduce-kv-collect acc k v)
  (cond ((not (reduce-kv-entries? acc)) (jolt-assoc3 acc k v))
        ((pmap-builder-key? k) (cons (cons k v) acc))
        (else (jolt-assoc3 (reduce-kv-freeze acc) k v))))

(define (jolt-reduce-kv-build seed source step)
  (let ((r (walk-pmap-kv source (kv-step step) '())))
    (if (reduce-kv-entries? r) (reduce-kv-freeze r) r)))
