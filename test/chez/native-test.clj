;; jolt.native gate: native regions (Carp-style owned arrays, compiled to C).
;; Each accepted program is compiled twice with a tracking allocator, by cc (as
;; jolt build compiles it) and by the JIT (MIR, as the REPL and jolt run do),
;; and run both ways on identical copies of its inputs. The two must agree on
;; the result, the exception (class and message) and what they did to the input
;; arrays, and leave no live allocation and no bad free behind, on success and
;; on every error exit. The answer must also match an oracle that is not the
;; region's own C: the body run as plain Clojure (rows marked :raw, where Jolt
;; means the same thing), and test/native/golden.edn, which holds what each row
;; answered when regions still had a Jolt fallback (overflow, the JVM's
;; exceptions, and the rest Jolt's own arithmetic does differently). Programs
;; over longs are also checked against an interpreter over exact integers (see
;; check-ref), which knows what neither oracle can say for a random program.
;; Rejected programs must fail to compile with the expected message.
;; Needs cc and the JIT (make mirlib). Run: bin/jolt run test/chez/native-test.clj
;; NATIVE_GOLDEN=write adds the cc answers of rows golden.edn lacks (after
;; checking what they answer) and drops entries no row produces; the entries
;; it keeps are still checked, never re-recorded.
(ns native-test
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [clojure.edn :as edn]
            [jolt.scheme :as scm]
            [jolt.fibers :as fibers]
            [jolt.native.ast :as ast]
            [jolt.native.memory :as mem]
            [jolt.native.emit :as emit]
            [jolt.native.rt :as rt]
            [jolt.native :refer [defnative defextern]]))
(load-file "test/chez/stopped-fiber.clj")
(alias 'stopped 'stopped-fiber)

(def failures (atom []))
(defn fail! [msg] (swap! failures conj msg) (println "FAIL" msg))

;; One directory per process: make runs native and nativesan at once under -j,
;; and with a shared directory each rebuilt the other's jn_tN.dylib while the
;; other had it loaded, so a run read a truncated object (invalid ELF header,
;; file too short) or crashed in one at exit. A run that passes removes its own.
(def work-dir (str (System/getProperty "user.dir") "/target/native-test/"
                   (.pid (ProcessHandle/current))))
(.mkdirs (java.io.File. work-dir))

;; A per-library allocation tracker: every live block in a small registry, a
;; free of anything not in it (double free, wild pointer) raises the bad flag.
;; No headers and no attributes before a declaration, which c2mir refuses.
(defn tracker [sym]
  (str "#include <stdint.h>\n#include <stddef.h>\n"
       "void *calloc(size_t, size_t); void *malloc(size_t); void free(void *);\n"
       "static void *jn_live_set[65536]; static int64_t jn_live_n = 0, jn_bad = 0, jn_peak = 0;\n"
       "static void *jn_track(void *p) { if (p) { if (jn_live_n < 65536) jn_live_set[jn_live_n++] = p; else jn_bad = 1;"
       " if (jn_live_n > jn_peak) jn_peak = jn_live_n; } return p; }\n"
       "static void jn_untrack(void *p) { if (!p) return; for (int64_t i = 0; i < jn_live_n; i++)"
       " if (jn_live_set[i] == p) { jn_live_set[i] = jn_live_set[--jn_live_n]; free(p); return; } jn_bad = 1; }\n"
       "#define JN_CALLOC(n, s) jn_track(calloc((n), (s)))\n"
       "#define JN_MALLOC(n) jn_track(malloc(n))\n"
       "#define JN_FREE(p) jn_untrack(p)\n"
       "int64_t " sym "_live(void) { return jn_live_n; }\n"
       "int64_t " sym "_bad(void) { return jn_bad; }\n"
       "int64_t " sym "_peak(void) { int64_t p = jn_peak; jn_peak = jn_live_n; return p; }\n"))

(def flv (scm/call "record-accessor" (scm/call "record-rtd" (double-array 1)) 0))

;; One shared, plain definition of the cc regions' status (this harness calls
;; regions from one thread). Each region is its own shared object here, and an
;; object with its own _Thread_local takes a pthread key (macOS allows 512; a
;; run of ~510 regions aborted); an extern _Thread_local shared across dlopen'd
;; objects reads back stale under Android's emulated TLS. The region objects
;; name jn_rt after their source so an --as-needed linker keeps it. The JIT's
;; regions keep their status in the JIT (jolt_mir_status).
(def rt-so (str work-dir "/jn_rt.dylib"))
(spit (str work-dir "/jn_rt.c")
      (str "#include <stdint.h>\n"
           "typedef struct { int64_t code; int64_t a; int64_t b; double d; int64_t len;"
           " uintptr_t stack_lo; uintptr_t stack_thr; } jn_out;\n"
           "jn_out jn_tls;\n"))
(let [p (.start (ProcessBuilder. ^java.util.List ["cc" "-O2" "-shared" "-fPIC" "-o" rt-so (str work-dir "/jn_rt.c")]))]
  (when-not (zero? (.waitFor p)) (throw (ex-info "cc failed for jn_rt" {}))))
(scm/call "load-shared-object" rt-so)

;; C functions for the defextern rows: linked into every cc region object like
;; jn_rt, and loaded into the process so their jolt.ffi bindings and the JIT
;; resolve them too
(def ext-so (str work-dir "/jn_ext.dylib"))
(spit (str work-dir "/jn_ext.c")
      (str "#include <stdint.h>\n"
           "int64_t jn_ext_mix(int64_t a, double b) { return a * 3 + (int64_t)(b * 10.0); }\n"
           "_Bool jn_ext_odd(int64_t a) { return (a & 1) != 0; }\n"
           "double jn_ext_half(double x) { return x / 2.0; }\n"
           "static int64_t jn_ext_count;\n"
           "void jn_ext_tick(void) { jn_ext_count++; }\n"
           "int64_t jn_ext_ticks(void) { return jn_ext_count; }\n"
           "double jn_ext_sum(double *xs, int64_t n) { double s = 0; for (int64_t i = 0; i < n; i++) s += xs[i]; return s; }\n"
           "void jn_ext_scale(double *xs, int64_t n, double k) { for (int64_t i = 0; i < n; i++) xs[i] *= k; }\n"
           "void jn_ext_fill(int64_t *xs, int64_t n, int64_t v) { for (int64_t i = 0; i < n; i++) xs[i] = v + i; }\n"
           "void jn_ext_add(double *xs, int64_t n, double *ys, int64_t m) { for (int64_t i = 0; i < n && i < m; i++) xs[i] += ys[i]; }\n"
           "int64_t jn_ext_lsum(int64_t *xs, int64_t n) { int64_t s = 0; for (int64_t i = 0; i < n; i++) s += xs[i]; return s; }\n"
           ;; a SIMD kernel a region's (on \"defined(__AVX2__)\" ...) body calls:
           ;; AVX2 code by its own target attribute on x86-64, a plain loop elsewhere
           "static int64_t jn_ext_dots;\n"
           "int64_t jn_ext_dot_calls(void) { return jn_ext_dots; }\n"
           "#if defined(__x86_64__) && (defined(__GNUC__) || defined(__clang__))\n"
           "#include <immintrin.h>\n"
           "__attribute__((target(\"avx2\"))) double jn_ext_dot_avx2(double *xs, int64_t n, double *ys, int64_t m) {\n"
           "  jn_ext_dots++; __m256d acc = _mm256_setzero_pd(); int64_t i = 0;\n"
           "  for (; i + 4 <= n; i += 4) acc = _mm256_add_pd(acc, _mm256_mul_pd(_mm256_loadu_pd(xs + i), _mm256_loadu_pd(ys + i)));\n"
           "  double l[4]; _mm256_storeu_pd(l, acc); double s = l[0] + l[1] + l[2] + l[3];\n"
           "  for (; i < n; i++) s += xs[i] * ys[i]; (void)m; return s; }\n"
           "#else\n"
           "double jn_ext_dot_avx2(double *xs, int64_t n, double *ys, int64_t m) {\n"
           "  jn_ext_dots++; double s = 0; for (int64_t i = 0; i < n; i++) s += xs[i] * ys[i]; (void)m; return s; }\n"
           "#endif\n"))
(let [p (.start (ProcessBuilder. ^java.util.List ["cc" "-O2" "-shared" "-fPIC" "-o" ext-so (str work-dir "/jn_ext.c")]))]
  (when-not (zero? (.waitFor p)) (throw (ex-info "cc failed for jn_ext" {}))))
(scm/call "load-shared-object" ext-so)
(def counter (atom 0))

(defn- caller
  "The region's entry and accessors, each a foreign procedure FP makes from a C
  name, as a fn that calls the region as the backend's call site does."
  [r sym fp]
  (let [[argtypes ret] (emit/foreign-types r)
        ;; the default (safe) call: collect-safe, borrowed arrays locked around it
        entry (fp sym (str "(" (str/join " " argtypes) ")") ret true)
        status (fp (str sym "_status") "()" "integer-64" false)
        err-l (fp (str sym "_err_l") "(integer-64)" "integer-64" false)
        err-d (fp (str sym "_err_d") "()" "double" false)
        lock (scm/proc "lock-object")
        unlock (scm/proc "unlock-object")
        copy-out (case (:type r)
                   [:array :double] (fp (str sym "_copy_out") "(scheme-object uptr integer-64)" "void" false)
                   [:array :long] (fp (str sym "_copy_out") "(scheme-object uptr integer-64)" "integer-64" false)
                   nil)
        elem (when (= [:array :long] (:type r)) (fp (str sym "_elem") "(uptr integer-64)" "integer-64" false))
        free (when (= [:array :long] (:type r)) (fp (str sym "_free") "(uptr)" "void" false))
        q (fn [n] (fp (str sym "_" n) "()" "integer-64" false))]
    {:live (q "live") :bad (q "bad") :peak (q "peak")
     :call (fn [& args]
             (let [cargs (mapv (fn [p a] (if (ast/borrowed? (:type p)) (flv a) a)) (:params r) args)
                   pinned (keep (fn [[p a]] (when (ast/borrowed? (:type p)) a)) (map vector (:params r) cargs))
                   _ (run! lock pinned)
                   res (try (apply entry cargs) (finally (run! unlock pinned)))
                   code (status)]
               (when-not (zero? code)
                 (rt/raise! code (err-l 0) (err-l 1) (err-d)))
               (cond
                 (= [:array :long] (:type r))
                 (scm/call "jolt-native-wrap-longs" (err-l 2) res copy-out elem free)
                 (ast/owned? (:type r))
                 (let [n (err-l 2) arr (double-array n)]
                   (copy-out (flv arr) res n)
                   arr)
                 (#{:unit :never} (:type r)) nil
                 :else res)))}))

;; make nativesan: cc builds each region with AddressSanitizer and UBSan (the
;; process preloads the ASan runtime) and with JN_VERIFY_FACTS, which puts back
;; every check a range fact dropped as one that raises "a range fact did not
;; hold". ASan alone cannot see a wrong fact: a borrowed array lives in Chez's
;; heap, which has no redzones, so a read past one lands in the next object.
(def sanitize? (boolean (System/getenv "NATIVE_SANITIZE")))
(def sanitize-flags
  (when sanitize?
    ["-fsanitize=address,undefined" "-fno-sanitize-recover=undefined" "-fno-omit-frame-pointer"
     "-DJN_VERIFY_FACTS=1"]))

;; NATIVE_EMIT_DUMP=dir: write each compiled region's C to dir, named by a hash
;; of its source, for tools/native-emit-diff.clj (make nativeemitgate), which
;; compares what two checkouts emit for the same programs
(def emit-dump (System/getenv "NATIVE_EMIT_DUMP"))
(def emit-seen (atom {}))

(defn- dump-emit! [params body src]
  (when emit-dump
    (let [text (pr-str [params body])
          ;; FNV-1a, not hash: the key must not depend on the checkout
          h (format "%08x" (reduce (fn [h c] (bit-and (* (bit-xor h (int c)) 16777619) 0xffffffff))
                                   2166136261 text))
          k (str h "-" (get (swap! emit-seen update h (fnil inc -1)) h))]
      (.mkdirs (java.io.File. ^String emit-dump))
      (spit (str emit-dump "/" k ".edn") (str text "\n"))
      (spit (str emit-dump "/" k ".c") (str/replace src #"jn_t\d+" "jn_T")))))

(defn- cc-compile
  "SRC built by cc into its own shared object, loaded process-wide (like a
  statically linked region; ffi/load-library scopes a library to its defcfns)."
  [sym src]
  (let [c (str work-dir "/" sym ".c")
        so (str work-dir "/" sym ".dylib")
        _ (spit c src)
        cmd (concat ["cc" "-O2" "-ffp-contract=off" "-shared" "-fPIC" "-Wall" "-Werror" "-DJN_EXTERN_STATUS"
                     "-Wno-unused-variable" "-Wno-unused-but-set-variable" "-Wno-unused-function"]
                    sanitize-flags
                    ["-o" so c rt-so ext-so
                     ;; bionic links no libm into a shared object unasked (atan2 went unresolved)
                     "-lm"])
        p (.start (ProcessBuilder. ^java.util.List cmd))
        err (slurp (.getErrorStream p))]
    (when-not (zero? (.waitFor p))
      (throw (ex-info (str "cc failed for " sym ":\n" err) {:src src})))
    ;; the JIT's side of the prelude must declare every C function the region
    ;; calls: c2mir takes an undeclared call as an unprototyped one, which on
    ;; Darwin arm64 passes its arguments the variadic way (on the stack), so a
    ;; missing memset prototype once left stack arrays unzeroed there. cc
    ;; reads that branch here and refuses an implicit declaration on any host.
    ;; Not for an emit dump, which compares the C whatever it declares.
    (when-not emit-dump
      (let [m (.start (ProcessBuilder. ^java.util.List
                                       ["cc" "-fsyntax-only" "-D__MIRC__" "-Werror=implicit-function-declaration"
                                        "-x" "c" c]))
            merr (slurp (.getErrorStream m))]
        (when-not (zero? (.waitFor m))
          (throw (ex-info (str "the JIT prelude leaves a call undeclared in " sym ":\n" merr) {:src src})))))
    (scm/call "load-shared-object" so)
    (fn [name args ret collect-safe?]
      (scm/eval-string (str "(foreign-procedure " (when collect-safe? "__collect_safe ")
                            "\"" name "\" " args " " ret ")")))))

(defn- jit-compile
  "SRC compiled by the JIT, as a region's call site compiles it outside a build."
  [sym src]
  (let [m (scm/call "jolt-mir-compile-source" src)]
    (when (string? m)
      (throw (ex-info (str "the JIT failed for " sym ": " m) {:src src})))
    (fn [name args ret collect-safe?]
      (let [addr (scm/call "jolt-mir-lookup" m name)]
        (when-not addr (throw (ex-info (str "the JIT defined no " name) {})))
        (scm/eval-string (str "(foreign-procedure " (when collect-safe? "__collect_safe ")
                              addr " " args " " ret ")"))))))

(defn compile-region
  "params + body -> {:call f :live f :bad f :peak f :jit {...the same, JIT'd}
  :region r :c src}. With cc-only, no :jit."
  [params body & {:keys [cc-only]}]
  (let [r (mem/check-region (ast/analyze-region params body))
        sym (str "jn_t" (swap! counter inc))
        src (str (tracker sym) (emit/emit-region r sym))
        _ (dump-emit! params body src)
        cc (caller r sym (cc-compile sym src))
        jit (when-not cc-only (caller r sym (jit-compile sym src)))]
    (assoc cc :jit jit :region r :c src)))

;; Android/Termux, by ffi.ss's rule (as jolt-locale-probe-test.clj has it):
;; c2mir cannot read bionic's system headers
(def android? (boolean (or (System/getenv "TERMUX_VERSION") (System/getenv "ANDROID_ROOT"))))

;; the backend runs each argument through the host check for its kind before
;; the call; the harness does the same
(def arg-checks {[:ref :double] "jolt-native-arg-doubles" [:ref :long] "jolt-native-arg-longs"
                 [:ref :byte] "jolt-native-arg-bytes"
                 :long "jolt-native-arg-long" :double "jolt-native-arg-double" :bool "jolt-native-arg-bool"})
;; An array's check answers the backing it tested, which the call site hands C;
;; :call takes the array itself, so the harness keeps it.
(defn checked [r f]
  (fn [& args]
    (apply f (map (fn [p a] (let [v (scm/call (arg-checks (:type p)) a)] (if (ast/borrowed? (:type p)) a v)))
                  (:params r) args))))

(defn outcome [f args]
  (try {:value (f args)}
       (catch Throwable e {:throw (.getName (class e)) :msg (.getMessage e)})))

(defn same-double? [a b]
  (or (and (Double/isNaN a) (Double/isNaN b))
      (and (== a b) (= (Math/copySign 1.0 a) (Math/copySign 1.0 b)))))

(def longs-class (class (long-array 0)))
(defn same? [a b]
  (cond
    (and (double? a) (double? b)) (same-double? a b)
    (and (instance? longs-class a) (instance? longs-class b)) (= (vec a) (vec b))
    (and (instance? (class (byte-array 0)) a) (instance? (class (byte-array 0)) b)) (= (vec a) (vec b))
    (and (instance? (class (double-array 0)) a) (instance? (class (double-array 0)) b))
    (and (= (alength a) (alength b)) (every? true? (map same-double? a b)))
    :else (= a b)))

(defn same-outcome? [a b]
  (if (contains? a :value)
    (and (contains? b :value) (same? (:value a) (:value b)))
    (= a b)))

(defn copy-args [args]
  (mapv #(if (or (instance? (class (double-array 0)) %) (instance? longs-class %)) (aclone %) %) args))

;; --- the golden oracle ---------------------------------------------------------
;; [label occurrence arg-index] -> {:out outcome :inputs [args after]}, each value
;; in a form = can compare exactly: NaN, the infinities and -0.0 as tags, arrays
;; as tagged vectors.
(def golden-path "test/native/golden.edn")
(def golden-write? (= "write" (System/getenv "NATIVE_GOLDEN")))
(def golden (atom (edn/read-string (slurp golden-path))))
(def golden-occ (atom {}))
(def golden-checked (atom 0))
;; every key a row produced this run: a golden entry no row produces (a renamed,
;; reordered or deleted row) fails the run rather than going unchecked
(def golden-seen (atom #{}))

(defn gnorm [v]
  (cond
    (double? v) (cond (Double/isNaN v) [:nan]
                      (Double/isInfinite v) [:inf (if (pos? v) 1 -1)]
                      (and (zero? v) (neg? (Math/copySign 1.0 v))) [:neg-zero]
                      :else v)
    (instance? (class (double-array 0)) v) {:doubles (mapv gnorm v)}
    (instance? longs-class v) {:longs (vec v)}
    ;; not as an #object, which names the array's identity and reads back as nothing
    (instance? (class (byte-array 0)) v) {:bytes (vec v)}
    (map? v) (into {} (map (fn [[k x]] [k (gnorm x)]) v))
    :else v))

(defn- golden=
  "WANT and GOT the same, a double allowed one ulp: golden.edn was recorded on
  glibc, and another libm (bionic, macOS) rounds sin, exp and the rest a last
  bit differently. cc and the JIT, on one machine, are compared exactly."
  [want got]
  (cond
    (and (double? want) (double? got)) (or (= want got) (<= (Math/abs (- want got)) (Math/ulp want)))
    (and (map? want) (map? got)) (and (= (set (keys want)) (set (keys got)))
                                      (every? #(golden= (get want %) (get got %)) (keys want)))
    (and (sequential? want) (sequential? got)) (and (= (count want) (count got))
                                                    (every? true? (map golden= want got)))
    :else (= want got)))

(defn- check-golden [label k c ca]
  (let [got {:out (gnorm c) :inputs (mapv gnorm ca)}
        want (get @golden k)]
    (swap! golden-seen conj k)
    (cond
      want (do (swap! golden-checked inc)
               (when-not (golden= want got)
                 (fail! (str label " " (pr-str (peek k)) ": want " (pr-str want) " (golden.edn) got " (pr-str got)))))
      golden-write? (swap! golden assoc k got))))

(defn check-run
  "Run one program as cc's C and as the JIT's on each arg vector; compare them
  with each other, with the body as plain Clojure (:raw) and with golden.edn."
  [label params body arg-vecs & {:keys [raw cc-only]}]
  (let [compiled (try (compile-region params body :cc-only cc-only)
                      (catch Throwable e (fail! (str label ": compile failed: " (.getMessage e))) nil))]
    (when compiled
      (let [r (:region compiled)
            jit (:jit compiled)
            raw-f (when raw (eval (list* 'fn (vec params) body)))
            occ (get (swap! golden-occ update label (fnil inc -1)) label)]
        (doseq [[gi args] (map-indexed vector arg-vecs)]
          (let [ca (copy-args args) ja (copy-args args) ra (copy-args args)
                c (outcome #(apply (checked r (:call compiled)) %) ca)]
            (when jit
              (let [j (outcome #(apply (checked r (:call jit)) %) ja)]
                (when-not (same-outcome? c j)
                  (fail! (str label " " (pr-str args) ": cc " (pr-str c) " vs JIT " (pr-str j))))
                (when-not (every? true? (map same? ca ja))
                  (fail! (str label " " (pr-str args) ": inputs after cc and JIT differ")))))
            (check-golden label [label occ gi] c ca)
            (when raw-f
              (let [rr (outcome #(apply raw-f %) ra)]
                (when-not (same-outcome? rr c)
                  (fail! (str label " " (pr-str args) ": region " (pr-str c)
                              " vs body as plain Clojure " (pr-str rr))))))
            (doseq [[how h] (cond-> [["cc" compiled]] jit (conj ["JIT" jit]))]
              (let [live ((:live h)) bad ((:bad h))]
                (when-not (zero? live) (fail! (str label " " (pr-str args) ": " how " leaked " live " block(s)")))
                (when-not (zero? bad) (fail! (str label " " (pr-str args) ": " how " bad free")))))))
        compiled))))

(defn check-reject [label params body msg-re]
  (let [r (try (mem/check-region (ast/analyze-region params body)) ::accepted
               (catch Throwable e e))]
    (cond
      (= r ::accepted) (fail! (str label ": expected a compile error, was accepted"))
      (not (:jolt.native/error (ex-data r))) (fail! (str label ": wrong error " (pr-str r)))
      (not (re-find msg-re (.getMessage ^Throwable r)))
      (fail! (str label ": message " (pr-str (.getMessage ^Throwable r)) " does not match " msg-re)))))

(defn da [& xs] (double-array xs))

;; --- accepted programs -------------------------------------------------------

(check-run "sum" '[^doubles xs]
           '((let [n (alength xs)]
               (loop [i 0 s 0.0] (if (< i n) (recur (inc i) (+ s (aget xs i))) s))))
           [[(da)] [(da 1.5)] [(da 1 2 3 4.25)]] :raw true)

;; 8192+ elements: make-jolt-array pins the backing flvector (na-pin-large!);
;; the flvector header C reads must be the same either way
(check-run "large pinned input" '[^doubles xs]
           '((let [n (alength xs)]
               (loop [i 0 s 0.0] (if (< i n) (recur (inc i) (+ s (aget xs i))) (+ s (double n))))))
           [[(double-array (range 8191))] [(double-array (range 8192))] [(double-array (range 100000))]]
           :raw true)

(check-run "fill and return owned" '[^long n]
           '((let [a (double-array n)] (dotimes [i n] (aset a i (* i 0.5))) a))
           [[0] [1] [7] [-1]] :raw true)

(check-run "aclone input, scale, return" '[^doubles xs ^double k]
           '((let [a (aclone xs)] (dotimes [i (alength a)] (aset a i (* k (aget a i)))) a))
           [[(da 1 2 3) 2.0] [(da) 3.0]] :raw true)

(check-run "move through let" '[]
           '((let [a (double-array 3) b a] (aset b 0 1.0) b))
           [[]] :raw true)

(check-run "if picks one owned array, frees the other" '[^boolean c]
           '((let [a (double-array 2) b (double-array 3)] (if c a b)))
           [[true] [false]] :raw true)

(check-run "branch-created temporaries" '[^boolean c ^long n]
           '((if c (let [t (double-array n)] (aset t 0 2.5) (aget t 0)) -1.0))
           [[true 3] [false 3] [true 0]] :raw true)

(check-run "double buffering through recur" '[^long k]
           '((loop [i 0 cur (double-array 4) nxt (double-array 4)]
               (if (< i k)
                 (do (dotimes [j 4] (aset nxt j (+ (aget cur j) (double (+ i j)))))
                     (recur (inc i) nxt cur))
                 cur)))
           [[0] [1] [5]] :raw true)

(let [c (check-run "temporary per iteration" '[^long k]
                   '((loop [i 0 s 0.0]
                       (if (< i k)
                         (let [t (double-array 8)] (aset t 0 1.0) (recur (inc i) (+ s (aget t 0))))
                         s)))
                   [[0] [1000]] :raw true)]
  (when c
    ((:peak c))
    ((:call c) 5000)
    (let [peak ((:peak c))]
      (when (> peak 1) (fail! (str "temporary per iteration: " peak " blocks live at once, want 1"))))))

(check-run "in-place mutation of a borrowed input" '[^doubles xs]
           '((dotimes [i (alength xs)] (aset xs i (* 2.0 (aget xs i)))))
           [[(da 1 2 3)] [(da)]] :raw true)

(check-run "outer value moved on the exit path only" '[^long k]
           '((let [a (double-array 2)]
               (loop [i 0] (if (< i k) (recur (inc i)) a))))
           [[0] [3]] :raw true)

(check-run "n-body step" '[^doubles b ^long steps]
           '((dotimes [_ steps]
               (dotimes [i 5]
                 (let [oi (* i 7)]
                   (loop [j (inc i)]
                     (when (< j 5)
                       (let [oj (* j 7)
                             dx (- (aget b oi) (aget b oj))
                             dy (- (aget b (+ oi 1)) (aget b (+ oj 1)))
                             dz (- (aget b (+ oi 2)) (aget b (+ oj 2)))
                             d2 (+ (* dx dx) (* dy dy) (* dz dz))
                             mag (/ 0.01 (* d2 (Math/sqrt d2)))]
                         (aset b (+ oi 3) (- (aget b (+ oi 3)) (* dx (aget b (+ oj 6)) mag)))
                         (aset b (+ oj 3) (+ (aget b (+ oj 3)) (* dx (aget b (+ oi 6)) mag)))
                         (recur (inc j)))))))
               (dotimes [i 5]
                 (let [oi (* i 7)] (aset b oi (+ (aget b oi) (* 0.01 (aget b (+ oi 3))))))))
             (aget b 0))
           [[(double-array (map #(+ 0.5 (* % 0.37)) (range 35))) 100]] :raw true)

;; --- range facts: a fast copy without the checks they prove can't fire -------
;; (jolt.native.range). The guard on the array parameters picks the copy; each
;; row runs once where the fast copy runs and once where the checked one must,
;; and the two halves must still agree on results and exceptions.

(defn- check-eq [label got want]
  (when-not (= got want) (fail! (str label ": want " (pr-str want) " got " (pr-str got)))))

(defnative sum3 [xs] (+ (aget xs 0) (aget xs 1) (aget xs 2)))

(def nbody-params '[^doubles b ^long steps])
(def nbody-body
  '((dotimes [_ steps]
      (dotimes [i 5]
        (let [oi (* i 7)]
          (loop [j (inc i)]
            (when (< j 5)
              (let [oj (* j 7)
                    dx (- (aget b oi) (aget b oj))
                    mag (/ 0.01 (* dx dx))]
                (aset b (+ oi 3) (- (aget b (+ oi 3)) (* dx (aget b (+ oj 6)) mag)))
                (recur (inc j))))))))
    (aget b 0)))

(defn- fast-copy
  "The fast copy of the entry's body: from its guard to the checked copy."
  [src]
  (let [entry (subs src (str/index-of src "double jn_"))
        g (str/index-of entry "if (x")]
    ;; less the checks only JN_VERIFY_FACTS keeps (the sanitizer lane)
    (when g (str/join "\n" (remove #(str/includes? % "JN_VERIFY_FACTS &&")
                                   (str/split-lines (subs entry g (str/index-of entry "} else {" g))))))))

(let [src (emit/emit-region (mem/check-region (ast/analyze-region nbody-params nbody-body)) "jn_x")
      fast (fast-copy src)]
  (check-eq "n-body: a guard picks a fast copy" (some? fast) true)
  (check-eq "n-body: the guard asks for 35 elements" (boolean (and fast (str/includes? fast ".len > 34LL"))) true)
  (check-eq "n-body: the fast copy keeps no overflow, cast or bounds check"
            (when fast (re-find #"overflow|INT32_MIN|jn_tls\.code = 1" fast)) nil))

(check-run "n-body: fast copy, and the checked copy on a short array" nbody-params nbody-body
           [[(double-array (map #(+ 0.5 (* % 0.37)) (range 35))) 50]
            [(double-array (map #(+ 0.5 (* % 0.37)) (range 34))) 3]
            [(double-array 0) 0]
            [(double-array 30) 1]])

(check-run "a loop guarded by alength needs no bounds check" '[^doubles xs]
           '((loop [i 0 s 0.0]
               (if (< i (alength xs)) (recur (inc i) (+ s (aget xs i))) s)))
           [[(da 1 2 3)] [(da)]])

(check-run "an index past the guarded one still raises" '[^doubles xs]
           '((loop [i 0 s 0.0]
               (if (< i (alength xs)) (recur (inc i) (+ s (aget xs (+ i 1)))) s)))
           [[(da 1 2 3)] [(da)] [(da 5)]])

(check-run "dotimes over a let-bound alength" '[^doubles xs]
           '((let [n (alength xs)] (dotimes [i n] (aset xs i (* 2.0 (aget xs i)))) (aget xs 0)))
           [[(da 1 2 3)] [(da 4)] [(da)]])

;; a loop variable bound to (alength a) is a's length only while every recur
;; passes that length on; one that recur grows must keep the bounds check
(check-run "a loop-carried alength that recur changes keeps its bounds check" '[^doubles xs]
           '((loop [i 0 n (alength xs) s 0.0]
               (if (< i n) (recur (inc i) (+ n 5) (+ s (aget xs i))) s)))
           [[(da 1)] [(da)] [(da 1 2 3)]])
(check-run "a loop-carried alength of a loop array that recur replaces" '[^doubles xs ^doubles ys]
           '((loop [b xs n (alength b) i 0 s 0.0]
               (if (< i n) (recur ys n (inc i) (+ s (aget b i))) s)))
           [[(da 1 2 3) (da 1)] [(da) (da)] [(da 7) (da)] [(da 1 2) (da 4 5)]])
(let [fast (fast-copy (emit/emit-region
                       (mem/check-region
                        (ast/analyze-region '[^doubles xs]
                                            '((loop [i 0 n (alength xs) s 0.0]
                                                (if (< i n) (recur (inc i) n (+ s (aget xs i))) s)))))
                       "jn_x"))]
  (check-eq "a loop-carried alength passed on unchanged gets a fast copy" (some? fast) true)
  (check-eq "a loop-carried alength passed on unchanged still proves the index"
            (when fast (re-find #"jn_tls\.code = 1" fast)) nil))

;; symbolic bounds: an index bounded by a long parameter, by another array's
;; length, or by a length minus a constant (scriptc's bytes-loop-versions). The
;; guard compares the bound with the array's length once, at the entry.
(defn- c-of [params body]
  (emit/emit-region (mem/check-region (ast/analyze-region params body)) "jn_x"))
(defn- fast-of [params body] (fast-copy (c-of params body)))
(defn- no-checks [label params body]
  (let [fast (fast-of params body)]
    (check-eq (str label ": a guard picks a fast copy") (some? fast) true)
    (check-eq (str label ": the fast copy keeps no overflow, cast or bounds check")
              (when fast (re-find #"overflow|INT32_MIN|jn_tls\.code = 1" fast)) nil)
    fast))

(def ub-param-params '[^doubles xs ^long m])
(def ub-param-body '((loop [i 0 s 0.0] (if (< i m) (recur (inc i) (+ s (aget xs i))) s))))
(let [fast (no-checks "a loop bounded by a long parameter" ub-param-params ub-param-body)]
  (check-eq "the guard compares the parameter with the length"
            (boolean (and fast (re-find #"x\d+ < x\d+\.len" fast))) true))
(check-run "a loop bounded by a long parameter" ub-param-params ub-param-body
           [[(da 1 2 3) 3] [(da 1 2 3) 2] [(da 1 2 3) 4] [(da 1 2 3) -5] [(da) 0] [(da) 1]
            [(da 1) 9223372036854775807]] :raw true)

(def ub-other-params '[^doubles xs ^doubles ys])
(def ub-other-body '((loop [i 0 s 0.0]
                       (if (< i (alength xs)) (recur (inc i) (+ s (* (aget xs i) (aget ys i)))) s))))
(no-checks "a loop to one array's length reading another" ub-other-params ub-other-body)
(check-run "a loop to one array's length reading another" ub-other-params ub-other-body
           [[(da 1 2 3) (da 4 5 6)] [(da 1 2 3) (da 4 5)] [(da 1) (da 4 5)] [(da) (da)]] :raw true)

;; The fast copy has to be reachable: an entry guard asking for a length no
;; array has (ys.len > 2147483646 for an index known only below 2^31 - 1) drops
;; the checks from code that never runs. A symbolic bound is the guard to keep,
;; and only the loop's final fixpoint round records what the guard needs.
(defn- entry-guard [params body]
  (re-find #"if \(x\d+\.len <= INT32_MAX[^{]*"
           (emit/emit-region (mem/check-region (ast/analyze-region params body)) "jn_x")))
(doseq [[label params body want]
        [["a loop to xs's length reading ys guards xs.len <= ys.len" ub-other-params ub-other-body
          #"x1\.len < x2\.len \+ 1LL"]
         ["a loop below a long m guards m <= xs.len" ub-param-params ub-param-body #"x2 < x1\.len \+ 1LL"]
         ["a loop below m < 1000 guards m <= xs.len" '[^doubles xs ^long m]
          '((if (< m 1000) (loop [i 0 s 0.0] (if (< i m) (recur (inc i) (+ s (aget xs i))) s)) 0.0))
          #"x2 < x1\.len \+ 1LL"]]]
  (let [g (entry-guard params body)]
    (check-eq (str label ": the guard keeps the relation") (boolean (and g (re-find want g))) true)
    (check-eq (str label ": the guard asks for no fixed length") (when g (re-find #"\.len > \d+LL" g)) nil)))

(def ub-stencil-params '[^doubles xs])
(def ub-stencil-body '((let [n (alength xs)]
                         (loop [i 0 s 0.0]
                           (if (< i (dec n)) (recur (inc i) (+ s (aget xs (inc i)))) s)))))
(let [fast (no-checks "a stencil reading i + 1 below n - 1" ub-stencil-params ub-stencil-body)]
  ;; (inc i) is written twice; the fast copy computes it once
  (check-eq "the stencil's two (inc i) are computed once"
            (when fast (count (re-seq #"= x\d+ \+ 1;" fast))) 1))
(check-run "a stencil reading i + 1 below n - 1" ub-stencil-params ub-stencil-body
           [[(da 1 2 3)] [(da 5)] [(da)]] :raw true)

(check-run "an index one past a parameter bound still raises" '[^doubles xs ^long m]
           '((loop [i 0 s 0.0] (if (<= i m) (recur (inc i) (+ s (aget xs i))) s)))
           [[(da 1 2 3) 2] [(da 1 2 3) 3] [(da) 0]] :raw true)

;; a repeated pure expression is computed once in a block, never across a
;; branch that may not have run
(check-run "a repeated expression in one branch only" '[^long a ^long b]
           '((let [x (if (pos? a) (+ a b) 0)] (+ x (+ a b))))
           [[1 2] [-1 2] [9223372036854775807 0] [9223372036854775807 1] [-5 9223372036854775807]])

;; an accumulator that adds a bounded step once per counted iteration stays
;; within init + trips * step: a byte sum cannot overflow (scriptc's lanes.ts
;; exactness rule)
(def bsum-params '[^bytes bs])
(def bsum-body '((loop [i 0 s 0] (if (< i (alength bs)) (recur (inc i) (+ s (aget bs i))) s))))
(no-checks "a byte sum" bsum-params bsum-body)
(check-run "a byte sum" bsum-params bsum-body
           [[(byte-array [1 -2 127 -128])] [(byte-array 0)] [(byte-array (repeat 1000 -128))]] :raw true)
(let [fast (fast-of '[^longs ls]
                    '((loop [i 0 s 0] (if (< i (alength ls)) (recur (inc i) (+ s (aget ls i))) s))))]
  (check-eq "a long sum keeps its overflow check"
            (boolean (re-find #"__builtin_add_overflow\(x\d+, t" (or fast ""))) true))
(check-run "a long sum still overflows" '[^longs ls]
           '((loop [i 0 s 0] (if (< i (alength ls)) (recur (inc i) (+ s (aget ls i))) s)))
           ;; sixteen times 2^59 is 2^63
           [[(long-array [1 2 3])] [(long-array (repeat 16 576460752303423488))]])

(check-run "a count up to Long/MAX_VALUE cannot overflow its inc" '[^long n ^long k]
           '((loop [i (- n k)] (if (< i n) (recur (inc i)) i)))
           [[9223372036854775807 3] [10 2] [-9223372036854775807 1]])

(check-run "an inc past the guard still overflows" '[^long n]
           '((loop [i (- n 2)] (if (<= i n) (recur (inc i)) i)))
           [[9223372036854775807] [5]])

(check-run "rem and mod by a positive constant index an owned array" '[^long k]
           '((let [a (long-array 7)]
               (dotimes [i 20] (aset a (mod (- i k) 7) i) (aset a (rem (* i k) 7) (- i)))
               (aget a 3)))
           [[3] [-9223372036854775807] [0] [9223372036854775807]])

(check-run "a negative rem index still raises" '[^long k]
           '((let [a (double-array 7)] (aset a (rem k 7) 1.5) (aget a 0)))
           [[3] [-3] [0]])

(check-run "a helper's array parameter gets its own guard" '[^doubles xs]
           '((sum3 xs))
           [[(da 1 2 3)] [(da 1 2)] [(da 1 2 3 4)]])

;; Compile time grows with a region's size, not with how deep it nests (#2441).
;; An analysis that repeats a level's work multiplies per level, so at these
;; depths it would run for years: a row that finishes at all is linear enough,
;; and no time ratio is measured. Each shape repeats through its own path.
(defn- nested [k leaf level] (reduce (fn [in i] (level in i)) leaf (range k)))
(defn- jn [i] (symbol (str "j" i)))
(def nested-params '[^long n ^doubles a ^bytes b])
(def nested-shapes
  {"dotimes" (fn [k] (nested k '(aset a (+ (* j0 n) (rem j1 n)) 1.0)
                             (fn [in i] (list 'dotimes [(jn i) 'n] in))))
   "a long accumulator per level"
   (fn [k] (nested k '(aget b (rem j0 7))
                   (fn [in i] (list 'loop [(jn i) 0 's 0]
                                    (list 'if (list '< (jn i) 'n)
                                          (list 'recur (list 'inc (jn i)) (list '+ 's in)) 's)))))
   "one long accumulator through triangular loops"
   (fn [k] (nested k '(+ s (aget b (rem j0 7)))
                   (fn [in i] (let [top (= i (dec k))]
                                (list 'loop [(jn i) (if top 0 (list 'inc (jn (inc i)))) 's (if top 0 's)]
                                      (list 'if (list '< (jn i) 'n)
                                            (list 'recur (list 'inc (jn i)) in) 's))))))
   "a loop on another's exit path"
   (fn [k] (nested k 1 (fn [in i] (list 'loop [(jn i) 0]
                                        (list 'if (list '< (jn i) 'n) (list 'recur (list 'inc (jn i))) in)))))
   "a loop in a loop's init"
   (fn [k] (nested k 1 (fn [in i] (list 'loop [(jn i) in]
                                        (list 'if (list '< (jn i) 'n) (list 'recur (list 'inc (jn i))) (jn i))))))
   "quot of quot" (fn [k] (nested k 'n (fn [in _] (list 'quot in 3))))
   "max and abs of each other" (fn [k] (nested k 'n (fn [in _] (list 'max (list 'abs (list 'quot in 3)) 1))))
   "let in a let's init" (fn [k] (nested k 'n (fn [in _] (list 'let ['x in] '(bit-xor x 1)))))})
(doseq [[label shape] nested-shapes]
  (check-eq (str "nested 40 deep compiles: " label)
            (deref (future (string? (c-of nested-params [(shape 40)]))) 60000 :timed-out)
            true))

;; skipping the inner loops while an outer one settles loses no fact
(no-checks "five nested loops over a parameter's length" '[^doubles xs]
           '((let [n (alength xs)]
               (dotimes [i n] (dotimes [j n] (dotimes [k n] (dotimes [l n] (dotimes [m n]
                 (aset xs i (+ (aget xs j) (* (aget xs k) (aget xs l) (aget xs m)))))))))
               0.0)))
(no-checks "a byte sum over three nested loops" '[^bytes bs]
           '((loop [i 0 s 0]
               (if (< i 10)
                 (recur (inc i) (+ s (loop [j 0 t 0]
                                       (if (< j 10)
                                         (recur (inc j) (+ t (loop [k 0 u 0]
                                                               (if (< k (alength bs)) (recur (inc k) (+ u (aget bs k))) u))))
                                         t))))
                 (double s)))))
;; the code in a loop variable's init has facts too, whatever its type
(no-checks "a loop inside a double loop variable's init" '[^doubles xs]
           '((loop [i 0 t (loop [j 0 s 0.0] (if (< j (alength xs)) (recur (inc j) (+ s (aget xs j))) s))]
               (if (< i 3) (recur (inc i) (* t 2.0)) t))))
;; past the depth the analysis follows a loop's value, it assumes any long
(let [body '((loop [i 0 s 0]
               (if (< i n)
                 (recur (inc i)
                        (loop [j i s s]
                          (if (< j n)
                            (recur (inc j)
                                   (loop [k j s s]
                                     (if (< k n)
                                       (recur (inc k)
                                              (loop [l k s s]
                                                (if (< l n)
                                                  (recur (inc l)
                                                         (loop [m l s s]
                                                           (if (< m n)
                                                             (recur (inc m) (+ s (* m x)))
                                                             s)))
                                                  s)))
                                       s)))
                            s)))
                 s)))]
  (check-run "one accumulator through five triangular loops" '[^long n ^long x] body
             [[0 1] [4 3] [6 1] [5 4611686018427387904]]))

;; a user macro expands inside the region; its syntax-quoted output names
;; clojure.core/let and clojure.core/* which the region reads unqualified
(defmacro sq [x] `(let [v# ~x] (* v# v#)))
(defmacro sum-to [n] `(loop [i# 0 s# 0] (if (< i# ~n) (recur (inc i#) (+ s# i#)) s#)))
(check-run "user macros inside a region" '[^double a ^long n]
           '((+ (sq (+ a 1.0)) (double (sum-to n))))
           [[2.0 10] [-1.0 0]] :raw true)

;; --- long arrays: a borrowed one is an fxvector of fixnums ----------------------
(defn la [& xs] (long-array xs))
(def big59 576460752303423488)          ; 2^59, still a fixnum
(def past-fixnum 4611686018427387904)   ; 2^62: jolt widens a long-array to hold it

(check-run "sum a borrowed long-array" '[^longs ls]
           '((loop [i 0 s 0] (if (< i (alength ls)) (recur (inc i) (+ s (aget ls i))) s)))
           [[(la)] [(la 1 2 3)] [(la -5 big59 7)]] :raw true)
(check-run "store into a borrowed long-array" '[^longs ls]
           '((dotimes [i (alength ls)] (aset ls i (* 2 (aget ls i)))))
           [[(la 1 -2 3)] [(la big59)]])
(check-run "a store past the fixnum range raises" '[^longs ls ^long k]
           '((aset ls 0 (* (aget ls 0) k)))
           [[(la big59) 2] [(la big59) 1] [(la 3) 4]])
(check-run "a long-array already widened is refused" '[^longs ls] '((alength ls))
           [[(let [a (long-array 2)] (aset a 0 past-fixnum) a)]])
(check-run "return an owned long-array" '[^long n]
           '((let [a (long-array n)] (dotimes [i n] (aset a i (* i 3))) a))
           [[0] [4]] :raw true)
(check-run "an owned long-array result past the fixnum range widens" '[^long v]
           '((let [a (long-array 3)] (aset a 1 v) (aset a 2 7) a))
           [[5] [past-fixnum] [9223372036854775807]] :raw true)
(check-run "aclone a borrowed long-array" '[^longs ls]
           '((let [a (aclone ls)] (dotimes [i (alength a)] (aset a i (inc (aget a i)))) a))
           [[(la 1 2 3)] [(la)]] :raw true)

;; --- native helpers (defnative): one instance per call-site types ---------------
(defnative dot [xs ys]
  (loop [i 0 s 0.0] (if (< i (alength xs)) (recur (inc i) (+ s (* (aget xs i) (aget ys i)))) s)))
(defnative scaled [xs k]
  (let [a (aclone xs)] (dotimes [i (alength a)] (aset a i (* k (aget a i)))) a))
(defnative fill! [a v] (dotimes [i (alength a)] (aset a i v)))
(defnative pick-at [xs i] (aget xs i))
(defnative sum-pick [xs i j] (+ (pick-at xs i) (pick-at xs j)))
(defnative ^long fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defnative fib-nohint [n] (if (< n 2) n (+ (fib-nohint (- n 1)) (fib-nohint (- n 2)))))
(defnative leak-borrowed [xs] xs)

(check-run "one helper instantiated for double and long arrays" '[^doubles a ^longs b]
           '((+ (dot a a) (double (sum-pick b 0 1)) (sum-pick a 0 0)))
           [[(da 1 2 3) (la 1 2 3)] [(da 1.5 2) (la 2 big59)]] :raw true)
(check-run "a helper's owned result returned by the region" '[^doubles xs ^double k]
           '((scaled xs k))
           [[(da 1 2 3) 2.0] [(da) 3.0]] :raw true)
(check-run "a region-owned array lent to a helper that fills it" '[^long n]
           '((let [a (double-array n)] (fill! a 2.5) (scaled a 2.0)))
           [[0] [3]] :raw true)
(check-run "a failure in a nested helper with arrays live on both sides" '[^doubles xs ^long i]
           '((let [a (aclone xs) b (scaled a 2.0)] (+ (sum-pick b 0 i) (aget a 0))))
           [[(da 1 2 3) 2] [(da 1 2 3) 3] [(da 1 2 3) -1]])
(check-run "a recursive helper with a return hint" '[^long n] '((fib n)) [[0] [1] [15]] :raw true)

(check-run "a recursive helper's result type is inferred" '[^long n] '((fib-nohint n)) [[0] [1] [15]] :raw true)
(defnative spins [n] (spins n))
(check-reject "a helper that never returns" '[^long n] '((spins n)) #"never returns")

;; A local shadows a builtin, helper or macro of its name as it does in
;; Clojure, where the call would invoke the local's value; a region has no
;; function values, so it refuses the call rather than run the builtin.
(check-reject "a local named like a builtin is not the builtin" '[^doubles xs]
              '((let [aget 1] (aget xs 0))) #"aget is a local")
(check-reject "a parameter named like a builtin is not the builtin" '[^long inc]
              '((inc 1)) #"inc is a local")
(check-reject "a local named like a macro is not the macro" '[^long when]
              '((when true 1)) #"when is a local")
(check-run "a special form stays one under a local of its name" '[^long n]
           '((let [if 2] (if (pos? n) if 0)))
           [[1] [-1]] :raw true)

;; A namespace that excludes a builtin's clojure.core name and defines its own
;; means its own: a helper is called, a plain fn refused.
(ns native-own-names
  (:refer-clojure :exclude [max min])
  (:require [jolt.native :refer [defnative]]))
(defnative max [a b] (+ a b))
(defn min [a b] (- a b))
(ns native-test)
(binding [*ns* (the-ns 'native-own-names)]
  (check-run "a helper named like a builtin is the helper" '[^long a ^long b]
             '((max a (clojure.core/max a b))) [[2 3] [5 1]] :raw true)
  (check-reject "a fn named like a builtin is not the builtin" '[^long a ^long b]
                '((min a b)) #"not allowed in a native region: native-own-names/min"))

;; The region registry is keyed by a hash of the C: a second region that
;; arrives with the name and different C raises instead of running the first.
(check-eq "a region name registered with other C raises"
          [(do (scm/call "jolt-native-register!" "jn_collide_t" "int jn_a;")
               (scm/call "jolt-native-register!" "jn_collide_t" "int jn_a;")
               :same-ok)
           (:throw (outcome (fn [_] (scm/call "jolt-native-register!" "jn_collide_t" "int jn_b;")) nil))]
          [:same-ok "java.lang.IllegalStateException"])
(defnative ^double halve-to [x lim] (if (< x lim) x (halve-to (/ x 2.0) lim)))
(declare odd-steps)
(defnative even-steps [n] (if (zero? n) 0 (odd-steps (dec n))))
(defnative odd-steps [n] (if (zero? n) 1 (even-steps (dec n))))
(check-run "a hinted recursive helper still checks" '[^double x] '((halve-to x 1.0)) [[10.0] [0.5]] :raw true)
;; each helper's result type is solved by re-analyzing its body; the helpers it
;; calls are not redone with it, or a chain of these would double per link (#2441)
(defnative chain0 [n] (if (< n 2) n (chain0 (- n 1))))
(defmacro def-chain [k]
  `(do ~@(for [i (range 1 (inc k))]
           (let [self (symbol (str "chain" i)) below (symbol (str "chain" (dec i)))]
             (list `defnative self '[n]
                   (list 'if '(< n 1) 1 (list '+ (list self '(- n 1)) (list below '(- n 1)))))))))
(def-chain 40)
(check-eq "a chain of 40 recursive helpers compiles"
          (deref (future (string? (c-of '[^long n] '((chain40 n))))) 60000 :timed-out) true)
(check-run "a chain of recursive helpers" '[^long n] '((chain3 n)) [[0] [1] [5]] :raw true)
;; a helper typed while its caller's type was still a guess is redone with it
(declare ring-b ring-c)
(defnative ring-a [n] (if (zero? n) 0.5 (ring-b (dec n))))
(defnative ring-b [n] (if (zero? n) 1.5 (+ (ring-c (dec n)) (chain0 n))))
(defnative ring-c [n] (if (< n 1) 2.5 (if (= 0 (rem n 2)) (ring-a (dec n)) (ring-b (dec n)))))
(check-run "a ring of helpers beside a chain" '[^long n]
           '((+ (ring-a n) (ring-c (+ n 1)) (chain2 n))) [[0] [1] [6]] :raw true)

;; what needs the value of a call whose type is not solved yet has none itself:
;; it is not typed, checked or passed on until the type is known
(defnative self-plus [n] (if (< n 1) 1.5 (+ 1 (self-plus (- n 1)))))
(defnative self-not [n] (if (= n 0) true (not (self-not (- n 1)))))
(defnative self-test [n] (if (= n 0) true (if (self-test (- n 1)) false true)))
(defnative self-recur [n]
  (if (= n 0) 7 (loop [i 0 s 0] (if (< i 3) (recur (inc i) (self-recur (- n 1))) s))))
(defnative self-init [n]
  (if (= n 0) 7 (loop [i 0 s (self-init (- n 1))] (if (< i 3) (recur (inc i) (+ s 1)) s))))
(defnative self-count [n]
  (if (< n 1) 2 (loop [i 0 s 0] (if (< i (self-count (- n 1))) (recur (inc i) (+ s 2)) s))))
(defnative self-dotimes [n]
  (if (< n 1) 2 (let [a (long-array 1)]
                  (dotimes [i (self-dotimes (- n 1))] (aset a 0 (+ i (aget a 0))))
                  (+ 1 (aget a 0)))))
(defnative self-array [n]
  (if (= n 0) (double-array 3) (let [a (self-array (- n 1))] (aset a 0 (+ 1.0 (aget a 0))) a)))
(defnative self-mc [n] (if (> n 100) (- n 10) (self-mc (self-mc (+ n 11)))))
(doseq [[label body] '{"an operand" (self-plus n)
                       "not's argument" (if (self-not n) 1 0)
                       "a test" (if (self-test n) 1 0)
                       "a recur argument" (self-recur n)
                       "a loop init" (self-init n)
                       "a loop's bound" (self-count n)
                       "a dotimes count" (self-dotimes n)
                       "an array" (aget (self-array n) 0)
                       "its own argument" (self-mc n)}]
  (check-run (str "a recursive helper's call as " label) '[^long n] [body] [[0] [1] [4]] :raw true))
;; a helper with no base case of its own, typed while its caller's is a guess
(declare self-b)
(defnative self-a [n] (if (< n 1) 1 (self-b (- n 1))))
(defnative self-b [n] (if (= 0 (rem n 2)) (self-b (- n 1)) (self-a (- n 1))))
(check-run "a helper whose only base case is its caller's" '[^long n] '((self-a n)) [[0] [2] [5]] :raw true)
(defnative self-never [n] (if (< n 0) (+ 1 (self-never n)) (self-never n)))
(check-reject "a helper whose every path calls itself" '[^long n] '((self-never n)) #"never returns")
;; an attempt that guessed wrong leaves no instance behind
(defnative twice [x] (+ x x))
(defnative self-twice [n] (if (< n 1) 1.5 (twice (self-twice (- n 1)))))
(check-eq "only the instances a region calls are emitted"
          (sort (map (juxt :sym :types) (:instances (ast/analyze-region '[^long n] '((self-twice n))))))
          '([native-test/self-twice [:long]] [native-test/twice [:double]]))
(check-run "a recursive helper's call passed to a helper" '[^long n] '((self-twice n)) [[0] [3]] :raw true)
;; code after a call that never returns is dropped, whatever types it has
(defnative spin [n] (loop [i n] (recur (rem (+ i 1) 7))))
(check-run "the values of a call that never returns" '[^long n]
           '((if (< n 0) (aget (double-array 1) (spin n)) 1.0)
             (if (< n 0) (loop [a (double-array 1)] (recur (spin n))) 1.0)
             (if (< n 0) (alength (spin n)) 2)) [[3]])
;; a group of mutually recursive helpers: re-solving each from scratch at every
;; attempt of the one before it would take 2^30 analyses
(defmacro def-ring [k]
  (let [nm (fn [i] (symbol (str "loop" i)))]
    `(do (declare ~@(map nm (range k)))
         ~@(for [i (range k)]
             (list `defnative (nm i) '[n]
                   (list 'if '(< n 1) i (list '+ (list (nm i) '(- n 1)) (list (nm (mod (inc i) k)) '(- n 1))
                                              '(loop0 (- n 2)))))))))
(def-ring 30)
(check-eq "30 mutually recursive helpers compile"
          (deref (future (string? (c-of '[^long n] '((loop0 n))))) 60000 :timed-out) true)
(check-run "mutually recursive helpers that also call themselves" '[^long n] '((loop0 n)) [[0] [4]] :raw true)
;; an array handed down more helpers than the ownership pass once had rounds
(defnative take0 [a] a)
(defmacro def-takes [k]
  `(do ~@(for [i (range 1 (inc k))]
           (list `defnative (symbol (str "take" i)) '[a] (list (symbol (str "take" (dec i))) 'a)))))
(def-takes 80)
;; a docstring before the parameters, as defn takes one
(defnative ^double doc-half "Half of x." [x] (/ x 2.0))
(defnative doc-on "One body per platform." [x] (on :default (* x 3)))
(defnative no-doc [x y] "a string body is not a docstring" (+ x y))
(check-eq "defnative's docstring and arglists are the var's"
          (mapv (comp (juxt :doc :arglists) meta) [#'doc-half #'doc-on #'no-doc])
          '[["Half of x." ([x])] ["One body per platform." ([x])] [nil ([x y])]])
(check-run "documented helpers" '[^double x ^long n] '((+ (doc-half x) (doc-on n))) [[3.0 2]] :raw true)
(check-eq "defnative without a parameter vector is refused"
          (try (macroexpand-1 '(jolt.native/defnative nope "Doc only.")) :accepted
               (catch Throwable e (boolean (re-find #"nope: expected a parameter vector" (str (.getMessage e) (some-> (.getCause e) .getMessage))))))
          true)
(check-run "an array taken through 80 helpers" '[^long n] '((alength (take80 (double-array n)))) [[4]] :raw true)

(check-run "mutual recursion between helpers is inferred" '[^long n] '((+ (even-steps n) (odd-steps n))) [[0] [7]] :raw true)

;; recursion deeper than the thread's C stack raises StackOverflowError, as the
;; JVM does, instead of crashing the process; what was live is still freed
(defnative ^long down [n] (if (zero? n) 0 (+ 1 (down (dec n)))))
(defnative ^doubles eat [a n] (if (<= n 0) a (let [r (eat a (dec n))] (aset r 0 1.0) r)))
(let [deep-c (compile-region '[^long n] '((down n)))
      deep-arr-c (compile-region '[^long n] '((alength (eat (double-array 3) n))))
      soe {:throw "java.lang.StackOverflowError" :msg nil}]
  ;; cc's C, then the JIT's
  (doseq [[how deep deep-arr] [["" deep-c deep-arr-c] [" (JIT)" (:jit deep-c) (:jit deep-arr-c)]]]
    (check-eq (str "shallow helper recursion" how) (outcome #(apply (:call deep) %) [1000]) {:value 1000})
    (check-eq (str "deep helper recursion raises StackOverflowError" how)
              (outcome #(apply (:call deep) %) [100000000]) soe)
    (check-eq (str "deep helper recursion in a future raises StackOverflowError" how)
              @(future (outcome #(apply (:call deep) %) [100000000])) soe)
    (check-eq (str "the region still runs after a stack overflow" how) (outcome #(apply (:call deep) %) [10]) {:value 10})
    (check-eq (str "deep recursion holding a taken array raises StackOverflowError" how)
              (outcome #(apply (:call deep-arr) %) [100000000]) soe)
    (check-eq (str "the taken array is freed on the overflow" how) ((:live deep-arr)) 0)
    (check-eq (str "no bad free on the overflow" how) ((:bad deep-arr)) 0))
  (check-eq "a region without recursion has no stack guard"
            (str/includes? (:c (compile-region '[^long n] '((sum-pick (long-array 3) 0 n)))) "JN_FRAME() <") false)
  (check-eq "a recursive helper checks the stack" (str/includes? (:c deep-c) "JN_FRAME() <") true))

;; an if with a value on one branch and nil on the other can only answer nil (a
;; region has no nullable values), so where its value is used it is refused,
;; pointing at the missing else; plain Clojure would answer the value
(def missing-else #"answers nil on both branches.*(line \d+)?")
(check-reject "a when beside nil" '[^long x] '((when (> x 0) (* x 2))) missing-else)
(check-reject "an if beside nil in a let" '[^long x] '((let [y 1] (if (> x 0) (+ x y) nil))) missing-else)
(check-reject "a one-armed if" '[^double x] '((if (< x 1.0) 2.0)) missing-else)
(check-reject "a nil then beside a value" '[^long x] '((if (> x 0) nil x)) missing-else)
(check-reject "a when-not beside nil" '[^long x] '((when-not (> x 0) x)) missing-else)
(check-reject "an if-not beside nil" '[^long x] '((if-not (> x 0) x)) missing-else)
(check-reject "a cond without a catch-all" '[^long x] '((cond (< x 0) -1 (= x 0) 0)) missing-else)
(check-reject "a when as a do's value" '[^long x] '((do (inc x) (when (> x 0) x))) missing-else)
(check-reject "a when inside a value if" '[^long x ^boolean b] '((if b (when (> x 0) x) nil)) missing-else)
(check-reject "a when as a loop's value" '[^long n]
              '((loop [i 0] (if (< i n) (recur (inc i)) (when (> i 3) i)))) missing-else)
(check-reject "a when in an operand" '[^long x] '((+ 1 (when (> x 0) x))) missing-else)
(check-reject "a when as a let init" '[^long x] '((let [y (when (> x 0) x)] 1)) missing-else)
(check-reject "a when as a test" '[^long x] '((if (when (> x 0) true) 1 2)) missing-else)
(check-reject "a when as an aset value" '[^doubles a ^long x] '((aset a 0 (when (> x 0) 1.0)) 0) missing-else)
(defnative maybe-five [c] (when c 5))
(check-reject "a helper's when beside nil" '[^boolean c] '((maybe-five c)) missing-else)
(check-reject "a helper's when in an operand" '[^boolean c] '((+ 1 (maybe-five c))) missing-else)
(defnative maybe-cond [x] (cond (pos? x) 1 (neg? x) -1))
(check-reject "a helper's cond without a catch-all" '[^long x] '((maybe-cond x)) missing-else)
;; statement position discards the value, so the same forms still compile there
(check-run "a when in statement position" '[^doubles a ^long x]
           '((when (> x 0) (aset a 0 2.0)) (aget a 0)) [[(da 1.0) 3] [(da 1.0) -1]] :raw true)
(check-run "a cond without a catch-all in statement position" '[^doubles a ^long x]
           '((cond (> x 0) (aset a 0 2.0) (< x 0) (aset a 0 3.0)) (aget a 0))
           [[(da 1.0) 3] [(da 1.0) -1] [(da 1.0) 0]] :raw true)
(check-run "a when in a dotimes body" '[^doubles a]
           '((dotimes [i (alength a)] (when (neg? (aget a i)) (aset a i 0.0))) (aget a 1))
           [[(da 1.0 -2.0 3.0)]] :raw true)
(defnative clamp-first! [a] (when (> (aget a 0) 1.0) (aset a 0 1.0)))
(check-run "a helper's when called as a statement" '[^doubles a]
           '((clamp-first! a) (aget a 0)) [[(da 5.0)] [(da 0.5)]] :raw true)
;; a nil-armed if whose other branch has no value either is not a dropped value
(check-run "a when around a statement-only body as the result" '[^long n]
           '((when (> n 0) (dotimes [i n] (inc i)))) [[3] [0]])
;; a cond ending in a `true` or `:else` clause never reaches (cond)'s nil, so it
;; answers its clauses' values like plain Clojure
(check-run "a cond with a true catch-all answers its value" '[^double x]
           '((cond (< x 0.0) 1.0 (< x 1.0) 2.0 true 3.0)) [[-1.0] [0.5] [2.0]] :raw true)
(check-run "a cond with an :else catch-all answers its value" '[^long x]
           '((cond (< x 0) -1 (= x 0) 0 :else (* x 2))) [[-5] [0] [7]] :raw true)
(check-run "a cond catch-all inside a loop" '[^long n]
           '((loop [i 0 s 0] (if (< i n) (recur (inc i) (+ s (cond (zero? (rem i 2)) i :else 1))) s)))
           [[0] [5] [10]] :raw true)
(defnative sign-of [x] (cond (pos? x) 1 (neg? x) -1 :else 0))
(check-run "a helper's cond catch-all answers its value" '[^long x] '((sign-of x)) [[4] [-4] [0]] :raw true)
(check-run "when true answers its body" '[^long x] '((when true (+ x 1))) [[1]] :raw true)
;; any test the form settles takes its branch without analyzing the other:
;; (not <literal>) from when-not / if-not, false and nil, other truthy literals
(check-run "when-not false answers its body" '[^long x] '((when-not false (+ x 3))) [[1]] :raw true)
(check-run "if-not false with a nil else answers its then" '[^double x]
           '((if-not false (+ x 3.0) nil)) [[1.0]] :raw true)
(check-run "if false with a nil then answers its else" '[^double x]
           '((if false nil (+ x 4.0))) [[1.0]] :raw true)
(check-run "if nil answers its else" '[^long x] '((if nil (+ x 1) (+ x 5))) [[1]] :raw true)
(check-run "a cond with a number or string catch-all answers its value" '[^double x]
           '((+ (cond (< x 0.0) 1.0 1 6.0) (cond (< x 0.0) 1.0 "else" 7.0))) [[-1.0] [0.5]] :raw true)
(check-reject "a cond without a catch-all is refused where its value is used" '[^long x]
              '((cond (> x 0) (* x 2) (< x 0) (- x))) missing-else)

(check-reject "a helper returning an array the region borrowed" '[^doubles xs] '((alength (leak-borrowed xs)))
              #"only borrowed from its caller.*pass \(aclone x\)")
(check-reject "moving the array a helper borrows in a sibling argument" '[]
              '((let [a (double-array 3)] (pick-at a (let [b a] 0)))) #"after it was given away")
;; the helper may free what it takes before it reads what it borrows, so one
;; array in both a borrowed and a taken position is refused in either order
(defnative borrow-then-take [a b] (let [r (if (> (alength a) 3) b (double-array 1))] (aget a 0) r))
(check-reject "an array both borrowed and taken by one helper call" '[^long n]
              '((let [x (double-array n)] (borrow-then-take x x))) #"after it was given away")

;; an owned array result's C buffer is freed even when the stub cannot make the
;; array to copy it into (an invalid length stands in: a Chez heap that runs out
;; aborts the process): the error propagates and the buffer reaches the region's _free
(doseq [[wrap extra] [["jolt-native-wrap-doubles" ""]
                      ["jolt-native-wrap-longs" " (lambda (p i) 0)"]]]
  (let [freed (scm/eval-string
               (str "(let ((freed -1)) (guard (e (#t freed)) (" wrap " -1 7"
                    " (lambda (v p n) (error 'copy-out \"must not run\"))" extra
                    " (lambda (p) (set! freed p))) -2))"))]
    (when-not (= 7 freed)
      (fail! (str wrap ": a failed result allocation freed " freed ", want the buffer 7")))))

;; --- review follow-ups ----------------------------------------------------------
;; an owned array in a branch of a unit if (a when) is freed in that branch
(check-run "an array in a when inside a loop is freed each iteration" '[^long n ^boolean c]
           '((loop [i 0] (if (< i n) (do (when c (double-array 100)) (recur (inc i))) i)))
           [[3 true] [3 false] [0 true]])
(check-run "an owned array as one branch of a unit if" '[^boolean c]
           '((let [a (double-array 3)] (if c a nil) 1))
           [[true] [false]])
;; a negated negative literal is -(x) in C, not a decrement
(check-run "negating negative literals" '[^long k]
           '((+ (- -5) k (long (- -1.5))))
           [[1]])
;; the JVM's long quot wraps Long/MIN_VALUE / -1; / by zero is the JVM's message
(check-run "quot of Long/MIN_VALUE by -1 wraps" '[^long a ^long b]
           '((quot a b))
           [[Long/MIN_VALUE -1] [7 -1] [7 2] [7 0]])
(check-reject "dotimes over a double count" '[^double x]
              '((dotimes [i x] nil) 0) #"dotimes takes a long count")

;; --- failures: same exception as Jolt, nothing leaked -------------------------

;; the index cast runs before aset's value (as on the JVM); its failure frees what
;; is live THEN, not what the value expression would have allocated or consumed
(check-run "an index overflow before aset's value, inside a loop with temporaries" '[^doubles xs ^long big]
           '((loop [i 0 s 0.0]
               (if (< i 3)
                 (recur (inc i) (+ s (aset xs (if (= i 2) big 0) (aget (double-array 2) 0))))
                 s)))
           [[(da 1 2 3) 4294967296] [(da 1 2 3) 1]])
(check-run "an index overflow before a value that moves an owned array" '[^doubles xs ^long big]
           '((let [a (double-array 2)] (aset xs big (let [b a] (aget b 0)))))
           [[(da 1 2 3) 4294967296] [(da 1 2 3) 1]])

;; --- inferred ownership: a helper takes the arrays it gives away ----------------
(defnative keep-it [a] a)
(defnative maybe-keep [a c] (if c a (double-array 1)))
(defnative pass-on [a] (keep-it a))
(defnative ^doubles drain [a n] (if (<= n 0) a (drain a (dec n))))

(check-run "a helper that returns its argument takes it" '[]
           '((let [a (double-array 3)] (aset a 0 1.5) (keep-it a)))
           [[]] :raw true)
(check-run "a helper that takes on one path frees it on the other" '[^boolean c]
           '((let [a (double-array 2)] (alength (maybe-keep a c))))
           [[true] [false]] :raw true)
(check-run "taken through another helper" '[] '((let [a (double-array 2)] (aset a 1 3.0) (pass-on a))) [[]] :raw true)
(check-run "taken through recursion" '[^long n] '((drain (double-array 3) n)) [[0] [5]] :raw true)
(check-reject "using an array after a helper took it" '[]
              '((let [a (double-array 3) b (keep-it a)] (aget a 0)))
              #"after it was given away \(moved\); native-test/keep-it took ownership of its 1st argument \(it returns it\)")
(check-reject "the explanation follows a transitive take" '[]
              '((let [a (double-array 3) b (pass-on a)] (alength a)))
              #"native-test/pass-on took ownership of its 1st argument \(it passes it to native-test/keep-it, which takes it\)")
(check-reject "a taking helper in a loop iteration that continues" '[]
              '((let [a (double-array 1)] (loop [i 0] (if (< i 3) (let [b (keep-it a)] (recur (inc i))) 0))))
              #"loop iteration that continues")

;; --- failures: same exception as Jolt, nothing leaked -------------------------


(check-run "out of bounds with live arrays" '[^long i]
           '((let [a (double-array 4) b (double-array 2)] (aset a 0 1.0) (+ (aget a i) (aget b 0))))
           [[0] [4] [-1] [4294967296]] :raw true)

(check-run "out of bounds inside a loop with a temporary" '[^long k]
           '((loop [i 0 s 0.0]
               (if (< i 10)
                 (let [t (double-array 3)] (recur (inc i) (+ s (aget t (if (= i k) 3 0)))))
                 s)))
           [[-1] [0] [9]])

(check-run "long overflow" '[^long a ^long b]
           '((+ a b))
           [[1 2] [9223372036854775807 1] [-9223372036854775808 -1]])

(check-run "left fold contagion" '[^long a]
           '((+ a 1 1.5))
           [[1] [9223372036854775807]])

(check-run "double first, no overflow" '[^long a]
           '((+ 1.5 a 1))
           [[9223372036854775807]] :raw true)

(check-run "quot rem mod" '[^long a ^long b]
           '((let [q (quot a b) r (rem a b) m (mod a b)] (+ (* q 1000000) (* r 1000) m)))
           [[7 2] [-7 2] [7 -2] [-7 -2] [5 0] [-9223372036854775808 -1]])

(check-run "array size is Number.intValue" '[^long n] '((alength (double-array n)))
           [[3] [0] [-2] [4294967296] [4294967297] [2147483648] [9223372036854775807] [-4294967295]]
           :raw true)

(check-run "long of double" '[^double d]
           '((long d))
           [[1.5] [-3.7] [9.223372036854775808E18] [-9.223372036854775808E18]
            [1e30] [-1e30] [##NaN] [##Inf] [##-Inf]] :raw true)

(check-run "error after allocations in both branches" '[^boolean c ^long i]
           '((let [a (double-array 2)]
               (if c (let [b (double-array 3)] (aget b i)) (aget a i))))
           [[true 1] [true 3] [false 2]])

(check-run "comparisons and math" '[^long a ^double b]
           '((if (and (< a b) (== a 2) (not= a 3))
               (+ (Math/sqrt b) (Math/pow b 2.0) (Math/floor b))
               (Math/atan2 b (double a))))
           [[2 2.5] [3 2.5] [2 -0.0] [2 ##NaN]] :raw true)
;; Java's pow, not C's: a NaN exponent, or ±1 to an infinite power, is NaN
(when-let [c (check-run "Math/pow takes Java's special cases" '[^double a ^double b]
                        '((Math/pow a b))
                        [[1.0 ##NaN] [-1.0 ##Inf] [1.0 ##-Inf] [2.0 10.0] [##NaN 0.0]] :raw true)]
  (let [f (checked (:region c) (:call c))]
    (check-eq "C Math/pow 1.0 ##NaN" (Double/isNaN (f 1.0 ##NaN)) true)
    (check-eq "C Math/pow -1.0 ##Inf" (Double/isNaN (f -1.0 ##Inf)) true)))
;; max, min and abs (#2427), in both spellings, over one type. Each answers as
;; the same call outside a region, signed zeros and NaN included: max and min
;; over ^double as Chez's flmax and flmin, Math/max and Math/min as Java's. The
;; one exception is (abs Long/MIN_VALUE), a bignum outside a region, which
;; overflows here as (- Long/MIN_VALUE) does.
(check-run "max, min and abs over longs" '[^long a ^long b ^long c]
           '((+ (* 1000000 (max a b c)) (* 1000 (min a b)) (abs c)))
           [[1 5 3] [9 -5 -3] [-7 -7 0] [0 0 -400]] :raw true)
(check-run "Math/max, Math/min and Math/abs over longs" '[^long a ^long b]
           '((- (* 1000 (Math/max a b)) (* 10 (Math/min a b)) (Math/abs b)))
           [[1 5] [9 -5] [-7 -7]] :raw true)
(check-run "max, min and abs over doubles" '[^double a ^double b]
           '((+ (max a b) (min a b 4.0) (abs a)))
           [[1.5 2.5] [2.5 -1.5] [##NaN 1.0] [1.0 ##NaN] [##-Inf 3.0] [-0.0 7.0]] :raw true)
(check-run "Math/max, Math/min and Math/abs over doubles" '[^double a ^double b]
           '((* (Math/max a b) (Math/min a b) (Math/abs a)))
           [[1.5 2.5] [-2.5 -1.5] [##NaN 1.0] [1.0 ##NaN] [##Inf 3.0]] :raw true)
(check-run "a clamped index and an abs index are in bounds" '[^doubles xs ^long i]
           '((+ (aget xs (max 0 (min i 2))) (aget xs (abs (rem i 3)))))
           [[(da 1.0 2.0 4.0) -5] [(da 1.0 2.0 4.0) 1] [(da 1.0 2.0 4.0) 7] [(da 1.0 2.0 4.0) Long/MIN_VALUE]]
           :raw true)
(def signed-zeros [[0.0 -0.0] [-0.0 0.0] [-0.0 -0.0] [0.0 0.0] [##NaN -0.0] [-0.0 ##NaN]])
(check-run "max of signed zeros" '[^double a ^double b] '((max a b)) signed-zeros :raw true)
(check-run "min of signed zeros" '[^double a ^double b] '((min a b)) signed-zeros :raw true)
(check-run "max of three with a signed zero" '[^double a ^double b ^double c]
           '((max a b c)) [[-0.0 0.0 -0.0] [0.0 -0.0 0.0] [-1.0 -0.0 0.0]] :raw true)
(check-run "Math/max of signed zeros" '[^double a ^double b] '((Math/max a b)) signed-zeros :raw true)
(check-run "Math/min of signed zeros" '[^double a ^double b] '((Math/min a b)) signed-zeros :raw true)
(check-run "abs of a signed zero" '[^double a] '((abs a)) [[-0.0] [0.0]] :raw true)
(check-run "Math/abs of Long/MIN_VALUE wraps" '[^long a] '((Math/abs a)) [[Long/MIN_VALUE] [-3]] :raw true)
(when-let [c (check-run "abs of Long/MIN_VALUE overflows" '[^long a] '((abs a)) [[Long/MIN_VALUE] [-3]])]
  (let [f (checked (:region c) (:call c))]
    (check-eq "C abs Long/MIN_VALUE" (try (f Long/MIN_VALUE) :no-throw
                                          (catch ArithmeticException e (.getMessage e)))
              "integer overflow")
    (check-eq "C abs -3" (f -3) 3)))
(check-run "abs of literals and of a nested abs" '[^long a]
           '((+ (abs -5) (abs (abs a)) (Math/abs (Math/abs (Math/abs a))) (bit-and 7 (Math/abs -9223372036854775807))))
           [[-3] [4]] :raw true)
(check-run "abs of the least long, a literal" '[^long a] '((+ a (abs -9223372036854775808))) [[1]])
(check-run "Math/abs of signed zeros and NaN" '[^double a] '((Math/abs a)) [[-0.0] [0.0] [##NaN] [##-Inf]] :raw true)
(check-reject "max over a long and a double" '[^long a ^double b] '((max a b)) #"all longs or all doubles")
(check-reject "Math/min over a long and a double" '[^long a ^double b] '((Math/min a b)) #"all longs or all doubles")
(check-reject "Math/max takes two" '[^double a] '((Math/max a)) #"takes two arguments")
(check-reject "abs takes one" '[^long a ^long b] '((abs a b)) #"takes one argument")
(check-reject "max needs an argument" '[^long a] '((max)) #"needs at least one argument")
;; quot and rem over longs are Java's / and %, "/ by zero"; mod is a Clojure fn
;; over Objects, "Divide by zero", as the same body outside a region says
(check-run "quot by zero is / by zero" '[^long a ^long b] '((quot a b)) [[7 0] [7 2]] :raw true)
(check-run "rem by zero is / by zero" '[^long a ^long b] '((rem a b)) [[7 0] [7 2]] :raw true)
(check-run "mod by zero is Divide by zero" '[^long a ^long b]
           '((mod a b))
           [[7 0] [-7 2]] :raw true)

;; --- rejected programs --------------------------------------------------------

(check-reject "use after move" '[]
              '((let [a (double-array 1) b a] (aget a 0))) #"after it was given away")
(check-reject "moved in one branch, used after the if" '[^boolean c]
              '((let [a (double-array 1)] (if c (let [b a] 0.0) 0.0) (aget a 0))) #"after it was given away")
(check-reject "outer value moved in a continuing iteration" '[]
              '((let [a (double-array 1)] (loop [i 0] (if (< i 3) (let [b a] (recur (inc i))) 0))))
              #"loop iteration that continues")
(check-reject "outer value passed to recur" '[]
              '((let [a (double-array 1)] (loop [i 0 x (double-array 1)] (if (< i 3) (recur (inc i) a) x))))
              #"loop iteration that continues")
(check-reject "returning a borrowed array" '[^doubles xs] '(xs) #"borrowed")
;; found by the random programs: the index moved the array aset was borrowing,
;; freeing it before the store (a use after free the allocator trapped on)
(check-reject "an argument moves the array the op borrows" '[]
              '((let [a (double-array 4)] (aset a (let [b a] 0) 1.0))) #"after it was given away")
(check-reject "non-boolean test" '[^long n] '((if n 1 2)) #"must be a boolean")
(check-reject "long division" '[^long a] '((/ a 2)) #"ratio")
(check-reject "= across number types" '[^long a] '((= a 1.0)) #"same scalar type")
(check-reject "unhinted parameter" '[a] '(a) #"needs a type hint")
(check-reject "recur type mismatch" '[]
              '((loop [s 0] (if (< s 3) (recur (+ s 0.5)) s))) #"initialize it with a double")
(check-reject "recur not in tail position" '[]
              '((loop [i 0] (do (recur (inc i)) i))) #"tail position")
(check-reject "unknown function" '[^long a] '((println a)) #"not allowed")
;; the head is judged before its arguments: an unsupported call names itself,
;; not whichever unsupported argument it was passed
(check-reject "unknown function, unsupported argument" '[^long a]
              '((println "hi")) #"not allowed in a native region: println")
;; a program that makes regions runs with *ns* at user, so its own helper's name
;; means nothing there: say where the name was looked up
(check-reject "a name nothing defines says where it was looked up" '[^long a]
              '((no-such-helper a)) #"no-such-helper, which names nothing in native-test")
(check-reject "unknown function, function argument" '[^doubles xs]
              '((map inc xs)) #"not allowed in a native region: map")
;; a literal carries no line of its own: report the enclosing form's
(check-reject "literal reports its form's line" '[^long a]
              (list (with-meta '(+ a :k) {:line 7})) #"not allowed in a native region: :k \(line 7\)")
;; a body that is only a literal reports the line of the (native ...) form
(let [m (try (eval (with-meta '(jolt.native/native [^long a] :k) {:line 31})) nil
             (catch Throwable e (ex-message e)))]
  (when-not (and m (re-find #":k \(line 31\)" m))
    (fail! (str "bare literal body reports the native form's line: got " (pr-str m)))))
;; a literal in a helper's body reports the helper's line, not its caller's
(eval (with-meta '(jolt.native/defnative literal-helper [x] :k) {:line 501}))
(check-reject "helper literal reports the helper's line" '[^long a]
              (list (with-meta '(literal-helper a) {:line 7})) #":k \(line 501\)")

;; --- stack arrays: small constant-size arrays that stay in the function -----
;; (jolt.native.stack) live in a frame buffer: no calloc, no free. The tracker
;; would count a free of one as a bad free.

(defn- stack-arrays [src] (count (re-seq #"_buf\[" src)))

(check-eq "a temporary per iteration is not heap-allocated"
          (boolean (re-find #"\.data = JN_CALLOC\("
                            (c-of '[^long n]
                                  '((loop [i 0 s 0.0]
                                      (if (< i n)
                                        (recur (inc i) (let [t (double-array 3)] (aset t 1 2.0) (+ s (aget t 1))))
                                        s))))))
          false)
(check-eq "the region's result stays on the heap"
          (stack-arrays (c-of '[] '((let [a (double-array 3)] (aset a 0 1.0) a)))) 0)
(check-eq "an array carried by recur stays on the heap"
          (stack-arrays (c-of '[^long n]
                              '((loop [a (double-array 2) i 0]
                                  (if (< i n) (recur (let [b (double-array 2)] (aset b 0 (aget a 0)) b) (inc i))
                                      (aget a 0))))))
          0)
(check-eq "an array a helper takes stays on the heap"
          (stack-arrays (c-of '[] '((let [a (double-array 3)] (alength (keep-it a)))))) 0)
(check-eq "an array a helper only borrows goes on the stack"
          (stack-arrays (c-of '[] '((let [a (double-array 3)] (aset a 0 2.0) (dot a a))))) 1)
(check-eq "a name that may hold a heap array keeps both on the heap"
          (stack-arrays (c-of '[^doubles xs ^boolean c]
                              '((let [a (if c (double-array 3) (aclone xs))] (aget a 0)))))
          0)
;; the frees a failing check owes are written once per array, at the function's
;; end: inlined at each check they made the C of a real kernel 1.3 MB (#2441)
(let [names (mapv #(symbol (str "a" %)) (range 30))
      body [(list 'let (vec (mapcat (fn [a] [a '(double-array n)]) names))
                  (cons 'do (map (fn [a] (list 'aset a 'k 1.0)) names))
                  (list '+ (list 'aget 'a0 'k) (list 'aget 'a29 'k)))]
      entry (let [src (c-of '[^long n ^long k] body)] (subs src (str/index-of src "double jn_x(")))]
  ;; the frees on the way out, and one shared exit per array
  (check-eq "thirty arrays and their checks share their failure exits"
            (count (re-seq #"JN_FREE\(" entry)) 60)
  (check-run "a failure frees the arrays made so far" '[^long n ^long k] body
             [[3 1] [3 3] [3 -1] [-1 0] [0 0]]))
(check-eq "a size past the cap stays on the heap"
          (stack-arrays (c-of '[] '((let [a (double-array 300)] (aget a 0))))) 0)

;; The JIT compiles with no system headers, so the prelude's __MIRC__ block
;; declares each C library function the emitted C calls. One it misses still
;; compiles, as a call with no prototype, which MIR passes as variadic: on
;; Apple arm64 that puts every argument on the stack, so the callee reads its
;; registers and a stack array's memset faulted there. Linux passes the same
;; call in registers, so this checks the declarations on every platform.
(def ^:private c-library
  '#{memset memcpy memmove memcmp calloc malloc realloc free abort
     sqrt sin cos tan exp log floor ceil pow atan2 fabs fmod})

(defn- mirc-block [src] (second (re-find #"(?s)#ifdef __MIRC__(.*?)#else" src)))

(defn- prototyped [block]
  (set (map (comp symbol second)
            (re-seq #"\b(?:void|double|int|int64_t|size_t)\s*\*?\s*([a-z_][a-z0-9_]*)\([^)]" block))))

(defn- called [src]
  (let [rest-of (str/replace src (mirc-block src) "")]
    (set (filter #(re-find (re-pattern (str "\\b" % "\\(")) rest-of) c-library))))

;; The C the region itself emits, past the prelude (whose last block is the
;; allocation hooks), with each hook read as the function it calls: the
;; prelude's own #define JN_CALLOC(...) calloc(...) is not a region calling it.
(defn- region-calls [src]
  (let [body (subs src (str/index-of src "#endif" (str/index-of src "#define JN_FREE(p) free(p)")))]
    (into (set (filter #(re-find (re-pattern (str "\\b" % "\\(")) body) c-library))
          (keep (fn [[m f]] (when (str/includes? body m) f))
                {"JN_CALLOC(" 'calloc "JN_MALLOC(" 'malloc "JN_FREE(" 'free}))))

(let [srcs [(c-of '[^long i] '((let [a (double-array 4)] (aget a i))))
            (c-of '[^long i] '((let [a (long-array 7)] (aset a i 5) (aget a 0))))
            (c-of '[^long n] '((let [a (double-array n)] (aset a 0 1.0) a)))
            (c-of '[^doubles xs] '((let [b (aclone xs)] (aget b 0))))
            (c-of '[^double x] '((+ (Math/sqrt x) (Math/pow x 2.0) (Math/atan2 x 1.0))))]
      calls (apply set/union (map called srcs))
      decls (prototyped (mirc-block (first srcs)))]
  (check-eq "the regions call memset, calloc and memcpy"
            (every? (apply set/union (map region-calls srcs)) '[memset calloc memcpy]) true)
  (check-eq "a region that allocates nothing calls no calloc"
            (contains? (region-calls (c-of '[^long n] '((+ n 1)))) 'calloc) false)
  (check-eq "the JIT prelude prototypes every C library function the C calls"
            (sort (remove decls calls)) ()))

(check-run "a stack temporary is zeroed each time it is made" '[^long n]
           '((loop [i 0 s 0.0]
               (if (< i n)
                 (recur (inc i) (let [t (double-array 2)] (aset t 0 (+ (aget t 0) 1.0)) (+ s (aget t 0))))
                 s)))
           [[0] [3] [10]])

(check-run "an error with stack arrays live frees only the heap ones" '[^doubles xs ^long k]
           '((let [t (double-array 4) h (aclone xs)]
               (aset t 1 (aget h 0))
               (aset t k 1.0)
               (+ (aget t 1) (aget h 0))))
           [[(da 1 2) 2] [(da 1 2) 9] [(da) 0]])

(check-run "stack long-arrays and a borrowing helper" '[^long n]
           '((let [a (long-array 5)]
               (dotimes [i 5] (aset a i (* i n)))
               (let [b (long-array 5)] (dotimes [i 5] (aset b i 1)) (dot a b))))
           [[3] [0] [-4]])

;; --- scalar replacement: a stack array used only at constant indexes ---------

(defn- scalar-locals [src] (count (re-seq #"_e[0-9]+ = 0;" src)))

(check-eq "a constant-index temporary becomes locals"
          (let [src (c-of '[^long n]
                          '((loop [i 0 s 0.0]
                              (if (< i n)
                                (recur (inc i) (let [t (double-array 3)]
                                                 (aset t 0 (double i)) (aset t 2 1.0)
                                                 (+ s (aget t 0) (aget t 2) (double (alength t)))))
                                s))))]
            [(pos? (scalar-locals src)) (stack-arrays src)])
          [true 0])
(check-eq "a variable index keeps the array in memory"
          (stack-arrays (c-of '[^long k] '((let [t (double-array 3)] (aset t 0 1.0) (aget t (rem k 3)))))) 1)
(check-eq "a helper call keeps the array in memory"
          (stack-arrays (c-of '[] '((let [t (double-array 3)] (aset t 0 2.0) (dot t t))))) 1)
(check-eq "a constant index past the end keeps the array in memory"
          (stack-arrays (c-of '[^boolean c] '((let [t (double-array 2)] (if c (aget t 5) (aget t 1)))))) 1)

;; an owned helper parameter has no site of its own: a name that can be it or a
;; stack array stays on the heap, scalarized neither, and is freed as a whole
(defnative pick-own [c xs] (let [x (if c (double-array 2) xs)] (aget x 0)))
(defnative pick-own-at [c xs i] (let [x (if c (double-array 2) xs)] (aget x i)))
(check-run "a stack site and an owned parameter in one name" '[^long n]
           '((let [a (double-array n)] (aset a 0 5.0) (pick-own (< n 0) a)))
           [[3] [1] [0]] :raw true)
(check-run "the same at a variable index" '[^long n ^long i]
           '((let [a (double-array n)] (aset a 0 5.0) (pick-own-at (< n 0) a i)))
           [[3 0] [3 2] [3 5] [1 0]] :raw true)
;; each frame of a recursive helper would push its stack arrays again
(defnative deep-buf [n] (let [b (double-array 256) j (rem n 256)] (aset b j 1.0) (if (<= n 0) (aget b j) (+ (aget b j) (deep-buf (dec n))))))
(check-eq "a recursive helper keeps its arrays on the heap"
          (stack-arrays (c-of '[^long n] '((deep-buf n)))) 0)
(check-run "a recursive helper with an array per frame" '[^long n] '((deep-buf n)) [[0] [50]] :raw true)
(check-eq "a frame keeps at most 8KB of stack arrays"
          (stack-arrays (c-of '[] '((let [a (double-array 256) b (double-array 256) c (double-array 256)
                                          d (double-array 256) e (double-array 256)]
                                      (+ (dot a a) (dot b b) (dot c c) (dot d d) (dot e e))))))
          4)

(check-run "locals are zeroed each time the array is made" '[^long n]
           '((loop [i 0 s 0.0]
               (if (< i n)
                 (recur (inc i) (let [t (double-array 2)] (aset t 0 (+ (aget t 0) 1.0)) (+ s (aget t 0) (aget t 1))))
                 s)))
           [[0] [4]])
(check-run "a past-the-end constant still raises" '[^boolean c]
           '((let [t (double-array 2)] (if c (aget t 5) (aget t 1))))
           [[true] [false]])
(check-run "scalar long arrays through a let alias" '[^long n]
           '((let [a (long-array 2) b a] (aset b 1 n) (aset b 0 (* 2 (aget b 1))) (+ (aget b 0) (aget b 1))))
           [[3] [-4611686018427387904]])

;; --- defextern: C functions a region calls directly ---------------------------
;; A region's C calls the function; outside a region, name calls it through
;; jolt.ffi.

(defextern ^long ext-mix [^long a ^double b] {:c "jn_ext_mix"})
(defextern ^boolean ext-odd [^long a] {:c "jn_ext_odd"})
(defextern ^double ext-half [^double x] {:c "jn_ext_half"})
(defextern ext-tick [] {:c "jn_ext_tick"})
(defextern ^long ext-ticks [] {:c "jn_ext_ticks"})
;; no :c: the symbol's name with - (and anything else C refuses) as _
(defextern ^double jn-ext-half [^double x])

(check-run "a region calls declared C functions" '[^long n ^double d]
           '((loop [i 0 s 0]
               (if (< i n)
                 (recur (inc i) (if (ext-odd i) (+ s (ext-mix i d)) s))
                 (+ (double s) (ext-half d)))))
           [[0 1.5] [7 0.25] [20 -2.0]])

(check-run "a long passed where C takes a double" '[^long n]
           '((ext-half n))
           [[9] [-3]])
(check-run "a C name made from the symbol's" '[^double d] '((jn-ext-half d)) [[3.0] [-1.0]])

(let [before (ext-ticks)
      f (:call (compile-region '[^long n] '((dotimes [_ n] (ext-tick)) (ext-ticks))))]
  (check-eq "a void C function runs for its effect" (- (f 4) before) 4))

(defnative scaled-mix [a] (ext-mix a 0.5))
(check-run "a helper calls a C function" '[^long n] '((scaled-mix n)) [[2] [-5]])

(check-reject "a C function's argument types are checked" '[^double d] '((ext-odd d))
              #"takes :long here, got :double")
(check-reject "a C function's arity is checked" '[] '((ext-half))
              #"takes 1 argument")

(check-eq "a C function without a header is declared from its hints"
          (boolean (re-find #"double jn_ext_half\(double\);" (c-of '[^double x] '((ext-half x)))))
          true)

(defextern ^double ext-cbrt [^double x] {:c "cbrt" :header "<math.h>"})
(check-eq "a C function with a header is included, not declared"
          (let [src (c-of '[^double x] '((ext-cbrt x)))]
            [(boolean (re-find #"#include <math.h>\n" src)) (boolean (re-find #"double cbrt\(double\);" src))])
          [true false])
(check-run "a libm function through its header" '[^double x] '((ext-cbrt x)) [[27.0] [-8.0] [2.0]]
           :cc-only android?)

;; array arguments: a pointer to the elements and their count

(defextern ^double ext-sum [^doubles xs] {:c "jn_ext_sum"})
(defextern ext-scale [^doubles xs ^double k] {:c "jn_ext_scale"})
(defextern ext-fill [^longs xs ^long v] {:c "jn_ext_fill"})
(defextern ^long ext-lsum [^longs xs] {:c "jn_ext_lsum"})

(check-run "a C function reads a borrowed array" '[^doubles xs] '((ext-sum xs))
           [[(da 1 2 3.5)] [(da)]])
(check-run "a C function writes a borrowed array in place" '[^doubles xs ^double k]
           '((ext-scale xs k) (+ (aget xs 0) (ext-sum xs)))
           [[(da 1 2 3) 2.0] [(da 4) -0.5]])
(check-run "owned arrays cross as their storage" '[^long n]
           '((let [a (long-array n) d (double-array 3)]
               (ext-fill a 10)
               (aset d 1 1.5)
               (ext-scale d 4.0)
               (+ (double (ext-lsum a)) (aget d 1))))
           [[0] [5]])
(check-reject "a borrowed long-array must be copied for C" '[^longs xs] '((ext-lsum xs))
              #"pass \(aclone it\)")
(check-run "a copied long-array is fine" '[^longs xs] '((ext-lsum (aclone xs)))
           [[(long-array [1 2 3])] [(long-array [])]])
(check-eq "an array passed to C stays in memory"
          (stack-arrays (c-of '[] '((let [t (double-array 3)] (aset t 0 1.0) (ext-sum t))))) 1)
(check-eq "called outside a region, a C function's changes are written back"
          (let [a (da 1 2)] (ext-scale a 3.0) (vec a))
          [3.0 6.0])
;; outside a region each array is copied into foreign memory; one that cannot be
;; copied (not an array) must not leak the buffers already made for the others
(defextern ^double ext-dot2 [^doubles xs ^doubles ys] {:c "jn_ext_dot_avx2"})
(defn stopped-in
  "Run f on a fiber that stop! stops in the first call of the function f is given."
  [stop! f]
  (let [waiting (promise) go (promise)
        fib (fibers/spawn (fn [] (f (fn [] (deliver waiting true) @go))))]
    (stopped/stop-in-wait! stop! fib (ex-info "stopped" {}) waiting go)
    (try (fibers/join fib) (catch Throwable e (.getMessage e)))))
(let [live (atom 0)
      alloc jolt.ffi/alloc
      free jolt.ffi/free]
  (with-redefs [jolt.ffi/alloc (fn [n] (swap! live inc) (alloc n))
                jolt.ffi/free (fn [p] (swap! live dec) (free p))]
    (check-eq "outside a region, a C call frees its buffers when an argument fails"
              [(:throw (outcome (fn [_] (ext-dot2 (da 1 2) nil)) nil)) @live]
              ["java.lang.NullPointerException" 0])
    (check-eq "outside a region, a C call frees its buffers on success"
              [(ext-dot2 (da 1 2) (da 3 4)) @live]
              [11.0 0])
    (check-eq "outside a region, a C call frees its buffers when its fiber is killed as it makes one"
              [(stopped-in fibers/kill!
                           (fn [wait]
                             (with-redefs [jolt.ffi/alloc (fn [n] (swap! live inc) (let [p (alloc n)] (wait) p))]
                               (ext-dot2 (da 1 2) (da 3 4)))))
               @live]
              ["stopped" 0])))
;; in a region both parameters are the one array's storage
(defextern ext-add [^doubles xs ^doubles ys] {:c "jn_ext_add"})
(check-eq "outside a region, a C function given one array twice sees one array"
          (let [a (da 1 2) b (da 1 2) none (da)]
            (ext-add a a)
            (jolt.native/native [^doubles b] (ext-add b b))
            (ext-add none none)
            [(vec a) (vec b)])
          [[2.0 4.0] [2.0 4.0]])

;; --- platform bodies: defnative's (on guard ...), chosen by the C compiler ------

(defnative which-body [] (on "0" 10) (on "1" 20) (on :default 30))
(let [f (:call (compile-region '[] '((which-body))))]
  (check-eq "C compiles the first body whose guard holds" (f) 20)
  (check-eq "outside a region, name runs the :default body" (which-body) 30))

(defnative no-body [] (on "0" 1) (on "defined(JN_NEVER_DEFINED)" 2))
(check-eq "a platform no body covers is a build error"
          (try (compile-region '[] '((no-body))) :compiled
               (catch Throwable e (boolean (re-find #"Not Supported on This Platform" (.getMessage e)))))
          true)

(defnative vsum [xs]
  (on "defined(__aarch64__) || defined(__x86_64__)"
      (loop [i 0 s 0] (if (< i (alength xs)) (recur (inc i) (+ s (aget xs i))) s)))
  (on :default
      (loop [i (dec (alength xs)) s 0] (if (>= i 0) (recur (dec i) (+ s (aget xs i))) s))))
(check-run "equivalent platform bodies agree" '[^longs xs]
           '((vsum xs))
           [[(long-array [1 2 3 4])] [(long-array [])] [(long-array [-5 9])]])

(defnative mixed-types [x] (on "1" x) (on :default (double x)))
(check-reject "platform bodies must agree on their result type" '[^long n] '((mixed-types n))
              #"platform bodies return different types")

(defnative mixed-takes [a] (on "1" (let [b a] (alength b))) (on :default (alength a)))
(check-reject "platform bodies must take the same arguments" '[]
              '((let [a (double-array 2)] (mixed-takes a)))
              #"platform bodies take different arguments")

(check-eq "a guard is one line of C"
          (try (eval '(jolt.native/defnative bad-guard [] (on "1\n#define X" 1))) :defined
               (catch Throwable e (boolean (re-find #"one-line C condition" (.getMessage e)))))
          true)

(defnative halve-on [x] (on "1" (ext-half x)) (on :default (* 0.5 x)))
(check-run "a C function used only in a platform body is declared" '[^double x]
           '((halve-on x)) [[3.0] [-1.5]])

;; --- ^bytes parameters and bit operations ---------------------------------------
;; A region reads a byte-array in place, each element a signed byte as a long;
;; the bit operations are the JVM's long ones, shift counts masked to 0..63.

(defn ba [& xs] (byte-array xs))

(check-run "sum the bytes of a ^bytes parameter, signed and unsigned" '[^bytes bs]
           '((loop [i 0 s 0 u 0]
               (if (< i (alength bs))
                 (recur (inc i) (+ s (aget bs i)) (+ u (bit-and (aget bs i) 255)))
                 (+ (* s 100000) u))))
           [[(ba)] [(ba 1 2 3)] [(ba -1 -128 127 0)]] :raw true)
(check-run "bit operations" '[^long a ^long b]
           '((bit-xor (bit-and a b) (bit-shift-left (bit-or a b) 1) (bit-shift-left (bit-xor a b) 2)
                      (bit-not a) (bit-and a b 7) (bit-or a b 1)))
           [[0 0] [-1 12345] [Long/MAX_VALUE Long/MIN_VALUE] [6 3]] :raw true)
(check-run "shifts mask their count as the JVM does" '[^long a ^long k]
           '((bit-xor (bit-shift-left a k) (bit-shift-right a k) (unsigned-bit-shift-right a k)))
           [[1 0] [1 63] [1 64] [1 65] [-1 1] [-8 2] [Long/MIN_VALUE 63] [12345 -1] [7 200]] :raw true)
(check-run "little-endian u32 from bytes" '[^bytes bs ^long off]
           '((bit-or (bit-and (aget bs off) 255)
                     (bit-shift-left (bit-and (aget bs (+ off 1)) 255) 8)
                     (bit-shift-left (bit-and (aget bs (+ off 2)) 255) 16)
                     (bit-shift-left (bit-and (aget bs (+ off 3)) 255) 24)))
           [[(ba 1 2 3 4 5) 0] [(ba 1 2 3 4 5) 1] [(ba -1 -1 -1 -1) 0] [(ba 1 2 3) 0] [(ba 1 2 3 4) -1]] :raw true)
(defnative byte-at [bs i] (aget bs i))
(check-run "a helper borrows a ^bytes parameter" '[^bytes bs]
           '((+ (byte-at bs 0) (byte-at bs (dec (alength bs)))))
           [[(ba 5 -7)] [(ba 9)] [(ba)]] :raw true)
(check-reject "a region cannot write a ^bytes parameter" '[^bytes bs] '((aset bs 0 1))
              #"cannot write it")
(check-reject "a region cannot clone a ^bytes parameter" '[^bytes bs] '((alength (aclone bs)))
              #"cannot clone a \^bytes")
(check-reject "a ^bytes parameter is not a C function's array" '[^bytes bs] '((ext-sum bs))
              #"takes \[:array :double\] here")
(check-eq "a ^bytes parameter must be a byte-array"
          (outcome #(apply (checked (:region (compile-region '[^bytes bs] '((alength bs))))
                                    (fn [_] :called)) %)
                   [(double-array 2)])
          {:throw "java.lang.ClassCastException" :msg "native region: a ^bytes parameter got [D"})
;; The call site hands C what the check answers: the backing it tested, read
;; once. Reading it again after the check would race a thread whose store widens
;; a long-array's fxvector to a vector, and C would read that vector as fixnums.
;; An owned array result is only a C pointer until its wrap copies and frees
;; it; the call site wraps it while interrupts are still off, so an
;; asynchronous throw (a fiber kill, an interrupt) cannot land in between.
(let [scm (jolt.backend-scheme/emit-top-form
           (jolt.analyzer/analyze (jolt.host/ctx-for-ns "native-test")
                                  '(fn [n] (jolt.native/native [^long n] (double-array n)))
                                  (@#'jolt.analyzer/empty-env)))
      wrap (str/index-of scm "jolt-native-wrap-doubles")
      on (str/last-index-of scm "(enable-interrupts)")]
  (check-eq "an owned result is taken before interrupts are back on"
            (boolean (and wrap on (< wrap on))) true))
(check-eq "an array argument's check answers the backing it tested"
          (mapv (fn [[check a pred]] (scm/call pred (scm/call check a)))
                [["jolt-native-arg-doubles" (double-array 2) "flvector?"]
                 ["jolt-native-arg-longs" (long-array 2) "fxvector?"]
                 ["jolt-native-arg-bytes" (byte-array 2) "bytevector?"]])
          [true true true])

;; a mask by a non-negative constant bounds an index: the fast copy drops the
;; bounds check once the guard has the array longer than the mask
(let [src (c-of '[^doubles xs ^long i] '((aget xs (bit-and i 3))))
      fast (fast-copy src)]
  (check-eq "a masked index is proven in bounds" (boolean (and fast (str/includes? fast ".len > 3LL"))) true))

;; an unsigned shift by 1 can still answer 2^63 - 1: its range must not drop the
;; bounds check or the overflow check after it
(check-run "an unsigned shift by 1 keeps the index checked" '[^longs xs ^long i]
           '((aget xs (unsigned-bit-shift-right i 1)))
           [[(long-array [1 2 3 4]) 6] [(long-array [1 2 3 4]) -1] [(long-array [1 2 3 4]) -2]] :raw true)
(defn ushr1-inc [^long i] (jolt.native/native [^long i] (inc (unsigned-bit-shift-right i 1))))
(check-eq "an unsigned shift by 1 keeps the overflow check (the JVM's inc throws)"
          [(outcome (fn [_] (ushr1-inc 6)) nil) (outcome (fn [_] (ushr1-inc -1)) nil)]
          [{:value 4} {:throw "java.lang.ArithmeticException" :msg "integer overflow"}])

;; --- native-fn: regions compiled at runtime from data ------------------------------
;; through eval, the backend and the JIT, as a call site in the REPL is

(def rt-sq (jolt.native/native-fn '[^long n] '((* n n))))
(check-eq "native-fn compiles a region from data" (rt-sq 7) 49)
(check-eq "native-fn's region overflows as a region does"
          (outcome (fn [_] (rt-sq 4000000000)) nil)
          {:throw "java.lang.ArithmeticException" :msg "integer overflow"})
(check-eq "native-fn throws the region's compile error"
          (try (jolt.native/native-fn '[^long n] '((aget n 0))) :compiled
               (catch Throwable e (boolean (re-find #"aget takes an array" (.getMessage e)))))
          true)
(check-eq "native-fn resolves helpers in the namespace it is given"
          ((jolt.native/native-fn '[^bytes bs] '((byte-at bs 1)) 'native-test) (ba 3 -4)) -4)
(check-eq "native-fn checks the region in the namespace it is given, not the caller's"
          (binding [*ns* (the-ns 'clojure.core)]
            ((jolt.native/native-fn '[^bytes bs] '((byte-at bs 0)) 'native-test) (ba 3 -4)))
          3)
(check-eq "native-fn runs as JIT'd code" (some #{:jit} (vals (jolt.native/linked-regions))) :jit)

;; --- jolt.native.layout: a record layout lowered into a parser and a scan ---------

(require '[jolt.native.layout :as layout])

(defn- ref-field
  "A field read in plain Clojure: the oracle for the layout's region."
  [^bytes buf base {:keys [type offset]} endian]
  (let [w ({:u8 1 :i8 1 :u16 2 :i16 2 :u32 4 :i32 4 :i64 8} type)
        bs (map #(bit-and (aget buf (+ base offset %)) 255) (range w))
        bs (if (= endian :big) (reverse bs) bs)
        u (reduce (fn [acc [k b]] (bit-or acc (bit-shift-left b (* 8 k)))) 0 (map-indexed vector bs))]
    (case type
      :i8 (aget buf (+ base offset))
      :i16 (if (>= u 0x8000) (- u 0x10000) u)
      :i32 (if (>= u 0x80000000) (- u 0x100000000) u)
      u)))

(defn- ref-fields [lay]
  (first (reduce (fn [[fs off] [n t]]
                   (if (= :pad n) [fs (+ off t)]
                       [(conj fs {:name n :type t :offset off})
                        (+ off ({:u8 1 :i8 1 :u16 2 :i16 2 :u32 4 :i32 4 :i64 8} t))]))
                 [[] 0] lay)))

(def lay [[:magic :u32] [:version :u8] [:pad 1] [:count :u16] [:size :i64] [:delta :i16]
          [:tag :i8] [:big :i32] [:small :u16]])
(def lay-size (layout/record-size lay))
(check-eq "a layout's size counts its padding" lay-size 25)
(def lay-buf (let [r (java.util.Random. 20261125)]
               (byte-array (map (fn [_] (- (.nextInt r 256) 128)) (range (+ (* 40 lay-size) 7))))))

(doseq [endian [:little :big]]
  (let [parse (layout/parser lay :endian endian)
        fs (ref-fields lay)]
    (doseq [base [0 lay-size (* 17 lay-size) 3]]
      (check-eq (str "a " (name endian) "-endian layout parses as plain Clojure reads it, at " base)
                (vec (parse lay-buf base))
                (mapv #(ref-field lay-buf base % endian) fs)))
    (doseq [f fs]
      (check-eq (str "a " (name endian) "-endian column scan of " (:name f))
                (vec ((layout/column lay (:name f) :endian endian) lay-buf))
                (mapv #(ref-field lay-buf (* % lay-size) f endian) (range 40))))))
(check-eq "a layout read past the end raises as aget does"
          (outcome (fn [_] ((layout/parser lay) lay-buf (- (alength lay-buf) 3))) nil)
          {:throw "java.lang.ArrayIndexOutOfBoundsException"
           :msg (str "Index " (alength lay-buf) " out of bounds for length " (alength lay-buf))})
(check-eq "a layout read at an offset far past the end raises as one past it does"
          (mapv (fn [off] (:throw (outcome (fn [_] ((layout/parser lay) lay-buf off)) nil)))
                [Long/MAX_VALUE 5000000000 Long/MIN_VALUE -5000000000])
          (vec (repeat 4 "java.lang.ArrayIndexOutOfBoundsException")))
(check-eq "a layout field names a width"
          (try (layout/parser [[:x :u24]]) :compiled
               (catch Throwable e (boolean (re-find #"one of :u8" (.getMessage e)))))
          true)

;; --- specialization: a variant per value of a ^{:specialize [...]} parameter -------
;; The variant has the value as a constant, so the range analysis can prove what
;; it could not for an unknown n; the answers must not change.

(def msum-params '[^long n ^doubles m])
(def msum-body '((loop [i 0 s 0.0]
                   (if (< i n)
                     (recur (inc i) (loop [j 0 s s] (if (< j n) (recur (inc j) (+ s (aget m (+ (* i n) j)))) s)))
                     s))))

(let [generic (c-of msum-params msum-body)
      [keep b] (jolt.native/specialized-body msum-params msum-body '[n] [4])
      fast (fast-copy (c-of keep b))]
  (check-eq "for an unknown n, even the fast copy checks i * n + j for overflow"
            (boolean (re-find #"__builtin_mul_overflow" (or (fast-copy generic) generic))) true)
  (check-eq "specialized on n = 4, a fast copy guards on 16 elements"
            (boolean (and fast (str/includes? fast ".len > 15LL"))) true)
  (check-eq "the specialized fast copy keeps no overflow, cast or bounds check"
            (when fast (re-find #"overflow|INT32_MIN|jn_tls\.code = 1" fast)) nil))

(defn spec-msum [^long n ^doubles m]
  (jolt.native/native ^{:specialize [n] :max-variants 3} [^long n ^doubles m]
    (loop [i 0 s 0.0]
      (if (< i n)
        (recur (inc i) (loop [j 0 s s] (if (< j n) (recur (inc j) (+ s (aget m (+ (* i n) j)))) s)))
        s))))
(defn plain-msum [^long n ^doubles m]
  (loop [i 0 s 0.0]
    (if (< i n)
      (recur (inc i) (loop [j 0 s s] (if (< j n) (recur (inc j) (+ s (aget m (+ (* i n) j)))) s)))
      s)))

(doseq [n [0 1 2 3 4 5 2 3 6]]
  (let [m (double-array (map #(* 0.5 %) (range (* n n))))]
    (check-eq (str "a specialized region answers as written, n = " n) (spec-msum n m) (plain-msum n m))))
(let [site (some (fn [[k v]] (when (some #{[2]} v) k)) (jolt.native/specializations))]
  (check-eq "a variant is compiled per value, up to :max-variants"
            (sort (map first (get (jolt.native/specializations) site))) [0 1 2]))
(check-eq "a value past :max-variants runs the region as written, and fails as it does"
          (outcome (fn [_] (spec-msum 3 (double-array 4))) nil)
          {:throw "java.lang.ArrayIndexOutOfBoundsException" :msg "Index 4 out of bounds for length 4"})
(check-eq "a variant fails as the region does"
          (outcome (fn [_] (spec-msum 2 (double-array 3))) nil)
          {:throw "java.lang.ArrayIndexOutOfBoundsException" :msg "Index 3 out of bounds for length 3"})

(defn spec-scale [^double k ^boolean neg ^doubles xs]
  (jolt.native/native ^{:specialize [k neg]} [^double k ^boolean neg ^doubles xs]
    (dotimes [i (alength xs)] (aset xs i (if neg (- (* k (aget xs i))) (* k (aget xs i)))))
    (aget xs 0)))
(check-eq "double and boolean parameters specialize" [(spec-scale 2.0 false (double-array [1 2]))
                                                     (spec-scale 2 true (double-array [1 2]))
                                                     (spec-scale 2.0 false (double-array [3]))]
          [2.0 -2.0 6.0])
(check-eq "a long argument to a specialized ^double is cast as the region casts it"
          (some #{[2.0 true]} (mapcat val (jolt.native/specializations))) [2.0 true])

;; The key is the cast value, not the argument: an unhinted caller passing 2 and
;; 2.0 gets one variant. A double is keyed by its bits, since 0.0 = -0.0 but a
;; variant with k = 0.0 would answer 0.0 where the region answers -0.0.
(defn spec-k [k ^doubles xs]
  (jolt.native/native ^{:specialize [k]} [^double k ^doubles xs] (* k (aget xs 0))))
(defn plain-k [k ^doubles xs] (* (double k) (aget xs 0)))
(check-eq "0.0 and -0.0 get their own variants, each answering as the region does"
          (mapv #(str (spec-k % (double-array [1.0]))) [0.0 -0.0 2 2.0])
          (mapv #(str (plain-k % (double-array [1.0]))) [0.0 -0.0 2 2.0]))
(check-eq "2 and 2.0 for a ^double share a variant"
          (some (fn [[_ v]] (when (some #{[-0.0]} v) (count v))) (jolt.native/specializations))
          3)
(check-eq "an argument the region's cast refuses raises the region's own error"
          (outcome (fn [_] (spec-k "x" (double-array [1.0]))) nil)
          (outcome (fn [_] (let [k "x"] (jolt.native/native [^double k] k))) nil))

;; Two sites with the same params and body compile to the same generic region,
;; but specialize different params: each needs its own variants, or one site
;; runs the other's constants.
(defn spec-on-x [x y] (jolt.native/native ^{:specialize [x]} [^long x ^long y] (- (* x 10) y)))
(defn spec-on-y [x y] (jolt.native/native ^{:specialize [y]} [^long x ^long y] (- (* x 10) y)))
(check-eq "same-body sites specializing different params keep their own variants"
          [(spec-on-x 5 1) (spec-on-y 1 5) (spec-on-y 2 5) (spec-on-x 2 5)]
          [49 5 15 15])


;; The generic C is positional: two sites with the same C that specialize a
;; param of the same NAME at different positions must not share variants (f2's
;; a is the second argument, f1's the first).
(defn spec-pos-1 [a b] (jolt.native/native ^{:specialize [a]} [^long a ^long b] (- a b)))
(defn spec-pos-2 [x a] (jolt.native/native ^{:specialize [a]} [^long x ^long a] (- x a)))
(check-eq "sites specializing a same-named param at different positions keep their own variants"
          [(spec-pos-1 10 1) (spec-pos-2 1 10) (spec-pos-2 1 10) (spec-pos-1 10 1) (spec-pos-1 1 10)]
          [9 -9 -9 9 -9])

;; parameters named as gensym is about to name what the expansion binds are still
;; the parameters
(let [at (inc (parse-long (subs (name (gensym "x")) 1)))
      names (mapv #(symbol (str "variant" (+ at %))) (range 12))
      params (into ['n] names)
      site (list 'jolt.native/native (with-meta (mapv #(with-meta % {:tag 'long}) params) {:specialize '[n]})
                 (list* '- params))
      f (eval (list 'fn* params (macroexpand-1 site)))]
  (check-eq "a specialized region's parameters keep their values whatever their names"
            (outcome (fn [_] (apply f 1000 (range 12))) nil) {:value 934}))

;; a site whose budget is spent looks its values up and runs the region as
;; written for the rest, with no lock and no compile
(defn spec-budget [n x] (jolt.native/native ^{:specialize [n] :max-variants 2} [^long n ^long x] (+ (* n 100) x)))
(check-eq "past :max-variants the known values keep their variants and the rest run as written"
          (mapv #(spec-budget % 1) [0 1 2 3 0 1 2.0 -1])
          [1 101 201 301 1 101 201 -99])
(check-eq "a spent site compiled only its budget"
          (some (fn [[k v]] (when (re-find #"\$2\$" (str k)) (when (some #{[1]} v) (count v))))
                (jolt.native/specializations))
          2)

;; an interrupt says nothing about the values: they still get their variant
(defn spec-late [n x] (jolt.native/native ^{:specialize [n]} [^long n ^long x] (- (* n 1000) x)))
(let [compile jolt.native/native-fn]
  (check-eq "a variant whose compile is interrupted is not given up"
            [(stopped-in fibers/interrupt!
                         (fn [wait]
                           (with-redefs [jolt.native/native-fn (fn [& args] (wait) (apply compile args))]
                             (spec-late 7 1))))
             (spec-late 7 1)
             (boolean (some (fn [vs] (some #{[7]} vs)) (vals (jolt.native/specializations))))]
            ["stopped" 6999 true]))

(doseq [[label params msg] [["an array" '^{:specialize [xs]} [^doubles xs] #"is an array"]
                            ["a non-parameter" '^{:specialize [q]} [^long n] #"not a parameter"]
                            ["not a vector" '^{:specialize n} [^long n] #"vector of parameter names"]]]
  (check-eq (str ":specialize refuses " label)
            (try (macroexpand (list 'jolt.native/native params 1)) :expanded
                 (catch Throwable e (boolean (re-find msg (.getMessage e)))))
            true))

;; A refused array or boolean argument names what it got, nil included.
(doseq [nm ["doubles" "longs" "bytes" "boolean"]]
  (check-eq (str "a ^" nm " parameter given nil raises naming nil")
            (outcome (fn [_] ((jolt.native/native-fn [(with-meta 'v {:tag (symbol nm)})] '(1)) nil)) nil)
            {:throw "java.lang.ClassCastException" :msg (str "native region: a ^" nm " parameter got nil")}))
(check-eq "a defextern called outside a region refuses the wrong array kind"
          (:throw (outcome (fn [_] (ext-scale (long-array [1 2]) 2.0)) nil))
          "java.lang.ClassCastException")

;; A defextern's function in a library ffi/load-library opened (RTLD_LOCAL, out
;; of the global scope a plain dlsym searches) resolves for the JIT as it does
;; for a defcfn. Before the library loads, native-fn raises the link failure
;; itself rather than answering a fn that raises it; once it has loaded, the
;; same region compiles again instead of keeping the failure.
(def loc-so (str work-dir "/jn_loc.dylib"))
(spit (str work-dir "/jn_loc.c") "double jn_loc_twice(double x) { return 2.0 * x; }\n")
(let [p (.start (ProcessBuilder. ^java.util.List ["cc" "-O2" "-shared" "-fPIC" "-o" loc-so (str work-dir "/jn_loc.c")]))]
  (when-not (zero? (.waitFor p)) (throw (ex-info "cc failed for jn_loc" {}))))
(defextern ^double loc-twice [^double x] {:c "jn_loc_twice"})
(defn loc-site [x] (jolt.native/native [^double x] (loc-twice x)))
(defn spec-loc [k x] (jolt.native/native ^{:specialize [k]} [^double k ^double x] (+ k (loc-twice x))))
(let [site-before (outcome (fn [_] (loc-site 2.5)) nil)
      before (outcome (fn [_] (jolt.native/native-fn '[^double x] '((loc-twice x)))) nil)
      spec-before (outcome (fn [_] (spec-loc 1.0 2.0)) nil)
      spec-sites (count (filter #(re-find #"\$0\$" (str %)) (keys (jolt.native/specializations))))
      _ (jolt.ffi/load-library loc-so)
      after (outcome (fn [_] ((jolt.native/native-fn '[^double x] '((loc-twice x))) 2.5)) nil)
      site-after (outcome (fn [_] (loc-site 2.5)) nil)
      spec-after (outcome (fn [_] (spec-loc 1.0 2.0)) nil)]
  (check-eq "a call site loaded before the library resolves its region once the library loads"
            [(:throw site-before) site-after spec-after]
            ["java.lang.UnsupportedOperationException" {:value 5.0} {:value 5.0}])
  (check-eq "native-fn raises a region's link failure before it returns"
            [(:throw before) (boolean (re-find #"undefined symbol jn_loc_twice" (str (:msg before))))]
            ["java.lang.UnsupportedOperationException" true])
  (check-eq "a variant that failed to link is no variant: the site runs the region as written"
            [(:throw spec-before) (count (filter #(re-find #"\$0\$" (str %)) (keys (jolt.native/specializations))))]
            ["java.lang.UnsupportedOperationException" spec-sites])
  (check-eq "a region calls a function from a library ffi/load-library opened, once it has"
            after {:value 5.0}))

;; --- the machine the JIT compiles for: (on ...) bodies chosen per CPU ------------
;; jolt build (cc here) compiles for whatever its compiler targets, the
;; baseline unless it was configured otherwise; the JIT defines the macro of
;; each feature this CPU has (jolt.native/cpu-features), so its guard picks
;; the body the running machine can run.

;; A region naming a C function this process does not have fails to link. The
;; JIT checks its imports before linking, so the failure frees its context
;; rather than abandoning it.
(def mir-abandoned
  (try (scm/eval-string "(foreign-procedure \"jolt_mir_abandoned\" () integer-64)")
       (catch Throwable _ (constantly :none))))
(let [before (mir-abandoned)
      bad (scm/call "jolt-mir-compile-source"
                    "long jn_nope_zz(long); long jn_link_t(long x) { return jn_nope_zz(x); }")
      ok (scm/call "jolt-mir-compile-source" "long jn_link_ok(long x) { return x + 1; }")]
  (check-eq "a region that fails to link names the symbol and frees the JIT's context"
            [(boolean (re-find #"undefined symbol jn_nope_zz" (str bad))) (string? ok) (= 0 before (mir-abandoned))]
            [true false true]))

;; Where the JIT puts regions (jolt_mir.c jolt_mir_keep_code): each one right behind
;; the last one kept, so that calls to many of them don't evict each other from the
;; instruction cache, and 16 bytes further into a cache line, so that their branches
;; don't share a branch predictor's entries; but on pages of its own in the x86-64 macOS
;; build, since Rosetta can fault on a write to a page another thread is running. A
;; failed compile takes no room.
(defn- mir-entry
  "The address of NAME in SRC once the JIT has compiled it, or nil."
  [name src]
  (let [m (scm/call "jolt-mir-compile-source" src)]
    (when-not (string? m) (scm/call "jolt-mir-lookup" m name))))
(def mir-bad-sources
  ["long jn_bad(long x) { return x + ; }"
   "long jn_nope_zz(long); long jn_bad(long x) { return jn_nope_zz(x); }"])
(let [page (try (scm/eval-string "((foreign-procedure \"getpagesize\" () int))") (catch Throwable _ 4096))
      own-pages? (= ["Mac OS X" "x86_64"] (mapv #(System/getProperty %) ["os.name" "os.arch"]))
      compile-one #(mir-entry "jn_at" "long jn_at(long x) { return x * 3; }")
      measure (fn []
                (let [a (compile-one) b (compile-one)
                      failed (mapv #(mir-entry "jn_bad" %) mir-bad-sources)
                      at [a b (compile-one) (compile-one)]
                      apart (mapv - (rest at) at)]
                  {:near (every? (if own-pages? #(< page % (* 2 page)) #(< 0 % 1024)) apart)
                   :spread (apply distinct? (map #(rem % 64) at))
                   :failed failed
                   :failures-take-no-room (apply = apart)}))
      want {:near true :spread true :failed [nil nil] :failures-take-no-room true}
      got (measure)]
  ;; The code goes into one block of address space after another, and the first one may
  ;; have come to its end in the middle of this; the second has room.
  (check-eq "regions the JIT makes lie close together, at different places in a cache line"
            (if (= want got) got (measure)) want))
;; Threads run a region while others are made, and fail to be, on this one.
(let [sum-c (fn [k] (str "long jn_sum(long n) { long s = " k "; for (long i = 0; i < n; i++)"
                         " switch (i & 3) { case 0: s += i; break; case 1: s ^= 3; break;"
                         " case 2: s = s * 5 + 1; break; default: s -= 7; } return s; }"))
      region (fn [k] ((jit-compile "jn_sum" (sum-c k)) "jn_sum" "(integer-64)" "integer-64" false))
      running (region 0)
      want (running 1000)
      done (atom false)
      threads (mapv (fn [_] (future (loop [n 0 wrong 0]
                                      (if @done [n wrong]
                                        (recur (inc n) (if (= want (running 1000)) wrong (inc wrong)))))))
                    (range 4))
      made (mapv (fn [k]
                   (when (zero? (rem k 3)) (mir-entry "jn_bad" (nth mir-bad-sources (rem k 2))))
                   (let [f (region k)] [k f (f 0)]))
                 (range 1 60))
      _ (reset! done true)
      ran (mapv deref threads)]
  (check-eq "threads running a region while others are compiled get its answers"
            [(every? pos? (map first ran)) (map second ran)] [true [0 0 0 0]])
  (check-eq "...and what was compiled meanwhile still answers its own"
            (remove (fn [[k f at-first]] (= k at-first (f 0))) made) [])
  (check-eq "...the running one too" (running 1000) want))

(def feats (jolt.native/cpu-features))
(defnative which-cpu [] (on "defined(__AVX2__)" 2) (on "defined(__SSE2__)" 1) (on :default 0))
(def cc-which ((:call (compile-region '[] '((which-cpu))))))
(let [c (compile-region '[] '((which-cpu)))
      sse2 (if (= 2 cc-which) 1 cc-which)]
  (check-eq "the JIT picks the body for this CPU's features"
            ((:call (:jit c))) (if (:avx2 feats) 2 sse2)))
(check-eq "cpu-features answers keywords" (every? keyword? feats) true)
;; JOLT_MIR_CPU=baseline keeps what every core of the architecture has, as cc's
;; default target does: Advanced SIMD on AArch64 (x86-64's SSE2 has no keyword)
(let [arm? (= "aarch64" (System/getProperty "os.arch"))
      _ (scm/eval-string "(putenv \"JOLT_MIR_CPU\" \"baseline\")")
      base (try (jolt.native/cpu-features) (finally (scm/eval-string "(putenv \"JOLT_MIR_CPU\" \"\")")))]
  (check-eq "the baseline JIT keeps the architecture's own SIMD" base (if arm? #{:neon} #{})))

(defextern ^double ext-dot-avx2 [^doubles xs ^doubles ys] {:c "jn_ext_dot_avx2"})
(defextern ^long ext-dot-calls [] {:c "jn_ext_dot_calls"})
(defnative cpu-dot [xs ys]
  (on "defined(__AVX2__)" (ext-dot-avx2 xs ys))
  (on :default (loop [i 0 s 0.0] (if (< i (alength xs)) (recur (inc i) (+ s (* (aget xs i) (aget ys i)))) s))))
;; whole numbers, so the SIMD kernel's other summation order rounds alike
(let [c (compile-region '[^doubles xs ^doubles ys] '((cpu-dot xs ys)))
      xs (double-array (range 1 12)) ys (double-array (range 12 1 -1))
      want (reduce + (map * (range 1 12) (range 12 1 -1)))
      before (ext-dot-calls)
      cc-r ((:call c) xs ys)
      mid (ext-dot-calls)
      jit-r ((:call (:jit c)) xs ys)
      after (ext-dot-calls)]
  (check-eq "cc's body, the one its compiler's macros pick"
            [cc-r (- mid before)] [(double want) (if (= 2 cc-which) 1 0)])
  (check-eq "the JIT runs the SIMD body where the CPU has AVX2, with the same answer"
            [jit-r (- after mid)] [(double want) (if (:avx2 feats) 1 0)]))

;; --- random programs ----------------------------------------------------------
;; A generator builds well-typed region programs and tracks ownership with its
;; own model of the rules (moves in let bindings, returns and recur; borrows in
;; aget/aset/alength/aclone; no outer value moved in a continuing loop
;; iteration). About one program in twelve gets a planted violation: a use of a
;; value the model knows is gone. The checker must accept every program the
;; model accepts (which then has to pass the cc-vs-JIT run and leave no
;; leak or bad free), and reject every planted one. Two implementations of the
;; ownership rules, checked against each other.
;; NATIVE_FUZZ_SEED and NATIVE_FUZZ_N reproduce or widen a run.

(def fuzz-seed (or (some-> (System/getenv "NATIVE_FUZZ_SEED") parse-long) 20261120))
(def fuzz-n (or (some-> (System/getenv "NATIVE_FUZZ_N") parse-long) 150))

(def ^:dynamic *rng* nil)
(defn rnd
  "A uniform int in [0, n), from a 31-bit LCG (reproducible on every host)."
  [n]
  (let [s (swap! *rng* (fn [s] (mod (+ (* s 1103515245) 12345) 2147483648)))]
    (mod (quot s 65536) n)))
(defn pick [xs] (nth xs (rnd (count xs))))
(defn chance [pct] (< (rnd 100) pct))

;; generator state: owned locals and whether each is still live; borrow-only is
;; the set of owned names a continuing loop iteration may not move
(def ^:dynamic *g* nil)
(def ^:dynamic *planted* nil)
;; plant mode: this program aims for a violation, so moves and reuses of dead
;; values are far likelier
(def ^:dynamic *plant-mode* false)
(defn plant-chance [normal boosted] (chance (if *plant-mode* boosted normal)))
(defn fresh-name [] (symbol (str "v" (:n (swap! *g* update :n inc)))))
(defn live-owned [] (vec (for [[k v] (:owned @*g*) :when (:alive v)] k)))
(defn movable-owned []
  (vec (remove (:borrow-only @*g*) (live-owned))))
(defn dead-owned [] (vec (for [[k v] (:owned @*g*) :when (not (:alive v))] k)))
(defn kill! [name] (swap! *g* assoc-in [:owned name :alive] false))
(defn scalars [t] (vec (for [[k v] (:scalars @*g*) :when (= v t)] k)))

(declare gen gen-let gen-loop)

(defn with-scope
  "Run f with names bound in it; owned names introduced inside go out of scope."
  [f]
  (let [before (set (keys (:owned @*g*)))
        sc (:scalars @*g*)
        r (f)]
    (swap! *g* (fn [g] (-> g
                           (update :owned #(select-keys % (concat before (filter before (keys %)))))
                           (assoc :scalars sc))))
    r))

(defn branch-merge
  "Generate then/else from the same state; a value moved in either is gone after."
  [gen-then gen-else]
  (let [s0 @*g*
        t (gen-then)
        s1 @*g*
        _ (reset! *g* s0)
        e (gen-else)
        s2 @*g*]
    (reset! *g* (assoc s2 :owned
                       (into {} (for [[k v] (:owned s0)]
                                  [k {:alive (and (get-in s1 [:owned k :alive])
                                                  (get-in s2 [:owned k :alive]))}]))
                       :n (max (:n s1) (:n s2))))
    [t e]))

(defn borrowable
  "An array expression to read from: the borrowed param, a live owned local,
  or a fresh temporary. A planted violation borrows a dead one."
  []
  (let [dead (dead-owned)]
    (if (and (seq dead) (plant-chance 8 45))
      (do (reset! *planted* true) (pick dead))
      (let [live (live-owned)]
        (cond
          (and (seq live) (chance 50)) (pick live)
          (chance 70) 'xs
          :else (list 'double-array (inc (rnd 4))))))))

(defn with-borrowed
  "Generate the sibling arguments of an op that borrows arr: arr must stay live
  until the op uses it, so it is borrow-only meanwhile (a planted program may
  still move it, which the checker has to refuse)."
  [arr f]
  (if (and (symbol? arr) (contains? (:owned @*g*) arr))
    (let [bo (:borrow-only @*g*)]
      (swap! *g* update :borrow-only (fnil conj #{}) arr)
      (let [r (f)] (swap! *g* assoc :borrow-only bo) r))
    (f)))

(defn gen-idx [d] (if (chance 75) (rnd 5) (gen :long (dec d))))

(defn gen-long [d]
  (let [ls (scalars :long)]
    (if (<= d 0)
      (pick (concat [(rnd 6) 'n] ls))
      (case (rnd 9)
        0 (list (pick '[+ - *]) (gen :long (dec d)) (gen :long (dec d)))
        1 (list (pick '[quot rem mod]) (gen :long (dec d)) (gen :long (dec d)))
        2 (if (chance 30) (list 'alength 'ls) (list 'alength (borrowable)))
        3 (if (chance 40) (list 'aget 'ls (gen-idx d)) (list 'long (gen :double (dec d))))
        4 (if (chance 30) 9223372036854775807 (rnd 100))
        5 (let [c (gen :bool (dec d))
                [t e] (branch-merge #(gen :long (dec d)) #(gen :long (dec d)))]
            (list 'if c t e))
        6 (gen-let :long d)
        (pick (concat ['n (rnd 6)] ls))))))

(defn gen-double [d]
  (let [ds (scalars :double)]
    (if (<= d 0)
      (pick (concat [(double (rnd 7)) 'dd 0.5] ds))
      (case (rnd 12)
        0 (list (pick '[+ - * /]) (gen :double (dec d)) (gen (pick [:double :long]) (dec d)))
        1 (let [a (borrowable)] (list 'aget a (with-borrowed a #(gen-idx d))))
        ;; a scan guarded by the array's length, read at an offset from the loop
        ;; variable: in bounds (and proven so) at 0, past either end otherwise
        10 (let [a (borrowable) i (fresh-name) acc (fresh-name) off (pick [0 0 1 -1])]
             (list 'loop [i 0 acc 0.0]
                   (list 'if (list '< i (list 'alength a))
                         (list 'recur (list 'inc i) (list '+ acc (list 'aget a (if (zero? off) i (list '+ i off)))))
                         acc)))
        2 (list 'Math/sqrt (gen :double (dec d)))
        3 (list 'double (gen :long (dec d)))
        4 (let [c (gen :bool (dec d))
                [t e] (branch-merge #(gen :double (dec d)) #(gen :double (dec d)))]
            (list 'if c t e))
        5 (gen-let :double d)
        6 (gen-loop :double d)
        8 (list 'do (list 'aset 'ls (gen-idx d) (gen :long (dec d))) (gen :double (dec d)))
        9 (let [a (borrowable)] (list 'pick-at a (with-borrowed a #(gen-idx d))))
        7 (let [a (borrowable)]
            (list 'do (cons 'aset (cons a (with-borrowed a #(vector (gen-idx d) (gen :double (dec d))))))
                  (gen :double (dec d))))
        (pick (concat ['dd 1.5] ds))))))

(defn gen-bool [d]
  (if (<= d 0)
    (pick [true false (list '< 'n 3)])
    (case (rnd 6)
      0 (list (pick '[< <= > >=]) (gen :long (dec d)) (gen :double (dec d)))
      1 (list '= (gen :long (dec d)) (gen :long (dec d)))
      2 (list 'not (gen :bool (dec d)))
      3 (list (pick '[and or]) (gen :bool (dec d)) (gen :bool (dec d)))
      4 (list 'zero? (gen :long (dec d)))
      (list '== (gen :double (dec d)) (gen :long (dec d))))))

(defn gen-array
  "An owned array value: new, a clone, a moved local, or built by a form."
  [d]
  (let [movable (movable-owned)
        dead (dead-owned)]
    (cond
      (and (seq dead) (plant-chance 6 45))
      (do (reset! *planted* true) (pick dead))
      (and (seq movable) (plant-chance 35 75))
      (let [v (pick movable)] (kill! v) v)
      ;; a helper that takes its argument: passing an owned local moves it, at
      ;; the call, so a later argument may still read it (but not move it)
      (and (seq movable) (chance 15))
      (let [v (pick movable)
            call (if (chance 50)
                   (list 'keep-it v)
                   (list 'maybe-keep v (with-borrowed v #(gen :bool (dec d)))))]
        (kill! v)
        call)
      ;; the other violation: moving an outer value in an iteration that continues
      (and *plant-mode* (seq (:borrow-only @*g*)) (chance 30)
           (some (set (live-owned)) (:borrow-only @*g*)))
      (do (reset! *planted* true) (pick (vec (filter (set (live-owned)) (:borrow-only @*g*)))))
      (<= d 0) (list 'double-array (rnd 5))
      :else
      (case (rnd 5)
        0 (list 'double-array (gen-idx d))
        1 (if (chance 40)
            (let [a (borrowable)] (list 'scaled a (with-borrowed a #(gen :double (dec d)))))
            (list 'aclone (borrowable)))
        2 (let [c (gen :bool (dec d))
                [t e] (branch-merge #(gen-array (dec d)) #(gen-array (dec d)))]
            (list 'if c t e))
        3 (gen-let [:array :double] d)
        (gen-loop [:array :double] d)))))

(defn gen-let [t d]
  (with-scope
    (fn []
      (let [k (inc (rnd 2))
            bs (vec (mapcat (fn [_]
                              (let [bt (pick [:long :double [:array :double]])
                                    init (gen bt (dec d))
                                    nm (fresh-name)]
                                (if (vector? bt)
                                  (swap! *g* assoc-in [:owned nm] {:alive true})
                                  (swap! *g* assoc-in [:scalars nm] bt))
                                [nm init]))
                            (range k)))
            body (gen t (dec d))]
        (list 'let bs body)))))

(defn gen-loop
  "(loop [i 0 acc init] (if (< i K) (recur (inc i) step) exit)). The step may
  not move an outer owned value; the exit may."
  [t d]
  (with-scope
    (fn []
      (let [i (fresh-name)
            acc (fresh-name)
            init (gen t (dec d))
            outer (set (live-owned))
            _ (swap! *g* assoc-in [:scalars i] :long)
            _ (if (vector? t)
                (swap! *g* assoc-in [:owned acc] {:alive true})
                (swap! *g* assoc-in [:scalars acc] t))
            [step exit]
            (branch-merge
             (fn []
               (let [bo (:borrow-only @*g*)
                     _ (swap! *g* assoc :borrow-only (into (or bo #{}) outer))
                     s (gen t (dec d))]
                 (swap! *g* assoc :borrow-only bo)
                 s))
             (fn [] (if (and (vector? t) (chance 50))
                      (do (kill! acc) acc)
                      (gen t (dec d)))))]
        (list 'loop [i 0 acc init]
              (list 'if (list '< i (rnd 4)) (list 'recur (list 'inc i) step) exit))))))

(defn gen [t d]
  (case t
    :long (gen-long d)
    :double (gen-double d)
    :bool (gen-bool d)
    (gen-array d)))

(defn gen-program
  "[body planted?] for one random program of a random result type."
  [seed]
  (binding [*rng* (atom seed)
            *g* (atom {:n 0 :owned {} :scalars {} :borrow-only #{}})
            *planted* (atom false)
            *plant-mode* (zero? (mod seed 5))]
    (let [t (pick [:long :double :bool [:array :double] [:array :double]])]
      (if *plant-mode*
        ;; start with a value already given away (v0, moved into v1), so the
        ;; generator has something dead to reach for from the first form
        (do (swap! *g* #(-> % (assoc :n 1)
                            (assoc-in [:owned 'v0] {:alive false})
                            (assoc-in [:owned 'v1] {:alive true})))
            (let [body (gen t 4)]
              [(list 'let ['v0 (list 'double-array 3) 'v1 'v0] body) @*planted*]))
        [(gen t 4) @*planted*]))))

(def fuzz-params '[^doubles xs ^long n ^double dd ^longs ls])
(def fuzz-inputs [[(da 1 2 3 4 5) 2 0.25 (la 1 2 3 4 5)]
                  [(da -1.5 0 7) 0 -3.0 (la big59 -3)]
                  [(da) 4 1e300 (la)]])

(defn fuzz! []
  (let [stats (atom {:accepted 0 :planted 0 :rejected-valid 0})]
    (doseq [k (range (or (some-> (System/getenv "NATIVE_FUZZ_SKIP") parse-long) 0) fuzz-n)]
      (let [seed (+ fuzz-seed (* 7919 k))
            [body planted?] (gen-program seed)
            label (str "fuzz seed=" seed)
            _ (when (System/getenv "NATIVE_FUZZ_TRACE")
                (binding [*out* *err*] (println label (pr-str body)) (flush)))
            verdict (try (mem/check-region (ast/analyze-region fuzz-params [body])) :ok
                         (catch Throwable e e))]
        (cond
          (and planted? (= verdict :ok))
          (fail! (str label ": a planted use of a moved value was accepted: " (pr-str body)))

          planted?
          (if (re-find #"given away|loop iteration" (.getMessage ^Throwable verdict))
            (swap! stats update :planted inc)
            (fail! (str label ": planted violation rejected for another reason: "
                        (.getMessage ^Throwable verdict) "\n  " (pr-str body))))

          (not= verdict :ok)
          (do (swap! stats update :rejected-valid inc)
              (fail! (str label ": the checker rejected a program its model accepts: "
                          (.getMessage ^Throwable verdict) "\n  " (pr-str body))))

          :else
          (do (swap! stats update :accepted inc)
              (let [before (count @failures)]
                (check-run label fuzz-params [body] fuzz-inputs)
                (when (> (count @failures) before)
                  (println "  program:" (pr-str body))))))))
    (println "fuzz:" fuzz-n "programs from seed" fuzz-seed "--" (pr-str @stats))))

(fuzz!)

;; --- the reference interpreter --------------------------------------------------
;; What a region over longs means, written a second time as plain Clojure over
;; exact integers: each operation is the exact one (+' and the rest) and then a
;; range check, so nothing here shares the C's overflow builtins, the range
;; facts or either compiler. ref-xl rewrites a body to call these; an outcome is
;; compared by value, exception class and what the borrowed arrays hold after.

(def ^:dynamic *ref-borrowed* "The arrays the caller lent, whose elements are fixnums." nil)
(defn- arith [msg] (throw (ArithmeticException. ^String msg)))
(defn ref-long [x] (if (<= Long/MIN_VALUE x Long/MAX_VALUE) x (arith "integer overflow")))
(defn ref-add [& xs] (reduce #(ref-long (+' %1 %2)) xs))
(defn ref-sub ([a] (ref-long (-' a))) ([a & xs] (reduce #(ref-long (-' %1 %2)) a xs)))
(defn ref-mul [& xs] (reduce #(ref-long (*' %1 %2)) xs))
(defn ref-inc [a] (ref-add a 1))
(defn ref-dec [a] (ref-sub a 1))
(defn ref-quot [a b]
  (cond (zero? b) (arith "/ by zero")
        (= b -1) (if (= a Long/MIN_VALUE) a (- a))
        :else (quot a b)))
(defn ref-rem [a b] (cond (zero? b) (arith "/ by zero") (= b -1) 0 :else (rem a b)))
(defn ref-mod [a b] (cond (zero? b) (arith "Divide by zero") (= b -1) 0 :else (mod a b)))
(defn ref-abs [a] (if (neg? a) (ref-sub a) a))
(defn ref-math-abs [a] (if (= a Long/MIN_VALUE) a (ref-abs a)))
(defn- ref-index [a i]
  (when-not (<= Integer/MIN_VALUE i Integer/MAX_VALUE) (arith "integer overflow"))
  (when-not (< -1 i (alength a))
    (throw (ArrayIndexOutOfBoundsException. (str "Index " i " out of bounds for length " (alength a)))))
  i)
(defn ref-aget [a i] (aget a (ref-index a i)))
(defn ref-aset
  "I is cast to an int before V runs, and checked against the length after."
  [a i v-thunk]
  (when-not (<= Integer/MIN_VALUE i Integer/MAX_VALUE) (arith "integer overflow"))
  (let [v (v-thunk) i (ref-index a i)]
    (when (and (some #(identical? a %) *ref-borrowed*)
               (not (<= -1152921504606846976 v 1152921504606846975)))
      (throw (IllegalArgumentException. "not a fixnum")))
    (aset a i v)
    v))
(defn ref-long-array [n] (if (neg? n) (throw (NegativeArraySizeException. (str n))) (long-array n)))

(def ref-ops
  '{+ native-test/ref-add, - native-test/ref-sub, * native-test/ref-mul
    inc native-test/ref-inc, dec native-test/ref-dec
    quot native-test/ref-quot, rem native-test/ref-rem, mod native-test/ref-mod
    abs native-test/ref-abs, Math/abs native-test/ref-math-abs
    Math/max max, Math/min min
    aget native-test/ref-aget, long-array native-test/ref-long-array
    gen-get native-test/ref-gen-get, gen-put native-test/ref-gen-put
    gen-put-at native-test/ref-gen-put-at, gen-sum native-test/ref-gen-sum
    gen-gcd native-test/ref-gen-gcd, gen-ramp native-test/ref-gen-ramp})
(defn ref-xl [f]
  (cond
    (and (seq? f) (= 'aset (first f)))
    (let [[_ a i v] f] (list 'native-test/ref-aset (ref-xl a) (ref-xl i) (list 'fn [] (ref-xl v))))
    (seq? f) (apply list (map ref-xl f))
    (vector? f) (mapv ref-xl f)
    :else (get ref-ops f f)))

(defmacro def-gen-helper
  "NM as a defnative and ref-NM as the same body for the interpreter."
  [nm ps & body]
  `(do (defnative ~nm ~ps ~@body)
       (defn ~(symbol (str "ref-" nm)) ~ps ~@(map ref-xl body))))
(def-gen-helper gen-get [a i] (aget a i))
;; the two aset helpers fail with the array still its caller's to free: on the
;; bounds check, and before that on the index's cast to an int
(def-gen-helper gen-put [a i v] (do (aset a (+ i 1) v) (alength a)))
(def-gen-helper gen-put-at [a i v] (do (aset a i v) i))
(def-gen-helper gen-sum [a i] (if (< i (alength a)) (+ (aget a i) (gen-sum a (inc i))) 0))
(def-gen-helper gen-gcd [a b] (if (zero? b) a (gen-gcd b (rem a b))))
(def-gen-helper gen-ramp [n x] (let [a (long-array n)] (dotimes [j (alength a)] (aset a j (+ x j))) a))

(def ref-count (atom {:value 0 :throw 0}))
(defn check-ref
  "Run a region over longs as the JIT's C, and as cc's too unless :jit-only, and
  compare each with the interpreter; no live block or bad free may be left.
  :verify puts back every check a range fact dropped (JN_VERIFY_FACTS), which
  the cc build otherwise does only under make nativesan."
  [label params body arg-vecs & {:keys [jit-only verify]}]
  (try
    (let [r (mem/check-region (ast/analyze-region params body))
          sym (str "jn_t" (swap! counter inc))
          src (str (when verify "#define JN_VERIFY_FACTS 1\n") (tracker sym) (emit/emit-region r sym))
          _ (dump-emit! params body src)
          hows (cond-> [["JIT" (caller r sym (jit-compile sym src))]]
                 (not jit-only) (conj ["cc" (caller r sym (cc-compile sym src))]))
          ref-f (eval (list* 'fn (vec params) (map ref-xl body)))]
      (doseq [args arg-vecs]
        (let [ra (copy-args args)
              label (str label " " (pr-str (mapv #(if (instance? longs-class %) (list 'long-array (vec %)) %) args)))
              want (binding [*ref-borrowed* (vec (filter #(instance? longs-class %) ra))]
                     (outcome #(apply ref-f %) ra))]
          (swap! ref-count update (if (:throw want) :throw :value) inc)
          (doseq [[how h] hows]
            (let [ca (copy-args args)
                  got (outcome #(apply (checked r (:call h)) %) ca)
                  live ((:live h)) bad ((:bad h))]
              (when-not (and (= (:throw got) (:throw want)) (same? (:value got) (:value want)))
                (fail! (str label ": " how " " (pr-str got) " vs the interpreter " (pr-str want))))
              (when-not (every? true? (map same? ca ra))
                (fail! (str label ": inputs after " how " and the interpreter differ")))
              (when-not (zero? live) (fail! (str label ": " how " leaked " live " block(s)")))
              (when-not (zero? bad) (fail! (str label ": " how " bad free"))))))))
    (catch Throwable e (fail! (str label ": " (.getMessage e))))))

(def edge-longs [0 1 -1 3 5 4294967296 -4294967296 4611686018427387904
                 9223372036854775806 Long/MAX_VALUE (inc Long/MIN_VALUE) Long/MIN_VALUE])

;; MIR hoisted an overflow-checking insn out of its loop and left the branch
;; that reads its flags behind (host/chez/mir-patches/0001)
(doseq [e '[(* n n) (+ n 1) (- n 5) (- n) (* n 3) (abs n)]]
  (check-ref (str "an overflow check on a loop-invariant " (pr-str e)) '[^long n ^long k]
             [(list 'loop '[i 0 s 0] (list 'if '(< i k) (list 'recur '(inc i) (list 'bit-xor 's e)) 's))]
             (for [n edge-longs k [0 1 3]] [n k])))

;; MIR turned an overflow-checking multiply by 1 into a move, which sets no
;; flags (0002)
(check-ref "a multiply by 1 never overflows" '[^longs ls ^long n ^long m]
           '((if (not (= n 6)) (aset ls (bit-and (* m 1) 7) 1) n))
           (for [n [0 6 Long/MIN_VALUE] m edge-longs] [(long-array 7) n m]))
(check-ref "a multiply by 1 after a compare" '[^long n ^long m]
           '((if (< n m) (* n 1) (* 1 m))) (for [n edge-longs m edge-longs] [n m]))

;; On AArch64 a checked multiply whose result got the register its pattern keeps
;; the high half in tested the wrong value (0003): enough values live at once
;; reach every allocatable register
(defn many-live [k e]
  (let [vs (map #(symbol (str "w" %)) (range k))]
    (list 'let (into (vec (mapcat (fn [v i] [v (list 'bit-xor 'n i)]) vs (range))) ['p e])
          (list* 'bit-xor 'p vs))))
(doseq [k (range 2 36)]
  (check-ref (str "a checked multiply with " k " values live") '[^long n ^long m] [(many-live k '(* n m))]
             [[5 -3] [4294967296 4294967296] [Long/MAX_VALUE 1] [Long/MIN_VALUE -1] [-7 0] [3037000500 3037000500]]
             :jit-only true))

;; A helper's aset that fails on its index, before or after the cast to an int,
;; freed the array its caller had only lent it
(doseq [helper '[gen-put gen-put-at]]
  (check-ref (str "an aset in " helper " that fails leaves the array to its caller") '[^long i]
             [(list 'let '[a (long-array 100)] (list helper 'a 'i 7) '(aget a 1))]
             (map vector (concat [99 100 2147483647 3000000000] edge-longs)))
  (check-ref (str "an aset in " helper " on a borrowed array") '[^longs ls ^long i]
             [(list helper 'ls 'i 7)] (map #(vector (long-array [1 2 3]) %) (concat [2 3000000000] edge-longs))))

;; --- random programs over longs, against the interpreter --------------------------
;; The generator above checks ownership; this one arithmetic. It reaches for
;; what broke a compiler: overflow checks on loop invariants, multiplies by 1,
;; bit operations, several loop variables stepped by different amounts, many
;; values live at once, and arrays written through a helper at any index.
;; NATIVE_REF_SEED and NATIVE_REF_N reproduce or widen a run.

(def ref-seed (or (some-> (System/getenv "NATIVE_REF_SEED") parse-long) 20261223))
(def ref-n (or (some-> (System/getenv "NATIVE_REF_N") parse-long) 400))
(def ref-names (atom 0))
(defn- ref-name [p] (symbol (str p (swap! ref-names inc))))
(declare gen-rl gen-rb)

(defn- gen-const []
  (if (chance 80)
    (- (rnd 12) 3)
    (pick [100 255 2147483647 -2147483648 2147483648 4294967296 1152921504606846975
           4611686018427387904 9223372036854775800 Long/MAX_VALUE Long/MIN_VALUE])))

;; e: {:ls the longs in scope, :arrs the arrays}
(defn- gen-place
  "[array index], the index in bounds more often than not."
  [e d]
  (let [a (pick (:arrs e)) v (pick (:ls e))]
    [a (case (rnd 9)
         (0 1) v
         2 (list '+ v (gen-const))
         3 (list 'bit-and (gen-rl e (dec d)) (pick [1 3 7]))
         4 (list '- (list 'alength a) (rnd 4))
         5 (list 'mod (gen-rl e (dec d)) (list 'alength a))
         6 (list '- v (rnd 3))
         7 (rnd 5)
         (gen-rl e (dec d)))]))

(defn- gen-step [e d v]
  (case (rnd 8)
    0 (list 'inc v)
    1 (list '+ v (rnd 5))
    2 (list 'dec v)
    3 v
    4 (list '- v (gen-const))
    5 (list '+ v (gen-rl e (dec d)))
    6 (list 'bit-xor v (gen-rl e (dec d)))
    (gen-rl e (dec d))))

(defn- gen-tail
  "A loop body's tail: recur, an exit, or a form with tails of its own."
  [e d {:keys [vars counter] :as lp}]
  (case (if (<= d 0) (rnd 3) (rnd 8))
    (0 1) (list* 'recur counter (mapv #(gen-step e d %) vars))
    2 (gen-rl e (dec d))
    (3 4 5) (list 'if (gen-rb e (dec d)) (gen-tail e (dec d) lp) (gen-tail e (dec d) lp))
    6 (let [v (ref-name "v")]
        (list 'let [v (gen-rl e (dec d))] (gen-tail (update e :ls conj v) (dec d) lp)))
    7 (let [[a i] (gen-place e d)]
        (list 'do (list 'aset a i (gen-rl e (dec d))) (gen-tail e (dec d) lp)))))

(defn- gen-rloop
  "A loop of one to three variables beside a counter that ends it."
  [e d]
  (let [k (ref-name "k") up (chance 50) n (inc (rnd 9))
        vs (vec (repeatedly (inc (rnd 3)) #(ref-name "i")))
        inits (mapv (fn [_] (if (chance 60) (gen-const) (gen-rl e (dec d)))) vs)
        in (update e :ls into (if up (conj vs k) vs))
        v (first vs)
        test (case (rnd 6)
               0 (list '< v (list 'alength (pick (:arrs e))))
               1 (list '<= v (gen-rl in 1))
               2 (list '< v (pick (:ls e)))
               3 (list '>= v (gen-const))
               4 true
               (gen-rb in 1))]
    (list 'loop (into [k (if up 0 n)] (interleave vs inits))
          (list 'if (list 'and (if up (list '< k n) (list '> k 0)) test)
                (gen-tail in (dec d) {:vars vs :counter (list (if up 'inc 'dec) k)})
                (gen-rl in (dec d))))))

(defn- gen-rl [e d]
  (if (<= d 0)
    (if (chance 30) (gen-const) (pick (:ls e)))
    (let [sub #(gen-rl e (dec d))]
      (case (rnd 26)
        (0 1 2) (list (pick '[+ - *]) (sub) (sub))
        3 (list (pick '[+ - *]) (sub) (gen-const))
        4 (list (pick '[quot rem mod]) (sub) (if (chance 60) (pick [1 2 3 -1 -7 16 1024]) (sub)))
        5 (list (pick '[inc dec - abs Math/abs]) (sub))
        6 (list (pick '[max min Math/max Math/min]) (sub) (sub))
        7 (list (pick '[bit-and bit-or bit-xor]) (sub) (if (chance 60) (pick [1 7 255 4095 -8]) (sub)))
        8 (list (pick '[bit-shift-left bit-shift-right unsigned-bit-shift-right])
                (sub) (if (chance 70) (pick [0 1 2 31 32 58 62 63 64 65 -1]) (sub)))
        9 (list 'alength (pick (:arrs e)))
        (10 11) (let [[a i] (gen-place e d)] (list (pick '[aget aget gen-get]) a i))
        12 (list 'if (gen-rb e (dec d)) (sub) (sub))
        (13 14) (let [v (ref-name "v")] (list 'let [v (sub)] (gen-rl (update e :ls conj v) (dec d))))
        15 (let [v (ref-name "a")]
             (list 'let [v (case (rnd 4)
                             0 (list 'long-array (list 'bit-and (sub) 7))
                             1 (list 'aclone (pick (:arrs e)))
                             2 (list 'gen-ramp (rnd 6) (sub))
                             (list 'long-array (rnd 6)))]
                   (gen-rl (update e :arrs conj v) (dec d))))
        (16 17 18 19) (gen-rloop e d)
        20 (let [[a i] (gen-place e d)] (list 'do (list 'aset a i (sub)) (sub)))
        21 (let [[a i] (gen-place e d)] (list (pick '[gen-put gen-put-at]) a i (sub)))
        22 (list 'gen-sum (pick (:arrs e)) (rnd 3))
        23 (list 'gen-gcd (sub) (sub))
        24 (list '* (pick (:ls e)) 1)
        ;; many values live across one more expression
        25 (let [vs (vec (repeatedly (+ 6 (rnd 14)) #(ref-name "w")))]
             (list 'let (vec (mapcat (fn [v] [v (list (pick '[bit-xor bit-and bit-or]) (pick (:ls e)) (rnd 64))]) vs))
                   (list* 'bit-xor (gen-rl (update e :ls conj (first vs)) (dec d)) vs)))))))

(defn- gen-rb [e d]
  (if (or (<= d 0) (chance 70))
    (list (pick '[< <= > >= = == not=]) (pick (:ls e)) (if (chance 40) (gen-const) (gen-rl e (dec d))))
    (case (rnd 4)
      0 (list 'not (gen-rb e (dec d)))
      (1 2) (list (pick '[and or]) (gen-rb e (dec d)) (gen-rb e (dec d)))
      (list (pick '[zero? pos? neg?]) (gen-rl e (dec d))))))

(def ref-inputs [[(la 1 2 3 4 5) (la 9 -8 7) 2 3]
                 [(la) (la 1152921504606846975 -3) 0 -1]
                 [(la 5 5 -5 100 7 8 9) (la 1) Long/MAX_VALUE 7]
                 [(la 1 0 1) (la 2 4 6 8 10) Long/MIN_VALUE 9223372036854775806]
                 [(la 3 2) (la 2 4 6 8 10 1 1 1) 4294967296 4294967296]])

(defn ref-fuzz! []
  (doseq [k (range ref-n)]
    (let [seed (+ ref-seed (* 7919 k))
          before (count @failures)
          _ (reset! ref-names 0)
          body (binding [*rng* (atom seed)] (gen-rl '{:ls [n m] :arrs [ls lt]} 4))]
      (when (System/getenv "NATIVE_FUZZ_TRACE")
        (binding [*out* *err*] (println "ref seed" seed (pr-str body)) (flush)))
      ;; the JIT for each, cc for one in ten (a cc run costs 20 of the JIT's)
      (check-ref (str "ref fuzz seed=" seed) '[^longs ls ^longs lt ^long n ^long m] [body] ref-inputs
                 :jit-only (pos? (mod k 10)) :verify (odd? k))
      (when (> (count @failures) before) (println "  program:" (pr-str body)))))
  (println "ref fuzz:" ref-n "programs from seed" ref-seed "-- outcomes" (pr-str @ref-count)))
(ref-fuzz!)

(def golden-unseen
  ;; only meaningful for the default fuzz run, which is what golden.edn records
  (when-not (some #(System/getenv %) ["NATIVE_FUZZ_SEED" "NATIVE_FUZZ_N" "NATIVE_FUZZ_SKIP"])
    (remove @golden-seen (keys @golden))))
(if golden-write?
  (do (swap! golden #(apply dissoc % golden-unseen))
      (spit golden-path
            (with-out-str
              (println ";; test/chez/native-test.clj's golden oracle: what each row answered when")
              (println ";; regions had a Jolt fallback. Regenerate only with NATIVE_GOLDEN=write.")
              (println "{")
              (doseq [[k v] (sort-by key @golden)] (println (pr-str k) (pr-str v)))
              (println "}")))
      (println "native-test: wrote" (count @golden) "golden outcomes"))
  (do (when (seq golden-unseen)
        (fail! (str (count golden-unseen) " golden.edn entries no row produced (renamed, reordered or"
                    " deleted rows?), e.g. " (pr-str (take 3 golden-unseen)))))
      (println "native-test:" @golden-checked "outcomes matched golden.edn")))
(if (seq @failures)
  (do (println (count @failures) "native-test failure(s)") (System/exit 1))
  (do (doseq [^java.io.File f (.listFiles (java.io.File. ^String work-dir))] (.delete f))
      (.delete (java.io.File. ^String work-dir))
      (println "NATIVE OK")))
