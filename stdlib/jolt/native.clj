(ns jolt.native
  "Native regions: a block of numeric code compiled to C by jolt build, with
  Carp-style ownership so the arrays it creates are freed deterministically and
  nothing it allocates can escape.

      (require '[jolt.native :refer [native]])

      (defn norm [^doubles xs]
        (native [^doubles xs]
          (let [n (alength xs)]
            (loop [i 0 s 0.0]
              (if (< i n)
                (recur (inc i) (+ s (* (aget xs i) (aget xs i))))
                (Math/sqrt s))))))

  The vector names the locals the region reads, each with its type: ^long,
  ^double, ^boolean, ^doubles or ^longs (an array the region borrows: it reads
  and writes the caller's array in place, and cannot keep it), or ^bytes (a
  byte-array the region only reads, each element a signed byte as a long). A borrowed
  long-array holds fixnums, so storing a value outside -2^60..2^60-1 into one
  raises; widen it outside the region first. The body is a
  subset of Clojure: let, if, when, do, loop/recur, dotimes, and/or/not,
  arithmetic and comparisons, quot/rem/mod, bit-and/bit-or/bit-xor/bit-not and
  the three shifts, long/double, aget/aset/alength,
  double-array/long-array/aclone (arrays the region owns), max/min/abs and
  Math/max, min, abs (over longs or over doubles, each answering as the same
  call outside a region does), and Math/sqrt, sin, cos, tan, exp, log, floor,
  ceil, pow, atan2. It returns a long, double, boolean, nil, or an array it
  owns, which arrives as a fresh double-array or long-array.

  The region is checked when it is compiled — in the REPL too — and a program
  that would use an array after giving it away, or let one escape, is a compile
  error. Long arithmetic overflows as on the JVM (ArithmeticException) rather
  than promoting to a bignum, and every failure raises the JVM's exception.

  By default, while a region runs as C, other threads keep running and
  collecting, and the arrays it borrows are pinned in place for the call
  (about 45ns a call). Mark the vector ^:hold-gc for a plain call (about 2.5ns)
  that holds every other thread's collection until the region returns, as
  GHC's unsafe foreign calls do; use it only for regions that finish quickly.
  Either way the region is memory safe.

      (native ^:hold-gc [^double x] (* x x))

  A region always runs as native code, from the same C. jolt build compiles it
  with the C compiler and links it into the binary, so a build needs a C compiler
  for a program with regions. Anywhere else (the REPL, jolt run) jolt compiles
  the region in process with MIR (github.com/vnmakarov/mir) when its call site
  loads, so a hot loop runs at native speed while you tune it. Where there is
  no native path (the gambit target, a platform MIR does not support) calling a
  region raises UnsupportedOperationException."
  (:require [clojure.string :as str]
            [jolt.native.ast :as ast]
            [jolt.native.memory :as memory]
            [jolt.native.emit :as emit]
            [jolt.native.rt]
            [jolt.ffi]
            [jolt.scheme]))

(defn- fnv32
  "FNV-1a over the string's chars, kept in 32 bits: a stable name for a region
  across processes (the build's and the binary's must agree)."
  [s offset]
  (reduce (fn [h c] (bit-and (* (bit-xor h (int c)) 16777619) 0xffffffff))
          offset s))

(defn- region-sym [src]
  (str "jn_" (format "%08x%08x" (fnv32 src 2166136261) (fnv32 src 84696351))))

(defn- param-kind [t]
  (cond (= t [:ref :double]) :doubles (= t [:ref :long]) :longs (= t [:ref :byte]) :bytes
        (= t :long) :long (= t :double) :double (= t :bool) :bool))

(defn- result-kind [t]
  (cond (= t [:array :double]) :doubles (= t [:array :long]) :longs
        (#{:unit :never} t) :unit :else t))

(defn compile-region
  "Check and lower a region. Answers {:sym :src :region} — the C entry's name
  and source, and the checked IR. Throws the region's compile error."
  [params body]
  (let [r (memory/check-region (ast/analyze-region params body))
        sym (region-sym (emit/emit-region r "JN_SYM"))]
    {:sym sym :src (emit/emit-region r sym) :region r}))

(defn- specialized-names
  "The params a region's ^{:specialize [...]} names, checked: scalar params of
  the region, each once."
  [params region]
  (when-let [names (:specialize (meta params))]
    (let [types (into {} (map (juxt (comp #(with-meta % nil) :name) :type) (:params region)))]
      (when-not (and (vector? names) (seq names) (every? symbol? names) (apply distinct? names))
        (throw (ex-info (str "native: :specialize takes a vector of parameter names, got " (pr-str names))
                        ast/error-data)))
      (doseq [n names]
        (let [t (types n)]
          (cond
            (nil? t) (throw (ex-info (str "native: :specialize names " n ", which is not a parameter")
                                     ast/error-data))
            (not (#{:long :double :bool} t))
            (throw (ex-info (str "native: :specialize takes ^long ^double or ^boolean parameters; " n
                                 " is an array (specialize on a long that gives its size)")
                            ast/error-data)))))
      names)))

(defmacro native
  "Run body as native code: linked into a jolt build binary, compiled by the
  JIT elsewhere. params names the locals it reads, each hinted ^long ^double
  ^boolean ^doubles ^longs or ^bytes.

  ^{:specialize [n ...]} on params also compiles the region once per distinct
  value of those scalar parameters the call site sees, with the values as
  constants, so the range analysis works with real numbers (a fixed size, a
  constant stride) and more checks drop out. Each variant is compiled by the
  JIT the first time its values arrive, up to :max-variants of them (8 by
  default); other values, and a binary jolt build made (which has no JIT), run
  the region as written. The answers are the same either way."
  [params & body]
  (let [{:keys [sym src region]} (binding [ast/*line* (:line (meta &form))]
                                   (compile-region params body))
        plain (mapv #(with-meta (:name %) nil) (:params region))
        ;; (jolt.native/__region sym src [param-kinds] result-kind [args] raise! mode)
        ;; the analyzer derives the Chez foreign types from the kinds
        generic (list 'jolt.native/__region
                      sym src
                      (mapv (comp param-kind :type) (:params region))
                      (result-kind (:type region))
                      plain
                      'jolt.native.rt/raise!
                      (if (:hold-gc (meta params)) :hold-gc :pinned))
        spec (specialized-names params region)]
    (if-not spec
      generic
      (let [keep-params (vec (remove (comp (set spec) #(with-meta % nil)) params))
            f (gensym "variant")
            names (mapv #(with-meta % nil) params)
            ;; the generic C is positional, so a site is what it specializes by
            ;; POSITION: two regions with the same C that specialize a param of
            ;; the same name at different positions are different sites. Sites
            ;; that agree on positions, mode, budget and namespace share variants.
            idx (mapv (fn [n] (first (keep-indexed #(when (= n %2) %1) names))) spec)
            mode (if (:hold-gc (meta params)) "hold-gc" "pinned")
            max (get (meta params) :max-variants 8)
            site (symbol (str sym "$" (str/join "," idx) "$" mode "$" max "$" (ns-name *ns*)))]
        ;; the site's state is found once, when the call site loads; a call
        ;; past that only casts its values and looks them up
        `(let [~f (site-variant (jolt.host/load-time-value
                                 (site-state '~site '~params '~(vec body) '~spec ~max '~(ns-name *ns*)))
                                ~(if (= 1 (count spec)) (first spec) (vec spec)))]
           (if ~f
             (~f ~@(mapv #(with-meta % nil) keep-params))
             ~generic))))))

(defn- on-form? [x] (and (seq? x) (= 'on (first x))))

(defn- on-variants
  "A helper's (on guard body...) forms as [{:guard g :body [...]}], or nil when
  it has a plain body. A guard is a C preprocessor condition, or :default."
  [name body]
  (when (some on-form? body)
    (when-not (every? on-form? body)
      (throw (ex-info (str "defnative " name ": with (on ...) bodies, every form must be one")
                      ast/error-data)))
    (let [vs (mapv (fn [[_ guard & forms]]
                     (when-not (or (= :default guard)
                                   (and (string? guard) (not (str/blank? guard))
                                        (not (re-find #"[\r\n]" guard))))
                       (throw (ex-info (str "defnative " name ": a guard is a one-line C condition"
                                            " string or :default, got " (pr-str guard))
                                       ast/error-data)))
                     (when (empty? forms)
                       (throw (ex-info (str "defnative " name ": (on " (pr-str guard) ") has no body")
                                       ast/error-data)))
                     {:guard guard :body (vec forms)})
                   body)]
      (when (< 1 (count (filter #(= :default (:guard %)) vs)))
        (throw (ex-info (str "defnative " name ": more than one (on :default ...)")
                        ast/error-data)))
      vs)))

(defmacro defnative
  "A helper native regions can call. Its parameters need no hints: the helper
  is compiled once per distinct set of argument types it is called with, as
  Carp concretizes a generic function, so (defnative dot [xs ys] ...) works on
  double arrays in one region and long arrays in another. An array argument is
  borrowed unless the body gives it away (returns it, or passes it to a helper
  that takes it); then the helper takes ownership and the caller's binding is
  moved, which the compiler infers and names in its error. A helper can create
  and return arrays of its own. A helper that calls itself has its
  result type inferred from its base case; a return hint, (defnative ^double f
  [x] ...), is optional and checked.

  A helper can give a body per platform or per CPU, chosen by the C compiler,
  as Ferret's defnative does:

      (defnative sum [xs]
        (on \"defined(__aarch64__)\" ...)
        (on :default ...))

  Each guard is a C preprocessor condition; the first that holds is compiled,
  and a platform no guard covers is a build error unless there is an
  (on :default ...). The bodies must agree on their result type and on which
  arguments they take. jolt build compiles for its C compiler's default target
  (usually the baseline); the JIT compiles on the machine the code runs on and
  defines the macro of
  each feature its CPU has (see cpu-features), so a SIMD body and a portable
  one can sit side by side and each machine runs the one it can:

      (defextern ^double dot-avx2 [^doubles xs ^doubles ys])  ; cc -mavx2, in a :jolt/native lib
      (defnative dot [xs ys]
        (on \"defined(__AVX2__)\" (dot-avx2 xs ys))
        (on :default (loop [i 0 s 0.0] ...)))

  MIR's C compiler has no SIMD intrinsics, so a SIMD body calls C that has
  them, through defextern.

  Outside a region, name is an ordinary fn over the same body (the :default
  one, or the first), with Jolt's own semantics. As with defn, a docstring may
  come before the parameters."
  {:arglists '([name doc-string? params & body])}
  [name & more]
  (let [[doc [params & body]] (if (string? (first more)) [(first more) (rest more)] [nil more])
        _ (when-not (vector? params)
            (throw (ex-info (str "defnative " name ": expected a parameter vector, got " (pr-str params))
                            ast/error-data)))
        variants (on-variants name body)
        default (or (first (filter #(= :default (:guard %)) variants)) (first variants))
        helper (cond-> {:params (mapv #(with-meta % nil) params)
                        :body (if variants (:body default) (vec body))
                        :ns (ns-name *ns*)
                        :ret (:tag (meta name))}
                 variants (assoc :variants variants))]
    `(def ~(vary-meta name #(cond-> (merge {:arglists (list 'quote (list params))} %
                                           {:jolt.native/helper (list 'quote helper)})
                              doc (assoc :doc doc)))
       (fn ~(mapv #(with-meta % nil) params) ~@(:body helper)))))

(def ^:private extern-types {'long :long 'double :double 'boolean :bool})
(def ^:private extern-arrays {'doubles [:array :double] 'longs [:array :long]})
(def ^:private ffi-types {:long :int64 :double :double :bool :bool :unit :void})

(defn- extern-type [sym what arrays?]
  (let [tag (:tag (meta sym)) tag (if (string? tag) (symbol tag) tag)]
    (or (extern-types tag)
        (and arrays? (extern-arrays tag))
        (throw (ex-info (str "defextern: " what " needs a hint of ^long ^double or ^boolean"
                             (when arrays? ", or ^doubles ^longs") ", got " (pr-str tag))
                        ast/error-data)))))

(def ^:private extern-array-class
  {:doubles (class (double-array 0)) :longs (class (long-array 0))})

(defn extern-call
  "Call raw, a jolt.ffi binding whose array parameters each take a pointer
  and a length, with jolt arrays: each array is copied into foreign memory for
  the call and copied back after it, so what the C wrote shows, as it does in
  a region, where the C gets the array's own storage. kinds says which
  arguments are arrays (:doubles, :longs) and which are scalars (nil)."
  [raw kinds args]
  ;; each buffer is recorded as soon as it exists, so one argument failing to
  ;; copy (not an array) frees those made before it; copied back only once
  ;; the call ran
  (let [held (volatile! [])
        called (volatile! false)]
    (try
      (let [cargs (vec (mapcat (fn [k a]
                                 (if-not k
                                   [a]
                                   ;; a declared array parameter is a contract: nil
                                   ;; is the NPE, not the 0 an unhinted alength puns
                                   (let [_ (when (nil? a)
                                             (throw (NullPointerException.
                                                     (str "defextern: a ^" (name k) " argument got nil"))))
                                         _ (when (not= (class a) (extern-array-class k))
                                             (throw (ClassCastException.
                                                     (str "defextern: a ^" (name k) " argument got "
                                                          (.getName (class a))))))
                                         n (alength a) t (if (= k :doubles) :double :int64)
                                         p (jolt.ffi/alloc (* 8 (max 1 n)))]
                                     (vswap! held conj {:p p :n n :t t :arr a})
                                     (jolt.ffi/write-array p t a)
                                     [p n])))
                               kinds args))]
        (vreset! called true)
        (apply raw cargs))
      (finally
        (doseq [{:keys [p n t arr]} @held]
          (try
            (when @called
              (let [back (jolt.ffi/read-array p t n)]
                (dotimes [i n] (aset arr i (aget back i)))))
            (finally (jolt.ffi/free p))))))))

(defmacro defextern
  "Declare a C function native regions can call:

      (defextern ^double fast-erf [^double x])
      (defextern ^long next-seed [^long s] {:c \"xs_next\" :header \"xorshift.h\"})
      (defextern scale! [^doubles xs ^double k])   ; C: void scale_(double *, int64_t, double)

  Scalars are ^long ^double ^boolean; no result hint is a void function,
  answering nil. An array parameter (^doubles, ^longs) reaches C as a pointer
  to its elements and their count (int64_t), for the length of the call: the
  function may read and write them but must not keep the pointer. A region
  passes an array's own storage; a borrowed ^longs (stored as fixnums) has to
  be passed as (aclone xs).

  The region's C calls the function directly: it is declared from these hints,
  or by its :header when one is given (as Ferret's native-header does). A jolt
  build links it like any other symbol, so it must come from a :static
  :jolt/native library (or libc/libm); the JIT finds it among the libraries
  this process has loaded. Outside a region, name calls the same function
  through jolt.ffi, copying arrays in and back out.

  Outside a build the JIT reads a :header itself, with MIR's C compiler,
  which cannot parse every system's headers (Android's bionic ones among
  them); a region whose header it cannot read raises there. A header that
  only declares the function can be swapped for the hinted prototype.

  The C name is the symbol's with each character C does not allow as _
  (fast-erf is fast_erf), unless :c names it. Without a :header the
  prototype comes from the hints, so a function libc already declares
  (abs, labs) needs its own :header or a wrapper of another name: the
  hinted prototype would conflict with the one the region's C includes.

  The same array passed twice reaches C as one pointer from a region, but
  name called outside one copies each argument into its own buffer: a
  function that reads one while it writes the other sees different values in
  the two, so pass distinct arrays.

  The checker cannot see into the C: a region that calls one is memory safe
  only as far as that function is."
  [name params & [opts]]
  (let [c (or (:c opts) (str/replace (str name) #"[^A-Za-z0-9_]" "_"))
        header (:header opts)
        ret (if (:tag (meta name)) (extern-type name (str "the result of " name) false) :unit)
        ps (mapv #(extern-type % (str "parameter " %) true) params)
        kinds (mapv #(case % [:array :double] :doubles [:array :long] :longs nil) ps)
        info (list 'quote {:c c :header header :params ps :ret ret})]
    (when-not (re-matches #"[A-Za-z_][A-Za-z0-9_]*" c)
      (throw (ex-info (str "defextern: " (pr-str c) " is not a C identifier; name it with {:c \"...\"}")
                      ast/error-data)))
    (when (and header (not (re-matches #"<?[A-Za-z0-9_./+-]+>?" header)))
      (throw (ex-info (str "defextern: bad header " (pr-str header)) ast/error-data)))
    (if (some some? kinds)
      (let [raw (symbol (str name "__c"))
            args (mapv #(with-meta (symbol (str "a" %)) nil) (range (count ps)))]
        `(do (jolt.ffi/defcfn ~(vary-meta raw assoc :private true) ~c
               ~(vec (mapcat #(if (vector? %) [:pointer :int64] [(ffi-types %)]) ps))
               ~(ffi-types ret))
             (def ~(vary-meta name assoc :jolt.native/extern info)
               (fn ~args (extern-call ~raw ~kinds ~args)))))
      `(jolt.ffi/defcfn ~(vary-meta name assoc :jolt.native/extern info)
         ~c ~(mapv ffi-types ps) ~(ffi-types ret)))))

(defn jit?
  "Whether this process can compile a native region itself: true in jolt (the
  REPL, jolt run) on a machine MIR supports; false in a binary jolt build made,
  which runs only the regions linked into it."
  []
  (boolean (jolt.scheme/call "jolt-native-jit?")))

(def ^:private feature-keywords
  {"__SSE4_1__" :sse4.1 "__SSE4_2__" :sse4.2 "__POPCNT__" :popcnt "__AVX__" :avx
   "__AVX2__" :avx2 "__FMA__" :fma "__BMI2__" :bmi2 "__AVX512F__" :avx512f "__ARM_NEON" :neon
   "__SSE3__" :sse3 "__SSSE3__" :ssse3 "__BMI__" :bmi "__F16C__" :f16c "__LZCNT__" :lzcnt})

(defn cpu-features
  "The CPU features the JIT compiles regions for in this process, as keywords
  (:avx2, :fma, :neon ...): it defines each one's C macro (__AVX2__, __FMA__,
  __ARM_NEON ...), so a defnative's (on \"defined(__AVX2__)\" ...) body runs
  on the machines that have it. jolt build compiles for its C compiler's
  default target, usually the baseline, where those macros are off. Empty
  without a JIT; JOLT_MIR_CPU=baseline makes the JIT target the baseline,
  which keeps what every core of the architecture has (:neon on AArch64)."
  []
  (into #{} (keep feature-keywords) (jolt.scheme/call "jolt-native-cpu-features")))

(defn native-fn
  "Compile a native region at runtime, from data: params is the vector native
  takes (hinted symbols) and body a seq of forms. Answers a fn of the params
  that runs the region as native code, compiled by the JIT before native-fn
  returns, so a program can generate a region from what it learns at runtime
  (a schema, a record layout, a size) and run it with no interpretation left.
  A region's compile error throws here. Names in body (defnative helpers,
  defexterns, macros) resolve in ns, by default the current namespace.

      (def sq (native-fn '[^long n] '((* n n))))
      (sq 7) ;=> 49

  Each distinct region is compiled once and kept, its C source and machine
  code, for the life of the process: the same params and body answer the
  compiled code again, but a program that generates regions without bound
  (one per request, say) grows without bound. Generate per shape and pass the
  values that vary as parameters, or specialize on them with :specialize and
  its :max-variants budget.

  Needs the JIT (jit?): a binary jolt build made has none, and raises
  UnsupportedOperationException."
  ([params body] (native-fn params body *ns*))
  ([params body ns]
   (when-not (jit?)
     (throw (UnsupportedOperationException.
             "jolt.native/native-fn: this process has no JIT (a jolt build binary runs only the regions linked into it)")))
   (binding [*ns* (the-ns ns)]
     ;; checked first, so a bad program throws the region's own error; in ns,
     ;; where its helpers and macros resolve
     (let [{:keys [sym]} (compile-region params body)
           f (eval (list 'fn* (mapv #(with-meta % nil) params)
                         (list* 'jolt.native/native params body)))]
       ;; loading the fn compiled the region; one the JIT could not compile or
       ;; link (a defextern nothing loaded defines) raises here, not at a call
       (when-not (jolt.scheme/call "jolt-native-entry" sym)
         (jolt.scheme/call "jolt-native-unavailable" sym))
       f))))

;; --- specialization -----------------------------------------------------------
;; site symbol -> SiteState. A site's state is made once, when its call site
;; loads (or the first site with its key does), and holds what a call needs:
;; the kinds of the specialized params, and its variants, cast-value key ->
;; variant fn or :failed. open is false once the site may compile no more
;; variants (its budget is spent, or the process has no JIT), so such a call
;; looks its values up and runs the region as written, taking no lock.
(def ^:private sites (atom {}))
(declare specialized-body)

(deftype SiteState [site kinds one params body names max ns variants vals open])

(defn- specialized-types [params]
  (into {} (map (fn [p] [(with-meta p nil) (str (:tag (meta p)))]) params)))

(defn- refused-boolean [v]
  (ClassCastException. (str "native region: a ^boolean parameter got "
                            (if (nil? v) "nil" (.getName (class v))))))

(defn- cast-specialized
  "The values of the specialized params cast as the region casts its arguments
  (jolt-native-arg-long, -double, -bool), so a variant sees what the region
  would have."
  [types names vals]
  (mapv (fn [n v]
          (case (types n)
            "long" (long v)
            "double" (double v)
            "boolean" (if (boolean? v) v (throw (refused-boolean v)))))
        names vals))

(defn- cast-long [v] (try (long v) (catch Throwable _ nil)))
(defn- cast-double [v] (try (double v) (catch Throwable _ nil)))

(defn- cast-key
  "A value's cast (as the region casts it) and its key in one step: [cast key],
  or nil for a value the region's cast refuses, which then raises its own
  error. A zero or NaN double is keyed by its bits, since = treats 0.0 and
  -0.0 as one value (and NaN as none) but a variant with either constant can
  answer differently ((* k x) is -0.0 for one and 0.0 for the other)."
  [kind v]
  ;; the common arms first and the casts that can throw out of line: a try in
  ;; this fn's body made every call pay for it
  (cond (identical? kind :long) (if (int? v) v (cast-long v))
        (identical? kind :double) (when-let [d (if (double? v) v (cast-double v))]
                                    ;; only 0.0, -0.0 and NaN need their bits
                                    (if (and (== d d) (not (== d 0.0)))
                                      d
                                      [::bits (Double/doubleToRawLongBits d)]))
        :else (when (boolean? v) v)))

(defn- key-cast [kind k]
  (if (and (= kind :double) (vector? k)) (Double/longBitsToDouble (nth k 1)) k))

(defn site-state
  "The state of the specialized site named site, made the first time a call
  site with that name loads. Called by native's expansion, through
  load-time-value."
  [site params body names max ns]
  (or (get @sites site)
      (locking sites
        (or (get @sites site)
            (let [types (specialized-types params)
                  kinds (mapv #(case (types %) "long" :long "double" :double "boolean" :bool) names)
                  st (SiteState. site kinds (when (= 1 (count kinds)) (first kinds))
                                 params body names max ns (atom {}) (atom {})
                                 (volatile! (jit?)))]
              (swap! sites assoc site st)
              st)))))

(defn- compile-variant
  "The variant of st at key k (cast values cs), compiled under the site's lock
  while the site is open: the fn, or nil."
  [^SiteState st k cs]
  (locking st
    (let [known @(.-variants st)
          hit (get known k)]
      (cond
        (fn? hit) hit
        (= :failed hit) nil
        (not @(.-open st)) nil
        (>= (count known) (.-max st)) (do (vreset! (.-open st) false) nil)
        :else
        (let [f (try (let [[keep b] (specialized-body (.-params st) (.-body st) (.-names st) cs)]
                       (native-fn keep b (.-ns st)))
                     (catch Throwable _ :failed))]
          (swap! (.-variants st) assoc k f)
          (when (fn? f) (swap! (.-vals st) assoc k cs))
          (when (>= (count @(.-variants st)) (.-max st)) (vreset! (.-open st) false))
          (when (fn? f) f))))))

(defn- site-miss
  "A site's lookup of key k found hit, which is not a variant fn: nil, or the
  variant compiled now while the site is open."
  [^SiteState st k hit]
  (when (and (nil? hit) @(.-open st))
    (compile-variant st k (if (.-one st)
                            [(key-cast (.-one st) k)]
                            (mapv key-cast (.-kinds st) k)))))

(defn site-variant
  "The variant of the site st for the specialized params' values (v, the one
  value of a site that specializes one param, else the vector vals): compiled
  by the JIT on the first call with these values, while the site has fewer
  than its :max-variants of them; nil (run the region as written) past that,
  without a JIT, when the variant failed to compile, or for an argument the
  region's cast refuses (so the region raises its own error). Values are keyed
  after the region's casts, so 2 and 2.0 for a ^double share one variant."
  [^SiteState st v]
  (let [one (.-one st)
        k (if one
            ;; a long already in range is its own key: no call
            (if (and (identical? one :long) (int? v)) v (cast-key one v))
            (let [ks (mapv cast-key (.-kinds st) v)] (when (every? some? ks) ks)))]
    (when (some? k)
      (let [hit (get @(.-variants st) k)]
        (if (fn? hit) hit (site-miss st k hit))))))

(defn specialized-body
  "The body of the variant of a region specialized on names (its params) at
  vals: body with each name bound to its value, the value cast as the region
  casts the argument. Answers [params-left body]; params-left keeps the
  region's other options (^:hold-gc)."
  [params body names vals]
  (let [cast (cast-specialized (specialized-types params) names vals)
        keep (with-meta (vec (remove (comp (set names) #(with-meta % nil)) params))
               (dissoc (meta params) :specialize :max-variants))]
    [keep (list (list* 'let (vec (interleave names cast)) body))]))

(defn specializations
  "Each specialized region site that has compiled a variant, as a map of a
  symbol naming the site (its region and the positions it specializes) to the
  value vectors it has variants for."
  []
  (into {} (keep (fn [[site ^SiteState st]]
                   (when-let [vs (seq (vals @(.-vals st)))] [site (vec vs)])))
        @sites))

(defn linked-regions
  "Each native region whose call site has loaded in this process, as a map of
  its C symbol to how it runs here: :linked (compiled into a binary jolt build
  made), :jit (compiled in this process, in the REPL or under jolt run), or
  nil (no native path here; calling it raises)."
  []
  (into {} (map (fn [[sym how]] [sym (some-> how keyword)]))
        (jolt.scheme/call "jolt-native-linked")))
