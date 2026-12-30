(ns jolt.backend-scheme.ffi
  "jolt.ffi lowering for the Scheme back end: foreign procedures — fixed,
  declared-tail varargs and bare-marker varargs — foreign callables, aggregate
  layouts, and the marshaling across the C boundary in both directions."
  (:require [clojure.string :as str]
            [jolt.backend-scheme.names :refer [chez-str-lit]]
            [jolt.backend-scheme.session :refer [fresh-label target]]
            [jolt.backend-scheme.hoist :refer [hoist-load-time *load-time-pool*]]))

;; jolt.ffi/__cfn -> a Chez foreign-procedure (jolt-ffi). The C symbol + types are
;; compile-time literals from the analyzer, so this emits a real typed binding;
;; the resulting Scheme procedure is callable like any jolt fn. The library must
;; have loaded the shared object (jolt.ffi/load-library) before this def runs.
;; Keep this in agreement with ffi-type->chez in host/chez/java/ffi.ss: these are
;; the compile-time signature and runtime memory halves of one public contract.
;; This table is baked into each checked-in compiler seed.
(def ^:private ffi-types
  {"int" "int" "uint" "unsigned-int"
   "int8" "integer-8" "i8" "integer-8"
   "int16" "integer-16" "short" "integer-16"
   "uint16" "unsigned-16" "ushort" "unsigned-16"
   "int32" "integer-32" "uint32" "unsigned-32"
   "long" "long" "ulong" "unsigned-long"
   "int64" "integer-64" "uint64" "unsigned-64" "size_t" "size_t" "ssize_t" "ssize_t"
   "iptr" "iptr" "uptr" "uptr" "double" "double" "float" "float"
   "pointer" "void*" "void*" "void*" "string" "string" "void" "void"
   "uint8" "unsigned-8" "u8" "unsigned-8" "byte" "unsigned-8" "char" "char"
   ;; :bool is a ONE-BYTE C boolean (C99 _Bool / stdbool.h), so it travels as
   ;; unsigned-8 and the value is converted at the boundary — Chez's own
   ;; `boolean` foreign type is int-sized, which is the wrong width for _Bool
   ;; and would read three bytes of whatever sat next to it on a return.
   "bool" "unsigned-8"})
(defn ffi-type->chez [t]
  (or (ffi-types t) (throw (ex-info (str "jolt.ffi: unknown foreign type :" t) {}))))

(defn- emit-ffi-layout-ftype [type]
  (cond
    (string? type) (ffi-type->chez type)
    ;; A union is the same member list under Chez's other aggregate ftype, so it
    ;; gets its size, alignment and (all-equal) member offsets from ftype-sizeof
    ;; and ftype-&ref exactly as a struct does — no layout arithmetic here.
    (or (= :struct (:ffi-kind type)) (= :union (:ffi-kind type)))
    (str "(" (if (= :union (:ffi-kind type)) "union" "struct") " "
         (str/join
          " "
          (map-indexed
           (fn [i field]
             (str "[f" i " " (emit-ffi-layout-ftype (:type field)) "]"))
           (:fields type)))
         ")")
    (= :array (:ffi-kind type))
    (str "(array " (:count type) " " (emit-ffi-layout-ftype (:type type)) ")")
    :else
    (throw (ex-info "jolt.ffi: invalid analyzed layout type" {:type type}))))

(declare ffi-layout-descendant-entries)

(def ^:private ffi-layout-index-marker ::ffi-layout-index)

(defn- ffi-layout-entry [type public-path emitted-path]
  (cons {:path public-path :emitted-path emitted-path :type type}
        (ffi-layout-descendant-entries type public-path emitted-path)))

(defn- ffi-layout-descendant-entries [type public-path emitted-path]
  (cond
    (string? type) []
    (or (= :struct (:ffi-kind type)) (= :union (:ffi-kind type)))
    (mapcat
     (fn [i field]
       (ffi-layout-entry (:type field)
                         (conj public-path (:name field))
                         (conj emitted-path (str "f" i))))
     (range (count (:fields type)))
     (:fields type))
    (= :array (:ffi-kind type))
    (ffi-layout-entry (:type type)
                      (conj public-path ffi-layout-index-marker)
                      (conj emitted-path 0))
    :else
    (throw (ex-info "jolt.ffi: invalid analyzed layout type" {:type type}))))

(defn- ffi-layout-entries
  ([layout] (ffi-layout-entries layout [] []))
  ([layout public-path emitted-path]
   (mapcat
    (fn [i field]
      (let [pp (conj public-path (:name field))
            ep (conj emitted-path (str "f" i))]
        (ffi-layout-entry (:type field) pp ep)))
    (range (count (:fields layout)))
    (:fields layout))))

(defn- emit-layout-path [path]
  (str "(jolt-vector "
       (str/join " "
                 (map (fn [part]
                        (cond
                          (= part ffi-layout-index-marker)
                          "(keyword \"jolt.ffi\" \"index\")"
                          (string? part)
                          (str "(keyword #f " (chez-str-lit part) ")")
                          :else part))
                      path))
       ")"))

(defn- ffi-layout-array-entries
  ([layout] (ffi-layout-array-entries layout []))
  ([type public-path]
   (cond
     (string? type) []
     (or (= :struct (:ffi-kind type)) (= :union (:ffi-kind type)))
     (mapcat (fn [field]
               (ffi-layout-array-entries
                (:type field) (conj public-path (:name field))))
             (:fields type))
     (= :array (:ffi-kind type))
     (cons {:path public-path :count (:count type) :element-type (:type type)}
           (ffi-layout-array-entries
            (:type type) (conj public-path ffi-layout-index-marker)))
     :else
     (throw (ex-info "jolt.ffi: invalid analyzed layout type" {:type type})))))

(defn- emit-layout-descriptor [type]
  (cond
    (string? type) (str "(keyword #f " (chez-str-lit type) ")")
    (or (= :struct (:ffi-kind type)) (= :union (:ffi-kind type)))
    (str "(jolt-vector (keyword #f "
         (chez-str-lit (if (= :union (:ffi-kind type)) "union" "struct"))
         ") (jolt-vector "
         (str/join
          " "
          (map (fn [field]
                 (str "(jolt-vector (keyword #f " (chez-str-lit (:name field)) ") "
                      (emit-layout-descriptor (:type field)) ")"))
               (:fields type)))
         "))")
    (= :array (:ffi-kind type))
    (str "(jolt-vector (keyword #f \"array\") "
         (emit-layout-descriptor (:type type)) " " (:count type) ")")
    :else
    (throw (ex-info "jolt.ffi: invalid analyzed layout type" {:type type}))))

;; A (jolt-hash-map …) over the "key value" text RENDER gives each entry, an
;; entry it answers nil for left out.
(defn- emit-layout-map [render entries]
  (str "(jolt-hash-map " (str/join " " (keep render entries)) ")"))

;; Each entry's byte offset, read off a pointer at address 0 to the layout's ftype.
(defn- emit-layout-offsets [type-name entries]
  (let [base (str "(make-ftype-pointer " type-name " 0)")]
    (emit-layout-map
     (fn [entry]
       (str (emit-layout-path (:path entry)) " "
            "(ftype-pointer-address (ftype-&ref " type-name " ("
            (str/join " " (:emitted-path entry)) ") " base "))"))
     entries)))

;; The scalar type of each entry that has one.
(defn- emit-layout-types [entries]
  (emit-layout-map
   (fn [entry]
     (when (string? (:type entry))
       (str (emit-layout-path (:path entry)) " "
            "(keyword #f " (chez-str-lit (:type entry)) ")")))
   entries))

;; The define-ftype forms the layout's metadata is computed with: the layout
;; itself, a struct that puts it after one byte (its alignment is the offset it
;; lands at), and one per array element type (its stride is the element's size).
(defn- emit-layout-ftypes [type-name align-name layout arrays]
  (str "(define-ftype " type-name " " (emit-ffi-layout-ftype layout) ") "
       "(define-ftype " align-name " (struct [prefix unsigned-8] [value " type-name "])) "
       (str/join
        " "
        (map (fn [entry]
               (str "(define-ftype " (:element-name entry) " "
                    (emit-ffi-layout-ftype (:element-type entry)) ")"))
             arrays))
       (when (seq arrays) " ")))

(defn- emit-ffi-layout [node]
  (let [layout (:layout node)
        type-name (fresh-label "jolt_ffi_layout")
        align-name (fresh-label "jolt_ffi_layout_align")
        entries (vec (ffi-layout-entries layout))
        arrays (mapv #(assoc % :element-name (fresh-label "jolt_ffi_layout_element"))
                     (ffi-layout-array-entries layout))
        offsets (emit-layout-offsets type-name entries)
        types (emit-layout-types entries)
        array-counts
        (emit-layout-map (fn [entry] (str (emit-layout-path (:path entry)) " " (:count entry)))
                         arrays)
        array-strides
        (emit-layout-map (fn [entry]
                           (str (emit-layout-path (:path entry))
                                " (ftype-sizeof " (:element-name entry) ")"))
                         arrays)]
    (str "(let () "
         (emit-layout-ftypes type-name align-name layout arrays)
         "(jolt-hash-map "
         "(keyword \"jolt.ffi\" \"layout\") #t "
         "(keyword #f \"descriptor\") " (emit-layout-descriptor layout) " "
         "(keyword #f \"size\") (ftype-sizeof " type-name ") "
         "(keyword #f \"alignment\") "
         "(ftype-pointer-address (ftype-&ref " align-name " (value) "
         "(make-ftype-pointer " align-name " 0))) "
         "(keyword \"jolt.ffi\" \"offsets\") " offsets " "
         "(keyword \"jolt.ffi\" \"array-counts\") " array-counts " "
         "(keyword \"jolt.ffi\" \"array-strides\") " array-strides " "
         "(keyword \"jolt.ffi\" \"types\") " types "))")))

(defn- ffi-by-value? [type]
  (and (map? type) (= :by-value (:ffi-kind type))))

;; Marshaling across the C boundary, one fn per direction, shared by foreign
;; procedures (jolt calls C) and callables (C calls jolt) with the roles swapped.
;;
;; jolt -> C. A :string wraps so jolt's nil reaches C as a null char*: Chez's
;; `string` type already accepts #f for that, it just does not know jolt's nil,
;; and raised "invalid foreign-procedure argument" on the sentinel. Plenty of C
;; treats NULL as a real argument (setlocale queries, rlLoadShaderCode's default
;; vertex shader), and binding those as :pointer to get NULL through loses the
;; string marshaling on that parameter. :bool is one byte on the wire and jolt
;; truthiness decides it, so nil and false send 0 and everything else sends 1.
;; (float x) is a boxed java.lang.Float, and a Chez float or double position
;; takes only a flonum.
(defn- ffi-jolt->c [type expr]
  (cond
    (= "string" type) (str "(jolt-ffi-string->c " expr ")")
    (= "bool" type) (str "(jolt-ffi-bool->c " expr ")")
    (#{"float" "double"} type) (str "(jolt-ffi-float->c " expr ")")
    :else expr))

;; A :string travels as u8* wherever jolt converts it itself. A foreign-fn's
;; ARGUMENT is an immobile copy built by jolt-ffi-string-arg
;; (host/chez/java/ffi.ss), so a callback that collects can't move it while C
;; holds the pointer. What C hands over, a foreign-fn's result or a callback's
;; argument, arrives as octets and jolt-ffi-c->string decodes them: Chez's
;; `string` would drop a leading BOM. Only a callback's RESULT stays `string`.
(defn- ffi-wire-type->chez [type]
  (if (= "string" type) "u8*" (ffi-type->chez type)))

(defn- ffi-string-arg [expr]
  (str "(jolt-ffi-string-arg " expr ")"))

;; Each :string argument is bound to its converted bytevector ahead of the call
;; and kept live until C returns: the address C holds doesn't count as a
;; reference. A :capture-native-error call answers two values, passed through.
(defn- ffi-kept-call [call names two-values?]
  (if (empty? names)
    call
    (let [keeps (str/join " " (map (fn [n] (str "(keep-live " n ")")) names))]
      (if two-values?
        (str "(call-with-values (lambda () " call ")"
             " (lambda (result native-error) " keeps " (values result native-error)))")
        (str "(let ((result " call ")) " keeps " result)")))))

(defn- ffi-bind-converted [bindings body]
  (if (empty? bindings)
    body
    (str "(let (" (str/join " " (map (fn [[n e]] (str "(" n " " e ")")) bindings)) ") "
         body ")")))

;; C -> jolt. A :string arrives as u8*, octets to decode. For a NULL char* Chez
;; hands back #f, which is Scheme's false, not jolt's nil (getenv of an unset name
;; returned false to Clojure before this). A C float reaches Clojure on the JVM as a java.lang.Float; Chez hands over the
;; single-precision flonum, so it is boxed as it is (the constructor, not a
;; helper: one call less). A double is already a jolt double.
(defn- ffi-c->jolt [type expr]
  (cond
    (= "string" type) (str "(jolt-ffi-c->string " expr ")")
    (= "bool" type) (str "(jolt-ffi-c->bool " expr ")")
    (= "float" type) (str "(make-jfloat " expr ")")
    :else expr))

;; A :capture-native-error binding's procedure returns two values, the result and
;; the errno/GetLastError captured right after the call; jolt sees them as a
;; [result native-error] vector.
(defn- ffi-capture-result [rettype call]
  (str "(call-with-values (lambda () " call ")"
       " (lambda (result native-error)"
       " (jolt-vector " (ffi-c->jolt rettype "result") " native-error)))"))

(defn- ffi-params [n]
  (mapv (fn [i] (str "a" i)) (range n)))

;; The BARE marker — [:string :int :&], babashka.ffi's form where no types follow
;; and each call's tail is inferred from the values it is given. A
;; foreign-procedure's types are fixed when it is compiled, so this cannot be one
;; procedure: it lowers to a variadic lambda over a per-binding cache, which
;; compiles one foreign-procedure per observed tail shape on first sight and
;; reuses it after (jolt-ffi-varargs-* in host/chez/java/ffi.ss, where the carrier
;; table and the costs are written down).
;;
;; SHAPE OF THE EMITTED BINDING. A rest-argument lambda would make Chez allocate
;; a list for the tail on every call, and the dispatcher would then walk it twice
;; (once to key the shape, once to marshal) and spread it back with `apply` —
;; about 18ns per tail value, which is most of what a bare marker costs. A tail
;; of nought to three values is the whole of real usage, so those arities get
;; their own case-lambda arms that carry the tail as ARGUMENTS: no list is built,
;; nothing is walked, and the foreign procedure is called directly. Longer tails
;; fall through to a rest arm that still works the general way.
;;
;; The arms and the general path agree on the cache key by construction — the
;; arity-specialized lookups are the same base-3 fold, unrolled.
;; What every arm of a bare :& binding shares, computed once per binding.
(defn- ffi-varargs-context [node vi]
  (let [fixed (subvec (:argtypes node) 0 vi)
        params (ffi-params (count fixed))
        string-params (vec (keep-indexed (fn [i param]
                                           (when (= "string" (nth fixed i)) param))
                                         params))
        native-args (mapv (fn [type param] (if (= "string" type) param (ffi-jolt->c type param)))
                          fixed params)]
    {:fixed fixed
     :params params
     :string-params string-params
     :fixed-args (if (seq native-args) (str " " (str/join " " native-args)) "")
     :capture (boolean (:capture-native-error node))
     :rettype (:rettype node)
     :cache-name (fresh-label "jolt_ffi_varargs")
     :tail-name (fresh-label "jolt_ffi_tail")}))

;; One arm's body: bind the fixed :string arguments and the marshalled tail, call
;; with all of them kept live, convert the result.
(defn- ffi-varargs-arm-body [cx tail-bindings call kept]
  (ffi-bind-converted
   (mapv (fn [param] [param (ffi-string-arg param)]) (:string-params cx))
   (ffi-bind-converted
    tail-bindings
    (let [kept-call (ffi-kept-call call (into (:string-params cx) kept) (:capture cx))]
      (if (:capture cx)
        (ffi-capture-result (:rettype cx) kept-call)
        (ffi-c->jolt (:rettype cx) kept-call))))))

;; An arm for a tail of K values. Every marshalled tail value is kept live, since
;; which one is a string is only known at the call.
(defn- ffi-varargs-arm [cx k]
  (let [ts (mapv (fn [i] (str (:tail-name cx) "_" (inc i))) (range k))
        cs (mapv (fn [t] (str t "_c")) ts)]
    (str "((" (str/join " " (concat (:params cx) ts)) ") "
         (ffi-varargs-arm-body
          cx
          (mapv (fn [t c] [c (str "(jolt-ffi-varargs-arg " t ")")]) ts cs)
          (str "((jolt-ffi-varargs-proc" k " " (:cache-name cx)
               (when (seq ts) (str " " (str/join " " ts))) ")"
               (:fixed-args cx)
               (str/join "" (map (fn [c] (str " " c)) cs))
               ")")
          cs)
         ")")))

;; The arm for a tail longer than three.
(defn- ffi-varargs-rest-arm [cx]
  (let [tail-name (:tail-name cx)
        tail-c (str tail-name "_c")]
    (str "((" (str/join " " (:params cx)) " . " tail-name ") "
         (ffi-varargs-arm-body
          cx
          [[tail-c (str "(jolt-ffi-varargs-tail " tail-name ")")]]
          (str "(apply (jolt-ffi-varargs-procedure " (:cache-name cx) " " tail-name ")"
               (:fixed-args cx) " " tail-c ")")
          [tail-c])
         ")")))

(defn- emit-ffi-bare-varargs-fn [node vi]
  (let [cx (ffi-varargs-context node vi)
        cache (str "(jolt-ffi-varargs-cache " (chez-str-lit (:csym node))
                   " (quote (" (str/join " " (map ffi-wire-type->chez (:fixed cx))) ")) "
                   "(quote " (ffi-wire-type->chez (:rettype cx)) ") " (count (:fixed cx)) " "
                   (if (:capture cx) "#t" "#f") ")")]
    (str "(let ((" (:cache-name cx) " " cache ")) "
         "(case-lambda " (str/join " " (map (fn [k] (ffi-varargs-arm cx k)) (range 4)))
         " " (ffi-varargs-rest-arm cx) "))")))

;; A "varargs" marker in the argtype vector declares the binding variadic and
;; marks the FIXED/VARIADIC boundary: types before it are the named parameters,
;; types after it are the concrete variadic arguments this binding always passes.
;; The call is emitted with Chez's (__varargs_after n) convention (n = the
;; fixed-arg count = the marker's index), so the variadic arguments travel where
;; the callee's va_list reads them — Apple arm64 passes variadic args on the
;; stack, and a fixed-arity binding silently corrupts them (fcntl, ioctl, open).
;;
;; :& is babashka.ffi's spelling of the same marker and means the same thing
;; here, so a signature written for either FFI declares the same call.
(defn- ffi-varargs-index [argtypes]
  (first (keep-indexed (fn [i type] (when (or (= type "varargs") (= type "&")) i))
                       argtypes)))

;; Every shape emit-ffi-fn cannot compile, refused with a message that names the
;; option and the position rather than surfacing Chez's own error from inside the
;; foreign-procedure macro.
(defn- check-ffi-signature! [node vi]
  (let [at (:argtypes node)
        marker (when vi (str ":" (nth at vi)))
        bare? (and vi (= vi (dec (count at))))]
    ;; C requires a named parameter before the ellipsis.
    (when (and vi (zero? vi))
      (throw (ex-info (str "jolt.ffi: " marker " needs at least one fixed argtype before it")
                      {:argtypes at})))
    ;; A bare tail is compiled per call shape into a cache keyed by the binding's
    ;; C symbol; a function-pointer binding has no symbol, and its address can
    ;; change from call to call, so it declares its tail.
    (when (and bare? (:pointer-call node))
      (throw (ex-info (str "jolt.ffi/pointer-fn: a bare " marker " is not supported through a"
                           " function pointer — declare the variadic tail after the marker")
                      {:argtypes at})))
    (when (and bare? (some ffi-by-value? (subvec at 0 vi)))
      (throw (ex-info (str "jolt.ffi: a fixed by-value aggregate cannot combine with a bare "
                           marker " — the tail is compiled at the call, and an aggregate"
                           " argument needs an ftype the binding declared. Declare the tail"
                           " after the marker.")
                      {:argtypes at})))
    ;; __collect_safe cannot combine with a varargs convention.
    (when (and vi (:blocking node))
      (throw (ex-info (str "jolt.ffi: " marker " cannot combine with :blocking")
                      {:argtypes at})))
    ;; Chez refuses a string ARGUMENT on a __collect_safe procedure: the string
    ;; is marshalled into collector-owned memory whose address C holds for the
    ;; whole call, and a DEACTIVATED thread is exactly the one that cannot keep
    ;; the collector off it. Its own message ("string argument not allowed with
    ;; __collect_safe procedure") arrives from inside the macro, with a chi-*
    ;; expander trace and no mention of the option that caused it — and
    ;; :blocking is the first thing one reaches for after a callback stalls
    ;; behind a call that pinned the collector (issue #973), so name the
    ;; argument and what to pass instead. A string RESULT is fine: it is built
    ;; after the thread is active again.
    (when-let [i (and (:blocking node)
                      (first (keep-indexed (fn [i type] (when (= "string" type) i)) at)))]
      (throw (ex-info (str "jolt.ffi: :blocking cannot combine with a :string argument"
                           " (argument " i " of "
                           (if (:pointer-call node)
                             "a function-pointer binding"
                             (str "\"" (:csym node) "\""))
                           ") — the collector may"
                           " move the string while the deactivated thread is inside C."
                           " Pass a :pointer instead: jolt.ffi/string->ptr, or an"
                           " arena-owned string, released once the call returns.")
                      {:argtypes at :argument i})))
    (when (and vi (ffi-by-value? (:rettype node)))
      (throw (ex-info (str "jolt.ffi: aggregate returns cannot combine with " marker)
                      {:argtypes at})))
    (when (and vi (some ffi-by-value? (subvec at (inc vi))))
      (throw (ex-info "jolt.ffi: aggregate variadic arguments are not supported"
                      {:argtypes at})))))

;; A by-value aggregate travels as the address of jolt-owned memory, viewed
;; through the ftype the binding declares for it.
(defn- ffi-aggregate-pointer [param type-name role]
  (str "(let ((address (jnum->exact " param "))) "
       "(if (= address 0) "
       "(throw-jvm 'NullPointerException "
       (chez-str-lit (str "jolt.ffi: null by-value " role " pointer")) ") "
       "(make-ftype-pointer " type-name " address)))"))

;; The expression that yields the binding's foreign procedure, resolved on first
;; call and cached in the binding's `p`.
;;
;; Resolution order is the same for every binding, variadic or not: a declared
;; :jolt/native's own dlopen handle first, the process-global table second. A
;; scalar-varargs binding used to skip the scoped branch, which meant a variadic
;; symbol in a library loaded with load-library could not be bound AT ALL --
;; RTLD_LOCAL keeps it out of the global table, so the name found nothing and the
;; call raised "no entry". curl_easy_setopt is that case. The address+convention
;; form this emits is the one the aggregate C witness already covers on each
;; target ABI.
(defn- ffi-named-procedure-expr [node vi signature]
  (let [csym (chez-str-lit (:csym node))
        capture (:capture-native-error node)
        blocking (:blocking node)
        conv (if vi (str " (__varargs_after " vi ")") "")
        capture-conv (cond
                       blocking "__collect_safe"
                       ;; The outer wrapper already adds one list. A compound
                       ;; convention needs one more so the adapter receives
                       ;; (__varargs_after n) as one datum rather than two
                       ;; flat convention arguments.
                       vi (str "(__varargs_after " vi ")")
                       :else "")
        by-name (if capture
                  (str "(jolt-ffi-native-error-procedure (" capture-conv ") "
                       csym signature ")")
                  (str "(" (if blocking
                              "sa-foreign-procedure-blocking "
                              "sa-foreign-procedure ")
                       conv " " csym signature ")"))
        scoped (str "(let ((a (jolt-ffi-dlsym-native " csym "))) "
                    "(and a "
                    (if capture
                      (str "(jolt-ffi-native-error-procedure (" capture-conv ") a"
                           signature ")")
                      (str "(foreign-procedure"
                           (when blocking " __collect_safe")
                           (when vi conv)
                           " a" signature ")"))
                    "))")]
    (str "(or p (begin (set! p (or " scoped " " by-name ")) p))")))

;; jolt.ffi/pointer-fn: the procedure is built against the address in the
;; binding's first argument, on every call. A pointer-held callback can differ
;; from one call to the next (each GhosttyClipboardRead carries its own reply),
;; so there is no `p` to cache it in. The signature is compiled once with the
;; binding; per call this is the address check and a closure over the address
;; (about 15ns more than a named call on an arm64 Mac). It uses the adapter
;; syntaxes a named binding does. The gambit target never reaches here
;; (emit-ffi-fn).
(defn- ffi-pointer-procedure-expr [node vi signature]
  (let [entry "(jolt-ffi-function-pointer function-pointer)"
        conv (if vi (str " (__varargs_after " vi ")") "")]
    (cond
      (:capture-native-error node)
        (str "(jolt-ffi-native-error-procedure ("
             (cond (:blocking node) "__collect_safe"
                   vi (str "(__varargs_after " vi ")")
                   :else "")
             ") " entry signature ")")
      (:blocking node) (str "(sa-foreign-procedure-blocking " entry signature ")")
      :else (str "(sa-foreign-procedure" conv " " entry signature ")"))))

(defn- ffi-procedure-expr [node vi signature]
  (if (:pointer-call node)
    (ffi-pointer-procedure-expr node vi signature)
    (ffi-named-procedure-expr node vi signature)))

;; A binding with a declared argument tail (or none): one foreign procedure,
;; wrapped in a lambda that marshals each argument and the result. By-value
;; aggregates get an ftype each, defined once around the lambda; an aggregate
;; RESULT is written into a caller-supplied destination passed ahead of the
;; arguments, and that destination is what the call returns.
(defn- ffi-aggregate-args
  "Index -> {:name :type} for each by-value aggregate argument, each with a fresh
  ftype name."
  [types]
  (->> types
       (map-indexed (fn [i type]
                      (when (ffi-by-value? type)
                        [i {:name (fresh-label "jolt_ffi_arg") :type (:type type)}])))
       (remove nil?)
       (into (sorted-map))))

;; The Chez signature: each argument's foreign type, an aggregate as a pointer to
;; its ftype, then the result's.
(defn- ffi-signature [types aggregates emitted-return]
  (let [emitted-types (map-indexed (fn [i type]
                                     (if-let [entry (get aggregates i)]
                                       (str "(& " (:name entry) ")")
                                       (ffi-wire-type->chez type)))
                                   types)]
    (str " (" (str/join " " emitted-types) ") " emitted-return)))

;; The define-ftype forms for the aggregates a binding passes or returns.
(defn- ffi-ftype-defs [aggregates return-name rettype]
  (concat
   (map (fn [entry]
          (str "(define-ftype " (:name entry) " "
               (emit-ffi-layout-ftype (:type entry)) ")"))
        (vals aggregates))
   (when return-name
     [(str "(define-ftype " return-name " "
           (emit-ffi-layout-ftype (:type rettype)) ")")])))

(defn- emit-ffi-fixed-fn [node vi]
  (let [at (:argtypes node)
        rettype (:rettype node)
        ret-aggregate? (ffi-by-value? rettype)
        types (if vi (vec (concat (subvec at 0 vi) (subvec at (inc vi)))) at)
        params (ffi-params (count types))
        return-param (when ret-aggregate? "destination")
        aggregates (ffi-aggregate-args types)
        return-name (when ret-aggregate? (fresh-label "jolt_ffi_return"))
        signature (ffi-signature types aggregates
                                 (if ret-aggregate?
                                   (str "(& " return-name ")")
                                   (ffi-wire-type->chez rettype)))
        string-params (vec (keep-indexed (fn [i param]
                                           (when (= "string" (nth types i)) param))
                                         params))
        native-args (vec (map-indexed
                          (fn [i param]
                            (if-let [entry (get aggregates i)]
                              (ffi-aggregate-pointer param (:name entry) "aggregate")
                              (if (= "string" (nth types i))
                                param
                                (ffi-jolt->c (nth types i) param))))
                          params))
        call-args (if ret-aggregate?
                    (into [(ffi-aggregate-pointer return-param return-name "return destination")]
                          native-args)
                    native-args)
        call (ffi-kept-call
              (str "(" (ffi-procedure-expr node vi signature)
                   (when (seq call-args) (str " " (str/join " " call-args))) ")")
              string-params
              (boolean (:capture-native-error node)))
        body (ffi-bind-converted
              (mapv (fn [param] [param (ffi-string-arg param)]) string-params)
              (cond
                (:capture-native-error node) (ffi-capture-result rettype call)
                ret-aggregate? (str "(begin " call " " return-param ")")
                :else (ffi-c->jolt rettype call)))
        wrapper-params (if return-param (cons return-param params) params)
        ;; A function-pointer binding takes the pointer first, ahead of an
        ;; aggregate result's destination, and caches no procedure.
        binding (if (:pointer-call node)
                  (str "(lambda (" (str/join " " (cons "function-pointer" wrapper-params)) ") " body ")")
                  (str "(let ((p #f)) (lambda (" (str/join " " wrapper-params) ") " body "))"))
        ftypes (ffi-ftype-defs aggregates return-name rettype)]
    (if (seq ftypes)
      (str "(let () " (str/join " " ftypes) " " binding ")")
      binding)))

;; jolt.ffi/__fn -> the binding's lambda. The one half of the babashka.ffi varargs
;; convention a declared tail cannot express is the BARE marker, [:string :int :&],
;; where each call infers its own tail from the values, since a
;; foreign-procedure's types are fixed when it is compiled; that shape gets a
;; per-binding cache of procedures instead (emit-ffi-bare-varargs-fn). Only the
;; non-blocking path takes a varargs marker: __collect_safe cannot combine with a
;; varargs convention.
(defn- emit-ffi-fn [node]
  (let [at (:argtypes node)
        vi (ffi-varargs-index at)]
    (check-ffi-signature! node vi)
    (cond
      ;; gambit has no ffi tier, and its eval sees none of the sa-foreign-*
      ;; syntaxes, so a pointer call there would die on an unbound global. The
      ;; binding still defines; calling it raises in words that say why.
      (and (:pointer-call node) (= :gambit (target)))
        (str "(lambda args (throw-jvm 'UnsupportedOperationException "
             (chez-str-lit "jolt.ffi/pointer-fn: ffi is unsupported on the gambit target")
             "))")
      (and vi (= vi (dec (count at)))) (emit-ffi-bare-varargs-fn node vi)
      :else (emit-ffi-fixed-fn node vi))))

(defn- ffi-callable-wrapper
  "The lambda that converts a callback's arguments and result around FN-NODE."
  [emit fn-node argtypes rettype aggregates ret-aggregate?]
  ;; The fn is bound to a fresh name rather than inlined into the lambda
  ;; body so it is evaluated once, at callable-construction time, not on
  ;; every call C makes through the entry point.
  (let [fname (fresh-label "jolt_ffi_cb")
        params (ffi-params (count argtypes))
        args (vec (map-indexed
                   (fn [i param]
                     (if (get aggregates i)
                       (str "(ftype-pointer-address " param ")")
                       (ffi-c->jolt (nth argtypes i) param)))
                   params))
        args (if ret-aggregate?
               (into ["(ftype-pointer-address destination)"] args)
               args)
        invoke (str "(" fname (when (seq args) (str " " (str/join " " args))) ")")]
    (str "(let ((" fname " " (emit fn-node) ")) "
         "(lambda (" (str/join " " (if ret-aggregate? (cons "destination" params) params)) ") "
         (if ret-aggregate? invoke (ffi-jolt->c rettype invoke))
         "))")))

(defn- ffi-collect-safe-entry
  "TARGET wrapped so each call C makes counts itself in and out."
  [target arity]
  (let [fname (fresh-label "jolt_ffi_cs")
        params (mapv (fn [i] (str "c" i)) (range arity))]
    (str "(let* ((" fname " " target ") "
         "(jolt-ffi-collect-safe-entry "
         "(lambda (" (str/join " " params) ") "
         "(jolt-ffi-callback-enter!) "
         "(let ((r (" fname (when (seq params) (str " " (str/join " " params))) "))) "
         "(jolt-ffi-callback-exit!) r)))) "
         "jolt-ffi-collect-safe-entry)")))

;; jolt.ffi/__ccallable -> a Chez foreign-callable wrapping the emitted jolt fn,
;; locked + registered (jolt-ffi-register-callable!, host/chez/java/ffi.ss) so the
;; collector neither moves nor reclaims it while C may still call through it. The
;; expression evaluates to the entry-point address — a jolt pointer the caller
;; hands to C. :collect-safe emits the convention that reactivates the thread on
;; entry, for a callback arriving on an inactive thread (see jolt/ffi.clj).
;;
;; A :string position on a callback needs the same NULL translation a foreign-fn
;; gets, with the two directions swapped: C is the CALLER here, so a :string
;; argument converts c->jolt (a null char* arrived as #f, which is jolt false,
;; not nil) and a :string result converts jolt->c (returning nil raised "invalid
;; return value" instead of handing C a null char*). Callbacks are where a C API
;; hands back an optional string — a null path, name or error is ordinary — so
;; the callback could not model the argument at all, and could not decline to
;; answer one.
;;
;; A by-value aggregate is the cfn shape with the roles swapped. Its argument is
;; an (& ftype) position, so Chez hands the procedure an ftype-pointer to the
;; bytes C passed, and the jolt fn receives that pointer's address: memory C
;; owns, valid until the callback returns. An aggregate RESULT is (& ftype) too,
;; where Chez passes the destination to fill ahead of the other arguments and
;; ignores the procedure's value, so the jolt fn receives the destination's
;; address first, writes the struct there, and what it returns is dropped.
;;
;; The wrapper lambda is emitted only when the signature has a :string, :bool,
;; :float or by-value position or a :double result; every other callable reaches
;; sa-foreign-callable exactly as before. EMIT lowers the wrapped fn node (the
;; back end's own emit: this namespace sits below it).
(defn- emit-ffi-callable [emit node]
  ;; The mirror of the :blocking/:string rule in emit-ffi-fn, with the direction
  ;; swapped: on a __collect_safe CALLABLE it is the string RESULT Chez refuses,
  ;; because the callable hands C that string's address as it deactivates the
  ;; thread on the way out. Arguments are fine — C owns those bytes. Same reason
  ;; for saying it here: Chez's message names neither :collect-safe nor the
  ;; position, and arrives under an expander trace.
  (when (and (:collect-safe node) (= "string" (:rettype node)))
    (throw (ex-info (str "jolt.ffi: a :collect-safe callback cannot return :string —"
                         " the collector may move it while C holds the pointer."
                         " Return a :pointer instead: jolt.ffi/string->ptr, or an"
                         " arena-owned string whose lifetime C's use fits inside.")
                    {:rettype (:rettype node) :argtypes (:argtypes node)})))
  (let [argtypes (:argtypes node)
        rettype (:rettype node)
        converted? #{"string" "bool"}
        aggregates (ffi-aggregate-args argtypes)
        ret-aggregate? (ffi-by-value? rettype)
        return-name (when ret-aggregate? (fresh-label "jolt_ffi_return"))
        ;; A float or double RESULT converts too: the fn may answer (float x), a
        ;; boxed Float. A :float argument is boxed into one, as the JVM hands a
        ;; C float to Clojure; a :double argument is already a double.
        converted-position? (or (converted? rettype) (some converted? argtypes)
                                (#{"float" "double"} rettype)
                                (some #{"float"} argtypes)
                                (seq aggregates) ret-aggregate?)
        ;; The procedure's parameters, one per Chez argument: an aggregate
        ;; result's destination comes first.
        arity (+ (count argtypes) (if ret-aggregate? 1 0))
        target
        (if-not converted-position?
          (emit (:fn node))
          (ffi-callable-wrapper emit (:fn node) argtypes rettype aggregates ret-aggregate?))
        ;; A :collect-safe callable counts itself in and out (java/ffi.ss
        ;; jolt-ffi-callback-enter!/exit!, a CAS each) so a collection stalled
        ;; by a non-:blocking outbound call can report that a callback is among
        ;; the threads waiting for it (rt.ss jolt-report-gc-stall, issue #1046).
        ;; Bound once, at callable construction; the count is per call, and
        ;; only for this convention — a callback on the calling thread pays
        ;; nothing. The body returns to C by returning (no continuation crosses
        ;; the foreign frame), so the exit always runs.
        ;;
        ;; The entry lambda is bound under one fixed name so its code object
        ;; carries it: a backtrace or a stack sample taken on the library's
        ;; thread then reads jolt-ffi-collect-safe-entry where it would read an
        ;; anonymous frame.
        target (if (:collect-safe node) (ffi-collect-safe-entry target arity) target)
        register (str "(jolt-ffi-register-callable! ("
                      (if (:collect-safe node) "sa-foreign-callable-collect-safe " "sa-foreign-callable ")
                      target
                      (ffi-signature argtypes aggregates
                                     (if ret-aggregate?
                                       (str "(& " return-name ")")
                                       (ffi-type->chez rettype)))
                      "))")
        ftypes (ffi-ftype-defs aggregates return-name rettype)]
    (if (seq ftypes)
      (str "(let () " (str/join " " ftypes) " " register ")")
      register)))

;; The three jolt.ffi IR ops. EMIT lowers a callable's wrapped fn.
;; --- native regions (stdlib/jolt/native) ------------------------------------
;; jolt.native/__region -> a call to the region's C entry. The entry is resolved
;; once, when the enclosing top-level form loads (hoist-load-time), which also
;; registers the C source for jolt build: linked into this process in a jolt
;; build binary, else compiled by the host's JIT (MIR) in the REPL, under jolt
;; run, and in the build process itself. With neither (gambit, or no JIT) the
;; call raises UnsupportedOperationException. Each argument goes through the
;; host's check for its kind first. A ^doubles argument crosses as its flvector
;; (scheme-object) and C reads it in place, locked (pinned) or with the thread
;; kept active (^:hold-gc) so no collection moves it. C reports a failure in its
;; per-thread status (code, two longs, a double, and an owned result's length),
;; and the raise fn turns it into the JVM's exception.
(def ^:private native-arg-chez
  {"doubles" "scheme-object" "longs" "scheme-object" "bytes" "scheme-object" "long" "integer-64"
   "double" "double" "bool" "boolean"})
(def ^:private native-result-chez
  {"doubles" "uptr" "longs" "uptr" "unit" "int" "long" "integer-64" "double" "double"
   "bool" "boolean"})
(def ^:private native-arg-check
  {"doubles" "jolt-native-arg-doubles" "longs" "jolt-native-arg-longs" "bytes" "jolt-native-arg-bytes"
   "long" "jolt-native-arg-long" "double" "jolt-native-arg-double" "bool" "jolt-native-arg-bool"})

(defn- native-entry-expr
  ([sym argtypes ret] (native-entry-expr sym argtypes ret false))
  ([sym argtypes ret collect-safe?]
   (let [a (fresh-label "jn_entry")]
     (str "(let ((" a " (jolt-native-entry " (chez-str-lit sym) "))) "
          "(and " a " (" (if collect-safe? "sa-foreign-procedure-blocking " "sa-foreign-procedure ")
          a " (" (str/join " " argtypes) ") " ret ")))"))))

;; A region is PINNED unless marked ^:hold-gc, like GHC's safe foreign calls: a
;; pinned call locks each borrowed array and goes through __collect_safe, so other
;; threads keep collecting while C runs and the locked arrays stay put; interrupts
;; are off from the lock to the unlock so nothing can unwind between them (C
;; never throws or calls back). A ^:hold-gc call is a plain foreign call: the
;; thread stays active, which is what keeps the arrays from moving, and every
;; other thread's collection waits for the region (Chez's stop-the-world needs
;; each active thread). It costs ~2.5ns against ~45ns, for short regions.
(defn- native-accessors
  "The region's entry and its helpers, each resolved once at load by
  hoist-load-time. :retry is an expression that resolves them all again and
  answers the entry, or #f: a site that loaded before the library defining a
  function its C calls (ffi/load-library, a :jolt/native) re-resolves on a
  call that finds no entry, and the JIT compiles the region again once the
  loaded-library set has changed. It only runs where the entry is #f, so a
  site that resolved pays one test for it."
  [node pinned?]
  (let [sym (:sym node)
        result (:result node)
        pool? (some? *load-time-pool*)
        retries (atom [])
        entry-of (fn [suffix args ret]
                   (let [e (native-entry-expr (str sym suffix) args ret)
                         nm (hoist-load-time e)]
                     (swap! retries conj [nm e])
                     nm))
        entry-e (native-entry-expr sym (mapv native-arg-chez (:kinds node))
                                   (native-result-chez result) pinned?)
        ;; first: it registers the source the JIT compiles the helpers' entries from
        entry (hoist-load-time
               (str "(begin (jolt-native-register! " (chez-str-lit sym) " " (chez-str-lit (:src node)) ") "
                    entry-e ")"))
        acc {:entry entry
             :status (entry-of "_status" [] "integer-64")
             :err-l (entry-of "_err_l" ["integer-64"] "integer-64")
             :err-d (entry-of "_err_d" [] "double")
             :copy-out (case result
                         "doubles" (entry-of "_copy_out" ["scheme-object" "uptr" "integer-64"] "void")
                         "longs" (entry-of "_copy_out" ["scheme-object" "uptr" "integer-64"] "integer-64")
                         nil)
             :elem (when (= result "longs") (entry-of "_elem" ["uptr" "integer-64"] "integer-64"))
             :free (when (contains? #{"doubles" "longs"} result) (entry-of "_free" ["uptr"] "void"))}]
    ;; with no load-time scope the entry expression runs at every call, which
    ;; retries by itself
    (assoc acc :retry
           (if pool?
             (let [e (fresh-label "jn_re")]
               (str "(let ((" e " " entry-e ")) (when " e " (set! " entry " " e ") "
                    (apply str (map (fn [[nm x]] (str "(set! " nm " " x ") ")) @retries))
                    ") " e ")"))
             "#f"))))

(defn- native-result-value
  "The jolt value of a successful call's result R, an owned array of length N."
  [result r n {:keys [copy-out elem free]}]
  (case result
    "doubles" (str "(jolt-native-wrap-doubles " n " " r " " copy-out " " free ")")
    "longs" (str "(jolt-native-wrap-longs " n " " r " " copy-out " " elem " " free ")")
    "unit" "jolt-nil"
    r))

(defn- native-call-expr
  "The call and the reads of its status, with interrupts off from before the
  call until every status field is read: the status is per OS thread, so a
  fiber switched in on this carrier could run another region and overwrite it.
  Pinned, the borrowed BACKINGS are locked around the call too. An owned array
  result is taken, copied into a jolt array and its buffer freed, before
  interrupts are back on, so no asynchronous throw can land while only a C
  pointer holds it; its wrap frees the buffer itself if it fails. Answers a
  `(values v code info)`: v is the jolt result on success, info #(a b d) for
  the raise."
  [p c-args backings pinned? result acc]
  (let [{:keys [status err-l err-d]} acc
        array-result? (contains? #{"doubles" "longs"} result)
        call (str "(" p (apply str (map #(str " " %) c-args)) ")")
        each (fn [f] (apply str (map #(str "(" f " " % ") ") backings)))
        r (fresh-label "jn_r") code (fresh-label "jn_code") info (fresh-label "jn_info")
        v (fresh-label "jn_v") e (fresh-label "jn_e")]
    (str "(begin (disable-interrupts) " (when pinned? (each "sa-lock-object"))
         "(let* ((" r " " call ") (" code " (" status ")) "
         "(" info " (if (fx= 0 " code ") "
         (if array-result? (str "(" err-l " 2)") "#f") " "
         "(vector (" err-l " 0) (" err-l " 1) (" err-d "))))) "
         (when pinned? (each "sa-unlock-object"))
         (if array-result?
           (str "(let ((" v " (if (fx= 0 " code ") "
                "(guard (" e " (#t (enable-interrupts) (raise " e "))) "
                (native-result-value result r info acc) ") " r "))) "
                "(enable-interrupts) (values " v " " code " " info "))))")
           (str "(enable-interrupts) "
                "(values " (native-result-value result r info acc) " " code " " info ")))")))))

(defn- emit-native-region [emit node]
  (let [kinds (:kinds node)
        args (mapv emit (:args node))
        sym (chez-str-lit (:sym node))]
    (if (= :gambit (target))
      ;; no ffi tier on gambit, so no C to run the region as
      (str "(begin " (apply str (map #(str % " ") args))
           "(throw-jvm 'UnsupportedOperationException "
           (chez-str-lit (str "native region " (:sym node) ": native regions are unsupported on the gambit target"))
           "))")
      (let [pinned? (not= "hold-gc" (:mode node))
            acc (native-accessors node pinned?)
            p (fresh-label "jn_p")
            r (fresh-label "jn_r")
            code (fresh-label "jn_code")
            info (fresh-label "jn_info")
            ;; an array's check answers the backing it tested, which C reads
            as (mapv (fn [_] (fresh-label "jn_a")) kinds)
            backings (vec (keep (fn [[a k]] (when (contains? #{"doubles" "longs" "bytes"} k) a))
                                (map vector as kinds)))]
        (str "(let ((" p " " (:entry acc) ")"
             (apply str (map (fn [a k v] (str " (" a " (" (native-arg-check k) " " v "))")) as kinds args))
             ") (let ((" p " (or " p " " (:retry acc) "))) (if " p " "
             "(let-values (((" r " " code " " info ") "
             (native-call-expr p as backings (and pinned? (seq backings)) (:result node) acc)
             ")) "
             "(if (fx= 0 " code ") " r " "
             "(jolt-invoke " (emit (:raise node)) " " code " (vector-ref " info " 0) (vector-ref " info " 1) (vector-ref " info " 2)))) "
             "(jolt-native-unavailable " sym "))))")))))

(defn emit-ffi-node [emit node]
  (case (:op node)
    :ffi-layout (emit-ffi-layout node)
    :ffi-fn (emit-ffi-fn node)
    :native-region (emit-native-region emit node)
    :ffi-callable
    (if (and (= :gambit (target))
             (or (ffi-by-value? (:rettype node)) (some ffi-by-value? (:argtypes node))))
      ;; gambit has no ffi tier, and its eval knows no define-ftype, so a
      ;; by-value callable there would die on an unbound name rather than on
      ;; the target's own "unsupported" error. Raise when it is made, in words
      ;; that name the form, as a scalar callable does there.
      (str "(throw-jvm 'UnsupportedOperationException "
           (chez-str-lit "jolt.ffi/foreign-callable: ffi is unsupported on the gambit target")
           ")")
      (emit-ffi-callable emit node))))
