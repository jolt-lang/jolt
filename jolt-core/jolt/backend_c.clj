(ns jolt.backend-c
  "The third backend: emits C from the host-neutral IR, for the jolt-emb
  toolchain targets — Arduino (AVR), ESP32, Raspberry Pi. Consumes the same IR
  as jolt.backend-scheme; the output links against emb/runtime (jolt_emb.h/.c).

  M1 subset — anything else throws at emit time, naming the op. M1 deviations:
  no GC (malloc-only runtime), / yields double (no rationals), & rest params
  bind to a vector, no exceptions (je_fail halts)."
  (:require [clojure.string :as str]))

(declare emit-expr)

(defn- mangle [s] (str/replace (str s) #"[^A-Za-z0-9_]" "_"))

(defn- fresh [st p] (str p (:n (swap! st update :n inc))))

(defn- reg-global [st ns name]
  (let [k [ns name]
        slot (get-in @st [:globals k])]
    (or slot
        (let [s (str "g" (:n (swap! st update :n inc)) "_" (mangle (str (or ns "?") "_" name)))]
          (swap! st assoc-in [:globals k] s)
          s))))

(defn- let-body [n]
  (concat (mapcat identity (:bindings n)) (list (:body n))))

(defn- child-nodes [n]
  (remove nil?
          (case (:op n)
            :if (list (:test n) (:then n) (:else n))
            :do (concat (:statements n) (list (:ret n)))
            :invoke (cons (:fn n) (:args n))
            :def (list (:init n))
            :let (let-body n)
            :loop (let-body n)
            :recur (:args n)
            :fn (mapv :body (:arities n))
            :vector (:items n)
            :set (:items n)
            :map (mapcat identity (:pairs n))
            :throw (list (:expr n))
            :coerce (list (:expr n))
            :load-time-value (list (:expr n))
            :let-values (list (:init n) (:body n))
            :set-var (list (:val n))
            :set-field (list (:obj n) (:val n))
            :host-call (cons (:target n) (:args n))
            :host-new (:args n)
            :defmacro (list (:fn n))
            :ffi-callable (list (:fn n))
            :inline-guard (list (:fn n))
            :proto-guard (list (:fn n) (:recv n))
            :native-region (concat (:args n) (list (:raise n)))
            '())))

(defn- walk [n f]
  (f n)
  (run! #(walk % f) (child-nodes n)))

(defn- collect-used-locals [body]
  (let [names (atom #{})]
    (walk body #(when (= :local (:op %)) (swap! names conj (:name %))))
    @names))

(defn- collect-bound-inside [body]
  (let [names (atom #{})]
    (walk body
          (fn [n]
            (let [op (:op n)]
              (when (#{:let :loop} op)
                (doseq [[nm _] (:bindings n)] (swap! names conj nm)))
              (when (= :fn op)
                (doseq [a (:arities n)]
                  (doseq [p (:params a)] (swap! names conj p))
                  (when-let [r (:rest a)] (swap! names conj r)))))))
    @names))

(defn- c-escape [^String s]
  (-> s
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\n" "\\n")
      (str/replace "\t" "\\t")
      (str/replace "\r" "\\r")))

(defn- double-text [v]
  (let [t (str v)]
    (cond
      (re-matches #"[-+]?[0-9]+\.?[0-9]*([eE][-+]?[0-9]+)?" t) t
      (= t "##NaN") "(0.0 / 0.0)"
      (= t "##Inf") "(1.0 / 0.0)"
      (= t "##-Inf") "(-1.0 / 0.0)"
      :else t)))

(defn- const-expr [v]
  (cond
    (nil? v) "JE_NILV"
    (true? v) "JE_TRUEV"
    (false? v) "JE_FALSEV"
    (int? v) (str "je_int(" v "LL)")
    (double? v) (str "je_double(" (double-text v) ")")
    (string? v) (str "je_string(\"" (c-escape v) "\", " (count v) ")")
    (keyword? v) (str "je_intern(\"" (c-escape (name v)) "\", JE_KEYWORD)")
    (symbol? v) (str "je_intern(\"" (c-escape (str v)) "\", JE_SYMBOL)")
    (char? v) (str "je_char('" (c-escape (str v)) "')")
    :else (throw (ex-info (str "jolt.backend-c: unsupported constant " (pr-str v)) {:op :const}))))

(defn- fold-binop [op args target]
  (let [head (first args)]
    (cond
      (nil? head) (str target " = je_int(" (if (= op "je_add") "0" "1") ");")
      (= 1 (count args)) (str target " = " head ";")
      :else (str target " = " head ";\n    "
                 (str/join "\n    "
                           (map (fn [a] (str target " = " op "(" target ", " a ");"))
                                (rest args)))))))

(defn- p-println [st a t]
  (if (empty? a) "je_out_char('\\n');"
      (str t " = " (first a) ";\n    je_print(" t ", false, true);")))

(defn- p-print [st a t]
  (if (empty? a) ""
      (str t " = " (first a) ";\n    je_print(" t ", false, false);")))

(defn- p-str [st a t]
  (case (count a)
    0 (str t " = je_string(\"\", 0);")
    1 (str t " = je_str(" (first a) ");")
    (str t " = je_strn((je_val[]){" (str/join ", " a) "}, " (count a) ");")))

(defn- p-nth [st a t]
  (str t " = je_nth(" (first a) ", " (second a) ", "
       (if (= 3 (count a)) (nth a 2) "JE_NILV") ", "
       (if (= 3 (count a)) "true" "false") ");"))

(defn- p-get [st a t]
  (str t " = je_get(" (first a) ", " (second a) ", "
       (if (= 3 (count a)) (nth a 2) "JE_NILV") ", "
       (if (= 3 (count a)) "true" "false") ");"))

(defn- p-bin [a1 a2 t] (fn [st a _] (str _ " = je_bool(je_num_cmp(" a1 ", " a2 ", " a1 ", " a2 "));")))

(def prims
  {"+"   [0 nil (fn [st a t] (fold-binop "je_add" a t))]
   "-"   [1 2   (fn [st a t] (if (= 1 (count a)) (str t " = je_neg(" (first a) ");")
                                 (str t " = je_sub(" (first a) ", " (second a) ");")))]
   "*"   [0 nil (fn [st a t] (fold-binop "je_mul" a t))]
   "/"   [2 2   (fn [st a t] (str t " = je_div(" (first a) ", " (second a) ");"))]
   "quot" [2 2  (fn [st a t] (str t " = je_quot(" (first a) ", " (second a) ");"))]
   "rem" [2 2   (fn [st a t] (str t " = je_rem(" (first a) ", " (second a) ");"))]
   "<"   [2 2   (fn [st a t] (str t " = je_bool(je_num_cmp(" (first a) ", " (second a) ", 0));"))]
   "<="  [2 2   (fn [st a t] (str t " = je_bool(je_num_cmp(" (first a) ", " (second a) ", 1));"))]
   ">"   [2 2   (fn [st a t] (str t " = je_bool(je_num_cmp(" (first a) ", " (second a) ", 2));"))]
   ">="  [2 2   (fn [st a t] (str t " = je_bool(je_num_cmp(" (first a) ", " (second a) ", 3));"))]
   "="   [2 2   (fn [st a t] (str t " = je_eq(" (first a) ", " (second a) ");"))]
   "not" [1 1   (fn [st a t] (str t " = je_not(" (first a) ");"))]
   "println" [0 1 p-println]
   "print" [0 1 p-print]
   "prn" [1 1   (fn [st a t] (str t " = " (first a) ";\n    je_print(" t ", true, true);"))]
   "pr"  [1 1   (fn [st a t] (str t " = " (first a) ";\n    je_print(" t ", true, false);"))]
   "str" [0 nil p-str]
   "count" [1 1 (fn [st a t] (str t " = je_int(je_count(" (first a) "));"))]
   "nth" [2 3   p-nth]
   "get" [2 3   p-get]
   "assoc" [3 3 (fn [st a t] (str t " = je_assoc(" (first a) ", " (second a) ", " (nth a 2) ");"))]
   "vec" [1 1   (fn [st a t] (str t " = je_vec_of(" (first a) ");"))]
   "double" [1 1 (fn [st a t] (str t " = je_to_double(" (first a) ");"))]
   "long" [1 1  (fn [st a t] (str t " = je_to_long(" (first a) ");"))]
   "int"  [1 1  (fn [st a t] (str t " = je_to_long(" (first a) ");"))]
   "inc" [1 1   (fn [st a t] (str t " = je_add(" (first a) ", je_int(1));"))]
   "dec" [1 1   (fn [st a t] (str t " = je_sub(" (first a) ", je_int(1));"))]
   "zero?" [1 1 (fn [st a t] (str t " = je_eq(" (first a) ", je_int(0));"))]
   "nil?" [1 1  (fn [st a t] (str t " = je_bool((" (first a) ".kind == JE_NIL);"))]
   "some?" [1 1 (fn [st a t] (str t " = je_bool((" (first a) ".kind != JE_NIL);"))]
   ;; memory-mapped I/O: raw 32-bit register access for embedded targets
   ;; (ESP32 GPIO blink etc. — see emb/PROJECTS.md). Implemented in
   ;; emb/runtime/jolt_emb.c; on the host target they are ordinary pointers.
   "mmio-read"  [1 1 (fn [st a t] (str t " = je_mmio_read(" (first a) ");"))]
   "mmio-write" [2 2 (fn [st a t] (str t " = je_mmio_write(" (first a) ", " (second a) ");"))]
   ;; bitwise ops: jolt.core defines bit-and/bit-or/bit-xor/bit-not as wrappers
   ;; over __bit-* host specials; on this backend they lower inline to the C
   ;; runtime (emb/runtime/jolt_emb.c), 64-bit long-tower semantics. Register
   ;; fiddling (GPIO/LEDC/TIMG/EMAC descriptors) needs them.
   "bit-and"  [0 nil (fn [st a t] (fold-binop "je_bit_and" a t))]
   "bit-or"   [0 nil (fn [st a t] (fold-binop "je_bit_or" a t))]
   "bit-xor"  [0 nil (fn [st a t] (fold-binop "je_bit_xor" a t))]
   "bit-not"  [1 1  (fn [st a t] (str t " = je_bit_not(" (first a) ");"))]
   "bit-shift-left"  [2 2 (fn [st a t] (str t " = je_bit_shift_left(" (first a) ", " (second a) ");"))]
   "bit-shift-right" [2 2 (fn [st a t] (str t " = je_bit_shift_right(" (first a) ", " (second a) ");"))]})

;; ---- jolt.ffi foreign-function lowering (embedded M1 subset) --------------
;; A :ffi-fn node (from jolt.ffi/__cfn — what the jolt.ffi/foreign-fn macro
;; expands to) becomes a generated dispatcher closure: the same
;; je_val (*)(je_val*, je_val*, int64_t) shape every jolt closure has, so
;; (def f (jolt.ffi/__cfn "c_sym" [...] :ret)) registers like any other def
;; and calls route through je_call like any closure call. The symbol names
;; plain C/C++ (a shim over a vendored library — see emb/demo/libraries/);
;; it never sees je_val: conversions happen here, per the signature the
;; analyzer validated.
;;
;; Type keyword -> C type contract (what the shim must declare):
;;   :bool->bool :int8/:uint8/:byte->int8_t/uint8_t :int16/:ushort/:uint16
;;   :int/:uint->int32_t/uint32_t :int32/:uint32 :int64/:uint64/:long/:ulong
;;   ->int64_t/uint64_t :size_t :double :float :pointer/:void*->void*
;;   :void (return only). je_val conversion: numeric kinds through the
;;   kind-checked je_as_long/je_as_double, :bool through je_truthy, pointers
;;   through the long tower as uintptr_t. By-value aggregates and
;;   :pointer-call (no csym) are not on the embedded backend yet — they throw
;;   at emit time naming the gap.

(defn- ffi-bad-type [t what]
  (throw (ex-info (str "jolt.backend-c: unsupported ffi " what " type " (pr-str t)) {:ffi t})))

(def ^:private ffi-int-types
  #{"int8" "uint8" "byte" "int16" "ushort" "uint16" "int" "uint"
    "int32" "uint32" "long" "ulong" "int64" "uint64" "size_t"})

(defn- ffi-c-type [t]
  (when-not (string? t) (ffi-bad-type t "by-value aggregate"))
  (case t
    "bool" "bool"
    "int8" "int8_t" "uint8" "uint8_t" "byte" "uint8_t"
    "int16" "int16_t" "ushort" "uint16_t" "uint16" "uint16_t"
    "int" "int32_t" "uint" "uint32_t"
    "int32" "int32_t" "uint32" "uint32_t"
    "long" "int64_t" "ulong" "uint64_t"
    "int64" "int64_t" "uint64" "uint64_t"
    "size_t" "size_t"
    "double" "double" "float" "float"
    "pointer" "void*" "void*" "void*"
    (ffi-bad-type t "argument/return")))

(defn- ffi-arg-conv [t slot]
  (let [arg (str "args[" slot "]")]
    (cond
      (= t "bool") (str "je_truthy(" arg ")")
      (ffi-int-types t) (str "(" (ffi-c-type t) ")je_as_long(" arg ")")
      (#{"double" "float"} t) (str "(" (ffi-c-type t) ")je_as_double(" arg ")")
      (#{"pointer" "void*"} t) (str "(void*)(uintptr_t)je_as_long(" arg ")")
      :else (ffi-bad-type t "argument"))))

(defn- ffi-ret-emit [t call]
  (cond
    (= t "void") (str call ";\n    return JE_NILV;")
    (= t "bool") (str "return je_bool(" call ");")
    (#{"double" "float"} t) (str "return je_double((double)(" call "));")
    (ffi-int-types t) (str "return je_int((int64_t)(" call "));")
    (#{"pointer" "void*"} t) (str "return je_int((int64_t)(uintptr_t)(" call "));")
    :else (ffi-bad-type t "return")))

(defn- prep-ffi-fn [st node]
  (when-not (string? (:csym node))
    (throw (ex-info "jolt.backend-c: ffi function-pointer calls (:pointer-call) are not supported on the embedded backend yet" {})))
  (let [fid (fresh st "ffi")
        argtypes (:argtypes node)
        n (count argtypes)
        call (str (:csym node) "(" (str/join ", " (mapv ffi-arg-conv argtypes (range))) ")")
        body (str "static je_val " fid "(je_val *env, je_val *args, int64_t n) {\n"
                  "    (void)env;\n"
                  "    if (n != " n ") { je_fail(\"ffi arity mismatch in " fid "\"); return JE_NILV; }\n"
                  "    " (ffi-ret-emit (:rettype node) call) "\n}")]
    (swap! st update :fns conj body)
    (swap! st update :protos conj
           (str "static je_val " fid "(je_val *env, je_val *args, int64_t n);"))
    ;; extern prototype for the foreign symbol: the generated C stays
    ;; self-contained and the call is type-checked against the shim's
    ;; declaration at compile time.
    (swap! st update :protos conj
           (str "extern " (if (= "void" (:rettype node)) "void" (ffi-c-type (:rettype node)))
                " " (:csym node) "("
                (if (empty? argtypes) "void" (str/join ", " (map ffi-c-type argtypes))) ");"))
    {:disp fid}))

(defn- decl-target [st target]
  (if target ["" target]
      (let [t (fresh st "t")] [(str "je_val " t ";\n    ") t])))

(defn- leaf [st vexpr target]
  (if target [(str target " = " vexpr ";") nil]
      (let [t (fresh st "t")] [(str "je_val " t " = " vexpr ";") t])))

(defn- env-expr [items]
  (if (empty? items) "NULL"
      (str "(je_val[]){" (str/join ", " items) "}")))

(defn- arity-case [fid idx a]
  (let [k (count (:params a))]
    (if (:rest a)
      (str "if (n >= " k ") return " fid "_a" idx "(env, args, n);\n    ")
      (str "if (n == " k ") return " fid "_a" idx "(env, args, n);\n    "))))

(defn- prep-fn [st node ctx]
  (let [fid (fresh st "f")
        arities (:arities node)
        bodies (mapv :body arities)
        used (into #{} (mapcat collect-used-locals bodies))
        bound (into #{} (mapcat collect-bound-inside bodies))
        locals (:locals ctx)
        frees (sort (filter #(and (get locals %) (not (bound %))) used))
        env-items (mapv #(get locals %) frees)
        disp (str fid "_disp")]
    (doseq [[idx a] (map-indexed vector arities)]
      (let [fname (str fid "_a" idx)
            params (:params a)
            k (count params)
            rest-nm (:rest a)
            slot-map (into {} (map (fn [nm] [nm (fresh st "v")])
                                   (concat frees params (when rest-nm [rest-nm]))))
            bind-frees (->> frees
                            (map-indexed (fn [j nm]
                                           (str "je_val " (get slot-map nm) " = env[" j "]; /* " nm " */\n    ")))
                            (apply str))
            bind-params (->> params
                             (map-indexed (fn [i p]
                                            (str "je_val " (get slot-map p) " = args[" i "];\n    ")))
                             (apply str))
            bind-rest (when rest-nm
                        (str "je_val " (get slot-map rest-nm) " = je_rest(args, " k ", n);\n    "))
            ctx2 {:locals slot-map :loop nil}
            [bc rv] (emit-expr st (:body a) ctx2 nil)
            body-c (str "static je_val " fname "(je_val *env, je_val *args, int64_t n) {\n    "
                        bind-frees bind-params bind-rest bc "return " rv ";\n}")]
        (swap! st update :fns conj body-c)
        (swap! st update :protos conj
               (str "static je_val " fname "(je_val *env, je_val *args, int64_t n);"))))
    (let [cases (apply str (map-indexed (fn [idx a] (arity-case fid idx a)) arities))
          dc (str "static je_val " disp "(je_val *env, je_val *args, int64_t n) {\n    "
                  cases "je_fail(\"arity mismatch in " fid "\"); return JE_NILV;\n}")]
      (swap! st update :fns conj dc)
      (swap! st update :protos conj
             (str "static je_val " disp "(je_val *env, je_val *args, int64_t n);")))
    {:disp disp :env-items env-items}))

(defn- prim-key [head]
  "Resolve an invoke head's primitive name. Tolerates the reader-macro
  artifact where '- arrives as the symbol -' instead of -."
  (let [n (name (:name head))]
    (or (get prims n) (get prims (str/replace n "'" "")))))

(defn- emit-invoke [st node ctx target]
  (let [head (:fn node)
        args (:args node)
        [dc rt] (decl-target st target)
        arg-emits (mapv (fn [a] (emit-expr st a ctx nil)) args)
        arg-stmts (apply str (map first arg-emits))
        atemps (mapv second arg-emits)
        k (count args)
        args-arr (if (zero? k) "NULL" (str "(je_val[]){" (str/join ", " atemps) "}"))
        p (when (= :var (:op head)) (prim-key head))]
    (cond
      (= :fn (:op head))
      (let [{:keys [disp env-items]} (prep-fn st head ctx)]
        [(str dc arg-stmts rt " = " disp "(" (env-expr env-items) ", " args-arr ", " k ");")
         (if target nil rt)])
      p
      [(str dc arg-stmts ((nth p 2) st atemps rt)) (if target nil rt)]
      (= :var (:op head))
      (let [g (reg-global st (:ns head) (:name head))]
        [(str dc arg-stmts rt " = je_call(" g ", " args-arr ", " k ");") (if target nil rt)])
      :else
      (let [[hc hv] (emit-expr st head ctx nil)]
        [(str dc hc arg-stmts rt " = je_call(" hv ", " args-arr ", " k ");") (if target nil rt)]))))

(defn- emit-expr [st node ctx target]
  (let [op (:op node)]
    (cond
      (= op :const) (leaf st (const-expr (:val node)) target)
      (= op :local) (let [s (get (:locals ctx) (:name node))]
                      (if s
                        (leaf st s target)
                        ;; not a lexical local: the analyzer marks a named fn's
                        ;; recursive self-reference (and global def refs) as
                        ;; :local — resolve to the registered global.
                        (if-let [g (get-in @st [:defs (:name node)])]
                          (leaf st g target)
                          (throw (ex-info (str "jolt.backend-c: unbound local " (:name node)) {:op op})))))
      (= op :var) (leaf st (reg-global st (:ns node) (:name node)) target)
      (= op :if) (let [[dc rt] (decl-target st target)
                       [tc tt] (emit-expr st (:test node) ctx nil)
                       [cc _] (emit-expr st (:then node) ctx rt)
                       ec (if-let [e (:else node)] (first (emit-expr st e ctx rt)) (str rt " = JE_NILV;"))]
                   [(str dc tc "if (je_truthy(" tt ")) {\n      " cc "\n    } else {\n      " ec "\n    }")
                    (if target nil rt)])
      (= op :do) (let [[dc rt] (decl-target st target)
                       sc (mapv #(first (emit-expr st % ctx nil)) (:statements node))
                       rc (first (emit-expr st (:ret node) ctx rt))]
                   [(str dc (apply str sc) rc) (if target nil rt)])
      (= op :let) (let [[dc rt] (decl-target st target)
                        slots (mapv (fn [[nm init]] [(fresh st "v") nm init]) (:bindings node))
                        inits (mapv (fn [[s _ init]] (let [[c v] (emit-expr st init ctx nil)] (str c "je_val " s " = " v ";\n    "))) slots)
                        locals2 (merge (:locals ctx) (zipmap (map second slots) (map first slots)))
                        [bc _] (emit-expr st (:body node) (assoc ctx :locals locals2) rt)]
                    [(str dc "{\n    " (apply str inits) "\n    " bc "\n    }") (if target nil rt)])
      (= op :loop) (let [[dc rt] (decl-target st target)
                         slots (mapv (fn [[nm init]] [(fresh st "v") nm init]) (:bindings node))
                         inits (mapv (fn [[s _ init]] (let [[c v] (emit-expr st init ctx nil)] (str c "je_val " s " = " v ";\n    "))) slots)
                         label (fresh st "L")
                         locals2 (merge (:locals ctx) (zipmap (map second slots) (map first slots)))
                         ctx2 (assoc ctx :locals locals2 :loop {:label label
                                                                :ordered (mapv (fn [[s nm _]] [nm s]) slots)})
                         [bc _] (emit-expr st (:body node) ctx2 rt)]
                     [(str dc "{\n    " (apply str inits) "\n    " label ": ;\n    " bc "\n    }")
                      (if target nil rt)])
      (= op :recur) (let [lp (:loop ctx)]
                      (when-not lp (throw (ex-info "jolt.backend-c: recur outside loop" {:op op})))
                      (let [args (:args node)
                            ordered (:ordered lp)]
                        (when-not (= (count args) (count ordered))
                          (throw (ex-info (str "jolt.backend-c: recur arity mismatch") {:op op})))
                        (let [arg-emits (mapv (fn [a] (emit-expr st a ctx nil)) args)
                              arg-stmts (apply str (map first arg-emits))
                              atemps (mapv second arg-emits)
                              assigns (mapv (fn [t [_ s]] (str s " = " t ";\n    ")) atemps ordered)]
                          [(str arg-stmts (apply str assigns) "goto " (:label lp) ";") nil])))
      (= op :fn) (let [{:keys [disp env-items]} (prep-fn st node ctx)]
                   (leaf st (str "je_make_closure(" disp ", " (env-expr env-items) ", "
                                 (count env-items) ")") target))
      (= op :ffi-fn) (let [{:keys [disp]} (prep-ffi-fn st node)]
                       (leaf st (str "je_make_closure(" disp ", NULL, 0)") target))
      (= op :invoke) (emit-invoke st node ctx target)
      (= op :vector) (let [[dc rt] (decl-target st target)
                           items (mapv (fn [i]
                                         (let [[c v] (emit-expr st i ctx nil)]
                                           (str c "je_vec_push(" rt ", " v ");\n    ")))
                                       (:items node))]
                       [(str dc rt " = je_vec_new(0);\n    " (apply str items)) (if target nil rt)])
      (= op :map) (let [[dc rt] (decl-target st target)
                        pairs (mapv (fn [[k v]]
                                      (let [[kc ck] (emit-expr st k ctx nil)
                                            [vc vk] (emit-expr st v ctx nil)]
                                        (str kc vc rt " = je_map_assoc(" rt ", " ck ", " vk ");\n    ")))
                                    (:pairs node))]
                    [(str dc rt " = je_map_new();\n    " (apply str pairs)) (if target nil rt)])
      (= op :coerce) (let [[c v] (emit-expr st (:expr node) ctx nil)
                           f (if (#{:double :float} (:kind node)) "je_to_double" "je_to_long")
                           [lc lr] (leaf st (str f "(" v ")") target)]
                       [(str c lc) lr])
      (= op :throw) (let [[c v] (emit-expr st (:expr node) ctx nil)]
                      [(str c "je_fail_obj(" v ");") nil])
      :else (throw (ex-info (str "jolt.backend-c: unsupported op " op " in M1 subset") {:op op})))))

(defn- emit-top [st node ctx]
  (if (= :def (:op node))
    (let [g (reg-global st (:ns node) (:name node))]
      (swap! st update :defs assoc (:name node) g)
      (if-let [init (:init node)] (first (emit-expr st init ctx g)) ""))
    (first (emit-expr st node ctx nil))))

(defn- entry-wrap [target body]
  (case target
    :host      (str "int main(int argc, char **argv) {\n"
                    "  (void)argc; (void)argv;\n"
                    "  je_boot();\n  " body "\n  return 0;\n}\n")
    :arduino   (str "void setup() {\n  je_boot();\n  " body "\n}\n\n"
                    "void loop() {\n}\n")
    :esp32     (str "void app_main(void) {\n  je_boot();\n  " body "\n}\n")
    :baremetal (str "int main(void) {\n  je_boot();\n  " body "\n  for (;;) { }\n}\n")
    (throw (ex-info (str "jolt.backend-c: unknown target " (pr-str target)) {:target target}))))

(defn emit-program
  "Top-level IR nodes -> one complete C translation unit for TARGET
  (:host (default), :arduino, :esp32, :baremetal). Links against
  emb/runtime/jolt_emb.c plus the matching emb/bsp BSP."
  ([nodes] (emit-program nodes :host))
  ([nodes target]
   (let [st (atom {:n 0 :globals {} :fns [] :protos []})
         ctx {:locals {} :loop nil}
         body (str/join "\n  " (mapv #(emit-top st % ctx) nodes))
         globals (->> (:globals @st) vals sort (mapv #(str "static je_val " % ";")) (str/join "\n"))
         protos (str/join "\n" (:protos @st))
         fns (str/join "\n" (:fns @st))]
     (str "/* generated by jolt.backend-c */\n"
          "#include \"jolt_emb.h\"\n\n"
          globals "\n\n" protos "\n\n" fns "\n\n"
          (entry-wrap target body)))))

(defn emit-c [node] (emit-program [node]))
