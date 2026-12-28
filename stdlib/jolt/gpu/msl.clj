(ns jolt.gpu.msl
  "Metal Shading Language for lowered kernel code (jolt.gpu.lower)."
  (:require [clojure.string :as str]
            [jolt.gpu.lower :as lower]))

(def ^:private ctype {:i64 "long" :f32 "float" :bool "bool" :i32 "int" :u32 "uint" :ptr "ulong"
                      :float "float" :int8 "char" :int "int" :int64 "long"})

(defn- atom-str [a]
  (if (= :t (first a))
    (str "t" (second a))
    (let [[_ t v] a]
      (case t
        ;; -2^63 has no literal: it reads as minus an out-of-range 2^63
        :i64 (if (= v Long/MIN_VALUE) "(-9223372036854775807L - 1L)" (str "(" v "L)"))
        :f32 (str "as_type<float>(" (lower/f32-bits v) "u)")
        :bool (str (boolean v))
        (str v)))))

(defn- field [key]
  (if (keyword? key) (name key) (apply str (name (first key)) (interpose "_" (rest key)))))

(defn- infix [op a b] (str a " " op " " b))
;; signed overflow is undefined in MSL and wraps in ulong
(defn- wrap [op a b] (str "as_type<long>(as_type<ulong>(" a ") " op " as_type<ulong>(" b "))"))

(defn- op-str [op args elems]
  (let [[a b c] (map #(if (vector? %) (atom-str %) %) args)]
    (case op
      :load (str "v" a)
      :param (str "p.p" a)
      :extent (str "p.ext" a)
      :len (str "p.len" a)
      :stride (str "p.stride" a "_" b)
      :uadd (infix "+" a b) :umul (infix "*" a b)
      :aload (str (when (#{:int8 :int} (elems a)) "(long)") "a" a "[" b "]")
      :iadd (wrap "+" a b) :isub (wrap "-" a b) :imul (wrap "*" a b)
      :idiv (infix "/" a b)
      :iand (infix "&" a b) :ior (infix "|" a b) :ixor (infix "^" a b)
      :shl (wrap "<<" a b) :shr (infix ">>" a b) :ushr (wrap ">>" a b)
      (:ilt :flt) (infix "<" a b) (:ile :fle) (infix "<=" a b)
      (:igt :fgt) (infix ">" a b) (:ige :fge) (infix ">=" a b)
      (:ieq :feq :beq) (infix "==" a b) (:ine :fne :bne) (infix "!=" a b)
      :uge (str "as_type<ulong>(" a ") >= as_type<ulong>(" b ")")
      :fadd (infix "+" a b) :fsub (infix "-" a b) :fmul (infix "*" a b) :fdiv (infix "/" a b)
      :fneg (str "-(" a ")") :abs (str "fabs(" a ")")
      :and (infix "&&" a b) :or (infix "||" a b) :not (str "!" a)
      :select (str a " ? " b " : " c)
      :i2f (str "(float)" a) :f2i (str "(long)" a) :i2u (str "(uint)" a)
      ;; on the bits, which no math mode folds away
      :isnan (str "(as_type<uint>(" a ") & 0x7fffffffu) > 0x7f800000u")
      :fbits (str "(long)as_type<int>(" a ")")
      (:sqrt :sin :cos :tan :exp :log :floor :ceil) (str (name op) "(" a ")")
      (:pow :atan2) (str (name op) "(" a ", " b ")"))))

(defn- lines [stmts elems ndims]
  (mapcat
   (fn [[kind a b c :as s]]
     (case kind
       :def (let [[_ t op & args] s]
              [(str (ctype (nth t 2)) " t" (second t) " = "
                    (if (= op :index)
                      (str "(long)gid" (if (= 1 ndims) "" (nth [".x" ".y" ".z"] (- ndims 1 (first args)))))
                      (op-str op args elems))
                    ";")])
       :set [(str "v" a " = " (atom-str b) ";")]
       :if (concat [(str "if (" (atom-str a) ") {")] (lines b elems ndims)
                   (when (seq c) (cons "} else {" (lines c elems ndims))) ["}"])
       :loop (concat ["while (true) {"] (lines a elems ndims) ["}"])
       :break ["break;"]
       :continue ["continue;"]
       :fail [(str "FAIL(" a ", " (atom-str b) ", " (atom-str c) ")")]
       :store [(str "a" a "[" (atom-str b) "] = " ({:int8 "(char)" :int "(int)"} (elems a)) (atom-str c) ";")]))
   stmts))

(defn emit
  "The kernel function `kern`: the parameter block at buffer 0, the arrays in
  parameter order after it. The last dimension is the grid's x."
  [{:keys [vars body arrays writes ndims layout]}]
  (let [elems (into {} arrays)]
    (str "#include <metal_stdlib>\nusing namespace metal;\n#pragma METAL fp contract(off)\n"
         "struct P {\n"
         (str/join (for [{:keys [key type]} (:fields layout)]
                     (str (if (= key :flag) "atomic_uint" (ctype type)) " " (field key) ";\n")))
         "};\n"
         ;; the first iteration to fail records why
         "#define FAIL(c, x, y) { if (atomic_exchange_explicit(&p.flag, 1u, memory_order_relaxed) == 0u)"
         " { p.code = c; p.a = x; p.b = y; } return; }\n"
         "kernel void kern(device P &p [[buffer(0)]],\n"
         (str/join (map-indexed (fn [i [k e]]
                                  (str (if (contains? writes k) "device " "device const ") (ctype e) " *a" k
                                       " [[buffer(" (inc i) ")]],\n"))
                                arrays))
         (nth ["uint" "uint2" "uint3"] (dec ndims)) " gid [[thread_position_in_grid]]) {\n"
         (str/join (for [[_ n t] vars] (str (ctype t) " v" n ";\n")))
         (str/join "\n" (lines body elems ndims))
         "\n}\n")))
