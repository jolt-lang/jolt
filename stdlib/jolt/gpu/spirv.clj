(ns jolt.gpu.spirv
  "SPIR-V 1.5 words for lowered kernel code (jolt.gpu.lower), for Vulkan 1.2.

  Buffers are plain addresses (PhysicalStorageBuffer pointers) in the parameter
  block, whose own address is the one push constant, so a kernel has no
  descriptor sets. It needs the features shaderInt64 and bufferDeviceAddress, and
  one with a byte buffer storageBuffer8BitAccess, which lets a kernel load, store
  and convert bytes and nothing else, so they are longs once read.

  A module is built in one pass over the code: types and constants are interned
  as they are met, and the sections are joined in the order the specification
  asks for."
  (:require [clojure.string :as str]
            [jolt.gpu.lower :as lower]))

(def ^:private local-sizes
  "The workgroup's size per number of dimensions, the grid's x first."
  {1 [64 1 1] 2 [8 8 1] 3 [4 4 4]})

(defn local-size [ndims] (local-sizes ndims))

(def first-offset
  "Where in the push constants the dispatch's first iteration is, after the address
  of the parameter block: three 32-bit numbers, the grid's x first."
  16)
(def push-size (+ first-offset 12))

(def row-groups
  "A one-dimensional kernel's workgroups go in rows of this many, since a device
  may allow no more than 65535 along an axis."
  32768)

;; {:next id, :types [words], :interned {key id}, :decorations [words], :fn [words]}
(def ^:private ^:dynamic *m* nil)

(defn- id! [] (dec (:next (swap! *m* update :next inc))))

(defn- ins
  "One instruction's words: opcode with the word count above it, operands."
  [op operands]
  (into [(bit-or (bit-shift-left (inc (count operands)) 16) op)] operands))

(defn- add! [section op & operands] (swap! *m* update section into (ins op operands)) nil)
(defn- emit! [op & operands] (apply add! :fn op operands))

(defn- string-words [s]
  (let [bs (concat (map int s) [0])]
    (mapv (fn [w] (reduce bit-or (map-indexed (fn [i b] (bit-shift-left b (* 8 i))) w)))
          (partition 4 4 (repeat 0) bs))))

(defn- intern! [key make]
  (or (get-in @*m* [:interned key])
      (let [id (make)] (swap! *m* assoc-in [:interned key] id) id)))

(def ^:private Function 7)
(def ^:private Physical 5349)

(defn- type! [t]
  (intern! [:type t]
           (fn []
             (let [ty (fn [op & more] (let [id (id!)] (apply add! :types op id more) id))]
               (case t
                 :void (ty 19)
                 :bool (ty 20)
                 (:i32 :u32) (type! :int32)
                 :int32 (ty 21 32 0)
                 (:i64 :ptr) (type! :int64)
                 :int64 (ty 21 64 0)
                 :int8 (ty 21 8 0)
                 :f32 (ty 22 32)
                 :uvec3 (let [u (type! :u32)] (ty 23 u 3))
                 :main (let [v (type! :void)] (ty 33 v)))))))

(defn- pointer! [class t]
  (intern! [:pointer class t] (fn [] (let [ti (if (keyword? t) (type! t) t) id (id!)] (add! :types 32 id class ti) id))))

(defn- low [v] (bit-and v 0xffffffff))
(defn- high [v] (bit-and (bit-shift-right v 32) 0xffffffff))

(defn- const! [t v]
  (intern! [:const (case t (:i32 :u32) :int32 t) (if (= t :f32) (lower/f32-bits v) v)]
           (fn []
             (let [ti (type! t) id (id!)]
               (case t
                 :bool (add! :types (if v 41 42) ti id)
                 (:i32 :u32) (add! :types 43 ti id (low v))
                 :i64 (add! :types 43 ti id (low v) (high v))
                 :f32 (add! :types 43 ti id (lower/f32-bits v)))
               id))))

(defn- op! [opcode t & operands]
  (let [ti (type! t) id (id!)] (apply emit! opcode ti id operands) id))

(def ^:private binary
  {:iadd 128 :isub 130 :imul 132 :idiv 135 :iand 199 :ior 197 :ixor 198
   :ilt 177 :ile 179 :igt 173 :ige 175 :ieq 170 :ine 171 :uge 174
   :fadd 129 :fsub 131 :fmul 133 :fdiv 136
   ;; != is true of a NaN (unordered), every other comparison false (ordered)
   :flt 184 :fle 188 :fgt 186 :fge 190 :feq 180 :fne 183
   :and 167 :or 166 :beq 164 :bne 165 :shl 196 :shr 195 :ushr 194})

(def ^:private glsl
  {:abs 4 :floor 8 :ceil 9 :sin 13 :cos 14 :tan 15 :atan2 25 :pow 26 :exp 27 :log 28 :sqrt 31})

(defn emit
  "The module, as a vector of 32-bit words."
  [{:keys [vars body arrays writes ndims layout]}]
  (binding [*m* (atom {:next 1 :types [] :interned {} :decorations [] :fn []})]
    (let [glsl-set (id!) main (id!) entry-label (id!)
          elems (into {} arrays)
          elem-type {:float :f32 :int8 :int8 :int :i32 :int64 :i64}
          elem-bytes {:float 4 :int8 1 :int 4 :int64 8}
          bytes? (boolean (some #{:int8} (vals elems)))
          decorate! (fn [& ws] (apply add! :decorations 71 ws))
          ;; each element type's buffer: a pointer to a block holding one
          ;; run-time array
          array-types
          (into {} (for [e (sort (distinct (vals elems)))]
                     (let [t (type! (elem-type e)) arr (id!) st (id!)]
                       (add! :types 29 arr t)
                       (decorate! arr 6 (elem-bytes e))
                       (add! :types 30 st arr)
                       (decorate! st 2)
                       (add! :decorations 72 st 0 35 0)
                       [e (pointer! Physical st)])))
          fields (:fields layout)
          member (into {} (map-indexed (fn [i f] [(:key f) (assoc f :member i)])) fields)
          ;; a byte array's address is a number in the block. A pointer there would
          ;; have the push constants, which point to the block, lead to a byte, and
          ;; the validator then asks for the feature storagePushConstant8
          as-number? (fn [k] (= :int8 (elems k)))
          block-type (let [ts (mapv (fn [{:keys [key type]}]
                                      (if (and (= :ptr type) (not (as-number? (second key))))
                                        (array-types (elems (second key)))
                                        (type! type)))
                                    fields)
                           id (id!)]
                       (apply add! :types 30 id ts)
                       (decorate! id 2)
                       (doseq [{:keys [member offset]} (vals member)] (add! :decorations 72 id member 35 offset))
                       id)
          block-ptr (pointer! Physical block-type)
          ;; the parameter block, and the first iteration of this dispatch, one of
          ;; several when the grid is past what a device allows (push-size bytes)
          push-type (let [id (id!) uvec3 (type! :uvec3)]
                      (add! :types 30 id block-ptr uvec3)
                      (decorate! id 2)
                      (add! :decorations 72 id 0 35 0)
                      (add! :decorations 72 id 1 35 first-offset)
                      id)
          push (let [pt (pointer! 9 push-type) id (id!)] (add! :types 59 pt id 9) id)
          gid (let [pt (pointer! 1 :uvec3) id (id!)] (add! :types 59 pt id 1) id)
          _ (decorate! gid 11 28)
          mtype (type! :main)
          _ (do (emit! 54 (type! :void) main 0 mtype) (emit! 248 entry-label))
          var-ids (into {} (for [[_ n t] vars]
                             (let [pt (pointer! Function t) id (id!)] (emit! 59 pt id Function) [n [id t]])))
          ;; what is read from an array the kernel also writes goes through a
          ;; variable of its type. MoltenVK puts the read where its value is used,
          ;; which may be after a store to that cell; a variable it reads at once
          value-type (fn [k] (if (= :float (elems k)) :f32 :i64))
          read-vars (into {} (for [t (sort (distinct (map value-type (filter writes (keys elems)))))]
                               (let [id (id!)] (emit! 59 (pointer! Function t) id Function) [t id])))
          block (let [pp (pointer! 9 block-ptr) a (id!) b (id!)]
                  (emit! 65 pp a push (const! :u32 0))
                  (emit! 61 block-ptr b a)
                  b)
          field-ptr (fn [key]
                      (let [{:keys [member type]} (member key)
                            pt (pointer! Physical type) id (id!)]
                        (emit! 65 pt id block (const! :u32 member))
                        id))
          bytes-of (fn [t] (if (#{:i64 :ptr} t) 8 4))
          load-field (fn [key]
                       (let [t (:type (member key))] (op! 61 t (field-ptr key) 2 (bytes-of t))))
          store-field! (fn [key v] (emit! 62 (field-ptr key) v 2 (bytes-of (:type (member key)))))
          ;; the arrays' addresses, read once at the top, where every block sees them
          bases (into {} (for [[k e] arrays]
                           (let [pt (array-types e) held (if (as-number? k) (type! :ptr) pt)
                                 pp (pointer! Physical held) a (id!) v (id!)]
                             (emit! 65 pp a block (const! :u32 (:member (member [:ptr k]))))
                             (emit! 61 held v a 2 8)
                             ;; OpConvertUToPtr
                             [k (if (as-number? k) (let [p (id!)] (emit! 120 pt p v) p) v)])))
          elem-ptr (fn [k i]
                     (let [pt (pointer! Physical (elem-type (elems k))) id (id!)]
                       (emit! 65 pt id (bases k) (const! :u32 0) i)
                       id))
          gids (let [p (id!)
                     _ (emit! 65 (pointer! 9 :uvec3) p push (const! :u32 1))
                     v (op! 128 :uvec3 (op! 61 :uvec3 gid) (op! 61 :uvec3 p))]
                 (mapv #(op! 81 :u32 v %) (range 3)))
          return-if! (fn [c]
                       (let [out (id!) on (id!)]
                         (emit! 247 on 0) (emit! 250 c out on)
                         (emit! 248 out) (emit! 253) (emit! 248 on)))
          extents (mapv #(load-field [:ext %]) (range ndims))
          ;; whole workgroups run, so the iterations past an extent leave at once
          index (if (= 1 ndims)
                  (let [row (const! :i64 (* row-groups (first (local-size 1))))
                        x (op! 113 :i64 (gids 0)) y (op! 113 :i64 (gids 1))]
                    [(op! 128 :i64 x (op! 132 :i64 y row))])
                  (mapv #(op! 113 :i64 (gids (- ndims 1 %))) (range ndims)))
          _ (return-if! (reduce #(op! 166 :bool %1 %2)
                                (map (fn [i e] (op! 175 :bool i e)) index extents)))
          temps (atom {})
          ref (fn [a] (if (= :t (first a)) (@temps (second a)) (const! (second a) (nth a 2))))
          float-op! (fn [opcode & operands]
                      ;; no fused multiply-add: it rounds once where two ops round twice
                      (let [id (apply op! opcode :f32 operands)] (decorate! id 42) id))
          compute
          (fn [t op args]
            (let [r (fn [i] (ref (nth args i)))]
              (case op
                :load (let [[id vt] (var-ids (first args))] (op! 61 vt id))
                :param (let [v (load-field [:p (first args)])]
                         (if (= t :bool) (op! 171 :bool v (const! :u32 0)) v))
                :index (index (first args))
                :extent (extents (first args))
                :len (load-field [:len (first args)])
                :stride (load-field (into [:stride] args))
                (:uadd :umul) (op! ({:uadd 128 :umul 132} op) :u32 (r 0) (r 1))
                :aload (let [k (first args) e (elems k)
                             v (op! 61 (elem-type e) (elem-ptr k (r 1)) 2 (elem-bytes e))
                             v (if (#{:int8 :int} e) (op! 114 :i64 v) v)]
                         (if (contains? writes k)
                           (let [held (read-vars t)] (emit! 62 held v) (op! 61 t held))
                           v))
                (:fadd :fsub :fmul :fdiv) (float-op! (binary op) (r 0) (r 1))
                (:shl :shr :ushr :iadd :isub :imul :idiv :iand :ior :ixor) (op! (binary op) :i64 (r 0) (r 1))
                (:ilt :ile :igt :ige :ieq :ine :uge :flt :fle :fgt :fge :feq :fne :and :or :beq :bne)
                (op! (binary op) :bool (r 0) (r 1))
                :fneg (op! 127 :f32 (r 0))
                :not (op! 168 :bool (r 0))
                :select (op! 169 t (r 0) (r 1) (r 2))
                :i2f (op! 111 :f32 (r 0))
                :f2i (op! 110 :i64 (r 0))
                :i2u (op! 113 :u32 (r 0))
                ;; on the bits: a device may take NaN as impossible in OpIsNan
                :isnan (op! 172 :bool (op! 199 :u32 (op! 124 :u32 (r 0)) (const! :u32 0x7fffffff))
                            (const! :u32 0x7f800000))
                :fbits (op! 114 :i64 (op! 124 :i32 (r 0)))
                (apply op! 12 :f32 glsl-set (glsl op) (map ref args)))))]
      (letfn [(stmts [ss loop-labels]
                ;; whether control leaves before the end of ss
                (loop [[s & more] ss]
                  (if (nil? s)
                    false
                    (let [[kind a b c] s]
                      (case kind
                        :def (do (swap! temps assoc (second a) (compute (nth a 2) b (drop 3 s))) (recur more))
                        :set (do (emit! 62 (first (var-ids a)) (ref b)) (recur more))
                        :if (let [then (id!) else (id!) merge (id!) c' (ref a)]
                              (emit! 247 merge 0)
                              (emit! 250 c' then (if (seq c) else merge))
                              (emit! 248 then)
                              (when-not (stmts b loop-labels) (emit! 249 merge))
                              (when (seq c)
                                (emit! 248 else)
                                (when-not (stmts c loop-labels) (emit! 249 merge)))
                              (emit! 248 merge)
                              (recur more))
                        :loop (let [head (id!) in (id!) cont (id!) merge (id!)]
                                (emit! 249 head)
                                (emit! 248 head) (emit! 246 merge cont 0) (emit! 249 in)
                                (emit! 248 in)
                                (when-not (stmts a {:break merge :continue cont}) (emit! 249 cont))
                                (emit! 248 cont) (emit! 249 head)
                                (emit! 248 merge)
                                (recur more))
                        (:break :continue) (do (emit! 249 (loop-labels kind)) true)
                        :fail (let [old (op! 229 :u32 (field-ptr :flag) (const! :u32 1) (const! :u32 0) (const! :u32 1))
                                    first? (op! 170 :bool old (const! :u32 0))
                                    then (id!) merge (id!)]
                                (emit! 247 merge 0) (emit! 250 first? then merge)
                                (emit! 248 then)
                                (store-field! :code (const! :u32 a))
                                (store-field! :a (ref b)) (store-field! :b (ref c))
                                (emit! 249 merge)
                                (emit! 248 merge) (emit! 253)
                                true)
                        :store (let [v (ref c) e (elems a)]
                                 (emit! 62 (elem-ptr a (ref b)) (if (#{:int8 :int} e) (op! 113 (elem-type e) v) v)
                                        2 (elem-bytes e))
                                 (recur more)))))))]
        (stmts body nil))
      (emit! 253)
      (emit! 56)
      (let [{:keys [next types decorations fn]} @*m*]
        (vec (concat [0x07230203 0x00010500 0 next 0]
                     ;; Shader, Int64, PhysicalStorageBufferAddresses,
                     ;; SignedZeroInfNanPreserve, StorageBuffer8BitAccess
                     (mapcat #(ins 17 [%]) (cond-> [1 11 5347 4466] bytes? (conj 4448)))
                     (ins 11 (into [glsl-set] (string-words "GLSL.std.450")))
                     (ins 14 [5348 1])
                     (ins 15 (concat [5 main] (string-words "kern") [push gid]))
                     (ins 16 (into [main 17] (local-size ndims)))
                     ;; SignedZeroInfNanPreserve for 32-bit floats: without it a
                     ;; driver may take (= x x) for true and -0.0 for 0.0
                     (ins 16 [main 4461 32])
                     decorations types fn))))))

(defn words->hex [ws] (str/join (map #(format "%08x" %) ws)))
(defn hex->words [s] (mapv #(Long/parseLong (subs s % (+ % 8)) 16) (range 0 (count s) 8)))
