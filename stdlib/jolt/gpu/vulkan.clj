(ns jolt.gpu.vulkan
  "The Vulkan 1.2 device behind jolt.gpu on Linux (and elsewhere, asked for with
  JOLT_GPU=vulkan). See jolt.gpu/device for what a backend answers.

  Needs the features shaderInt64 and bufferDeviceAddress, and for kernels with
  byte buffers storageBuffer8BitAccess. Buffers live in
  coherent memory the CPU has mapped, on the device's own heap where it offers
  such memory (integrated GPUs, and discrete ones with resizable BAR)."
  (:require [clojure.string :as str]
            [jolt.ffi :as ffi]
            [jolt.gpu.spirv :as spirv]
            [jolt.scope :as scope]))

(defmacro ^:private defvk [name cname args & more]
  `(ffi/defcfn ~(vary-meta name assoc :private true) ~cname ~args :int32 ~@more))
(defmacro ^:private defvk-void [name cname args]
  `(ffi/defcfn ~(vary-meta name assoc :private true) ~cname ~args :void))

(defvk vk-create-instance "vkCreateInstance" [:pointer :pointer :pointer])
(defvk vk-enumerate-devices "vkEnumeratePhysicalDevices" [:pointer :pointer :pointer])
(defvk vk-enumerate-extensions "vkEnumerateDeviceExtensionProperties" [:pointer :pointer :pointer :pointer])
(defvk-void vk-properties "vkGetPhysicalDeviceProperties" [:pointer :pointer])
(defvk-void vk-properties2 "vkGetPhysicalDeviceProperties2" [:pointer :pointer])
(defvk-void vk-features2 "vkGetPhysicalDeviceFeatures2" [:pointer :pointer])
(defvk-void vk-memory-properties "vkGetPhysicalDeviceMemoryProperties" [:pointer :pointer])
(defvk-void vk-queue-families "vkGetPhysicalDeviceQueueFamilyProperties" [:pointer :pointer :pointer])
(defvk vk-create-device "vkCreateDevice" [:pointer :pointer :pointer :pointer])
(defvk-void vk-get-queue "vkGetDeviceQueue" [:pointer :uint32 :uint32 :pointer])
(defvk vk-create-buffer "vkCreateBuffer" [:pointer :pointer :pointer :pointer])
(defvk-void vk-destroy-buffer "vkDestroyBuffer" [:pointer :uint64 :pointer])
(defvk-void vk-buffer-requirements "vkGetBufferMemoryRequirements" [:pointer :uint64 :pointer])
(defvk vk-allocate "vkAllocateMemory" [:pointer :pointer :pointer :pointer])
(defvk-void vk-free "vkFreeMemory" [:pointer :uint64 :pointer])
(defvk vk-bind "vkBindBufferMemory" [:pointer :uint64 :uint64 :uint64])
(defvk vk-map "vkMapMemory" [:pointer :uint64 :uint64 :uint64 :uint32 :pointer])
(ffi/defcfn ^:private vk-buffer-address "vkGetBufferDeviceAddress" [:pointer :pointer] :uint64)
(defvk vk-create-module "vkCreateShaderModule" [:pointer :pointer :pointer :pointer])
(defvk-void vk-destroy-module "vkDestroyShaderModule" [:pointer :uint64 :pointer])
(defvk vk-create-layout "vkCreatePipelineLayout" [:pointer :pointer :pointer :pointer])
;; compiles the kernel, so other threads must be able to collect garbage meanwhile
(defvk vk-create-pipelines "vkCreateComputePipelines" [:pointer :uint64 :uint32 :pointer :pointer :pointer] :blocking)
(defvk vk-create-command-pool "vkCreateCommandPool" [:pointer :pointer :pointer :pointer])
(defvk vk-reset-command-pool "vkResetCommandPool" [:pointer :uint64 :uint32])
(defvk vk-allocate-commands "vkAllocateCommandBuffers" [:pointer :pointer :pointer])
(defvk vk-begin "vkBeginCommandBuffer" [:pointer :pointer])
(defvk vk-end "vkEndCommandBuffer" [:pointer])
(defvk-void vk-cmd-pipeline "vkCmdBindPipeline" [:pointer :uint32 :uint64])
(defvk-void vk-cmd-push "vkCmdPushConstants" [:pointer :uint64 :uint32 :uint32 :uint32 :pointer])
(defvk-void vk-cmd-copy "vkCmdCopyBuffer" [:pointer :uint64 :uint64 :uint32 :pointer])
(defvk-void vk-cmd-dispatch "vkCmdDispatch" [:pointer :uint32 :uint32 :uint32])
(defvk-void vk-cmd-barrier "vkCmdPipelineBarrier"
  [:pointer :uint32 :uint32 :uint32 :uint32 :pointer :uint32 :pointer :uint32 :pointer])
(defvk vk-create-fence "vkCreateFence" [:pointer :pointer :pointer :pointer])
(defvk vk-reset-fences "vkResetFences" [:pointer :uint32 :pointer])
(defvk vk-submit "vkQueueSubmit" [:pointer :uint32 :pointer :uint64])
(defvk vk-wait "vkWaitForFences" [:pointer :uint32 :pointer :uint32 :uint64] :blocking)

(defn- check! [what r]
  (when-not (zero? r)
    (throw (ex-info (str "jolt.gpu: " what " failed (VkResult " r
                         (case r -1 ", out of host memory" -2 ", out of device memory" -4 ", the device was lost"
                               -9 ", no Vulkan driver" "")
                         ")")
                    {:vk-result r}))))

(defn- struct!
  "A C struct in arena a: fields as type and value in turn, laid out with C's
  natural alignment."
  [a & fields]
  (let [width {:u32 4 :ptr 8 :u64 8 :f32 4}
        ctype {:u32 :uint32 :ptr :pointer :u64 :uint64 :f32 :float}
        [placed end] (reduce (fn [[out off] [t v]]
                               (let [w (width t) off (* w (quot (+ off w -1) w))]
                                 [(conj out [off t v]) (+ off w)]))
                             [[] 0] (partition 2 fields))
        p (ffi/alloc a (* 8 (quot (+ end 7) 8)))]
    (doseq [[off t v] placed] (ffi/write p (ctype t) v off))
    p))

(defn- strings! [a ss]
  (let [p (ffi/alloc a (* 8 (max 1 (count ss))))]
    (dorun (map-indexed (fn [i s] (ffi/write p :pointer (ffi/string->ptr a s) (* 8 i))) ss))
    p))

(defn- out!
  "The handle a create call stores through its last argument."
  [what type f]
  (ffi/with-out [p type]
    (check! what (f p))
    (ffi/read p type)))

(defn- mac? [] (str/starts-with? (str (System/getProperty "os.name")) "Mac"))

;; --- finding a device ------------------------------------------------------------

(defn- instance []
  (ffi/with-arena [a]
    (let [app (struct! a :u32 0 :ptr 0 :ptr 0 :u32 0 :ptr 0 :u32 0 :u32 (bit-or (bit-shift-left 1 22) (bit-shift-left 2 12)))
          ;; MoltenVK is only listed for a program that says it can take a
          ;; device that is not fully conformant
          exts (if (mac?) ["VK_KHR_portability_enumeration"] [])]
      (out! "vkCreateInstance" :pointer
            #(vk-create-instance
              (struct! a :u32 1 :ptr 0 :u32 (if (mac?) 1 0) :ptr app :u32 0 :ptr 0
                       :u32 (count exts) :ptr (strings! a exts))
              0 %)))))

;; VkPhysicalDevice8BitStorageFeatures: on? is storageBuffer8BitAccess
(defn- byte-features! [a on?] (struct! a :u32 1000177000 :ptr 0 :u32 (if on? 1 0) :u32 0 :u32 0))

(defn- describe
  "A physical device as data, with why it cannot be used when it cannot."
  [pd]
  (ffi/with-arena [a]
    (let [props (ffi/alloc a 824)
          eight (byte-features! a false)
          bda (struct! a :u32 1000257000 :ptr eight :u32 0 :u32 0 :u32 0)
          features (ffi/alloc a 240)
          ;; VkPhysicalDeviceFloatControlsProperties, 17 fields of 4 bytes after
          ;; the header, and the properties it is asked for through
          floats (ffi/alloc a 88)
          props2 (ffi/alloc a 840)
          n (ffi/alloc a 4)]
      (vk-properties pd props)
      (let [api (ffi/read props :uint32 0)
            new? (>= api (bit-or (bit-shift-left 1 22) (bit-shift-left 2 12)))]
        (when new?
          (ffi/write features :uint32 1000059000 0)
          (ffi/write features :pointer bda 8)
          (vk-features2 pd features)
          (ffi/write floats :uint32 1000197000 0)
          (ffi/write floats :pointer 0 8)
          (ffi/write props2 :uint32 1000059001 0)
          (ffi/write props2 :pointer floats 8)
          (vk-properties2 pd props2))
        (vk-queue-families pd n 0)
        (let [cnt (ffi/read n :uint32)
              qs (ffi/alloc a (* 24 (max 1 cnt)))
              _ (vk-queue-families pd n qs)
              family (first (filter #(pos? (bit-and 2 (ffi/read qs :uint32 (* 24 %)))) (range cnt)))]
          {:pd pd
           :name (ffi/ptr->string (+ props 20))
           :type (ffi/read props :uint32 16)
           :max-groups (mapv #(ffi/read props :uint32 (+ 516 (* 4 %))) (range 3))
           :family family
           :bytes? (pos? (ffi/read eight :uint32 16))
           :lacks (cond (not new?) "Vulkan 1.2"
                        (zero? (ffi/read features :uint32 (+ 16 160))) "shaderInt64"
                        (zero? (ffi/read bda :uint32 16)) "bufferDeviceAddress"
                        (zero? (ffi/read floats :uint32 28)) "shaderSignedZeroInfNanPreserveFloat32"
                        (nil? family) "a compute queue")})))))

(defn- physical-devices [inst]
  (ffi/with-arena [a]
    (let [n (ffi/alloc a 4)]
      (check! "vkEnumeratePhysicalDevices" (vk-enumerate-devices inst n 0))
      (let [cnt (ffi/read n :uint32) ps (ffi/alloc a (* 8 (max 1 cnt)))]
        (check! "vkEnumeratePhysicalDevices" (vk-enumerate-devices inst n ps))
        (mapv #(describe (ffi/read ps :pointer (* 8 %))) (range cnt))))))

(defn- choose
  "The device to use: one JOLT_GPU_DEVICE names a part of, else a discrete GPU,
  an integrated one, a virtual one, and a CPU emulation last."
  [devices]
  (let [want (System/getenv "JOLT_GPU_DEVICE")
        named (if (str/blank? want)
                devices
                (filter #(str/includes? (str/lower-case (:name %)) (str/lower-case want)) devices))]
    (or (first (sort-by #(get {2 0 1 1 3 2 4 4} (:type %) 3) (remove :lacks named)))
        (throw (ex-info (str "jolt.gpu: no usable Vulkan device"
                             (when-not (str/blank? want) (str " named " want))
                             (when (seq named)
                               (str ": " (str/join ", " (map #(str (:name %) " lacks " (:lacks %)) named)))))
                        {:devices (mapv #(select-keys % [:name :lacks]) devices)})))))

(defn- extension? [pd ext]
  (ffi/with-arena [a]
    (let [n (ffi/alloc a 4)]
      (vk-enumerate-extensions pd 0 n 0)
      (let [cnt (ffi/read n :uint32) ps (ffi/alloc a (* 260 (max 1 cnt)))]
        (vk-enumerate-extensions pd 0 n ps)
        (boolean (some #(= ext (ffi/ptr->string (+ ps (* 260 %)))) (range cnt)))))))

;; what a driver that is Vulkan over another API lists: MoltenVK
(def ^:private portability "VK_KHR_portability_subset")

(defn- logical-device [{:keys [pd family bytes?]}]
  (ffi/with-arena [a]
    (let [queue (struct! a :u32 2 :ptr 0 :u32 0 :u32 family :u32 1 :ptr (struct! a :f32 1.0))
          bda (struct! a :u32 1000257000 :ptr (byte-features! a bytes?) :u32 1 :u32 0 :u32 0)
          features (ffi/alloc a 220)
          exts (filterv #(extension? pd %) [portability])]
      (ffi/write features :uint32 1 160)
      (out! "vkCreateDevice" :pointer
            #(vk-create-device pd (struct! a :u32 3 :ptr bda :u32 0 :u32 1 :ptr queue :u32 0 :ptr 0
                                           :u32 (count exts) :ptr (strings! a exts) :ptr features)
                               0 %)))))

;; --- memory --------------------------------------------------------------------------

(defn- memory-types
  "The memory types to try, best first, as {:index :cached?}: all of them mapped
  and coherent, those on the device's heap first, then those the CPU caches."
  [pd]
  (ffi/with-alloc [p 520]
    (vk-memory-properties pd p)
    (let [flags (mapv #(ffi/read p :uint32 (+ 4 (* 8 %))) (range (ffi/read p :uint32)))
          has (fn [i bits] (= bits (bit-and bits (flags i))))]
      ;; DEVICE_LOCAL 1, HOST_VISIBLE 2, HOST_COHERENT 4, HOST_CACHED 8
      (mapv (fn [i] {:index i :cached? (has i 8)})
            (sort-by (fn [i] [(if (has i 1) 0 1) (if (has i 8) 0 1) i])
                     (filter #(has % 6) (range (count flags))))))))

(defn- slow-to-read?
  "Whether the CPU reads memory of this type uncached, at a few hundred MB/s."
  [memory-type]
  (not (:cached? memory-type)))

(defn- free [dev {:keys [handle memory]}]
  (vk-destroy-buffer dev handle 0)
  (vk-free dev memory 0))

;; MoltenVK has every command buffer use every buffer there is, since a kernel
;; reaches them by address, so freeing one while any kernel runs loses the device,
;; whether or not the kernel touches it. There a free waits until nothing runs, and
;; what is submitted meanwhile waits for the free. Vulkan asks for no such thing,
;; and other drivers free at once.

(defn- free-waiting!
  "Free what is waiting, if nothing is running. With the lock held."
  [{:keys [dev lock running waiting]}]
  (when (and (zero? @running) (seq @waiting))
    (run! #(free dev %) @waiting)
    (reset! waiting [])
    (.notifyAll ^Object lock)))

(defn- started!
  "Submit: f makes the call, and what it submitted is running until finished!."
  [{:keys [lock running waiting]} f]
  (locking lock
    (while (seq @waiting) (.wait ^Object lock))
    (f)
    (swap! running inc)))

(defn- finished! [{:keys [lock running] :as state}]
  (locking lock
    (swap! running dec)
    (free-waiting! state)))

(defn- release! [{:keys [dev lock waiting portability?] :as state} m]
  (if portability?
    (locking lock
      (swap! waiting conj m)
      (free-waiting! state))
    (free dev m)))

(defn- alloc [dev types size]
  (ffi/with-arena [a]
    (let [buf (out! "vkCreateBuffer" :uint64
                    ;; STORAGE_BUFFER | SHADER_DEVICE_ADDRESS | TRANSFER_SRC | TRANSFER_DST
                    #(vk-create-buffer dev (struct! a :u32 12 :ptr 0 :u32 0 :u64 size :u32 0x20023 :u32 0 :u32 0 :ptr 0) 0 %))
          req (ffi/alloc a 24)
          _ (vk-buffer-requirements dev buf req)
          need (ffi/read req :uint64) allowed (ffi/read req :uint32 16)
          flags (struct! a :u32 1000060000 :ptr 0 :u32 2 :u32 0)
          out (ffi/alloc a 8)
          [mem mem-type] (some (fn [{t :index :as mem-type}]
                                 (when (and (bit-test allowed t)
                                            (zero? (vk-allocate dev (struct! a :u32 5 :ptr flags :u64 need :u32 t) 0 out)))
                                   [(ffi/read out :uint64) mem-type]))
                               types)]
      (if (nil? mem)
        (do (vk-destroy-buffer dev buf 0) nil)
        (scope/unless-answered
         #(free dev {:handle buf :memory mem})
         (fn []
           (check! "vkBindBufferMemory" (vk-bind dev buf mem 0))
           (check! "vkMapMemory" (vk-map dev mem 0 0xffffffffffffffff 0 out))
           {:handle buf :memory mem :ptr (ffi/read out :pointer) :slow? (slow-to-read? mem-type)
            :address (vk-buffer-address dev (struct! a :u32 1000244001 :ptr 0 :u64 buf))}))))))

;; --- kernels ---------------------------------------------------------------------------

(defn- pipeline [dev layout {:keys [spirv]}]
  (ffi/with-arena [a]
    (let [words (spirv/hex->words spirv)
          code (ffi/alloc a (* 4 (count words)))
          _ (dorun (map-indexed (fn [i w] (ffi/write code :uint32 w (* 4 i))) words))
          module (out! "vkCreateShaderModule" :uint64
                       #(vk-create-module dev (struct! a :u32 16 :ptr 0 :u32 0 :u64 (* 4 (count words)) :ptr code) 0 %))]
      (try
        (let [;; VkPipelineShaderStageCreateInfo sits inside the pipeline's struct
              ;; at an 8-byte boundary, 48 bytes long; COMPUTE is stage 0x20
              info (struct! a :u32 29 :ptr 0 :u32 0
                            :ptr 18 :ptr 0 :u32 0 :u32 0x20 :u64 module :ptr (ffi/string->ptr a "kern") :ptr 0
                            :u64 layout :u64 0 :u32 0xffffffff)]
          {:state (out! "vkCreateComputePipelines" :uint64 #(vk-create-pipelines dev 0 1 info 0 %))})
        (finally (vk-destroy-module dev module 0))))))

(defn- recorder
  "A command buffer with its pool and fence, reused by one submission at a time."
  [dev family]
  (ffi/with-arena [a]
    (let [pool (out! "vkCreateCommandPool" :uint64 #(vk-create-command-pool dev (struct! a :u32 39 :ptr 0 :u32 0 :u32 family) 0 %))]
      {:pool pool
       :cb (out! "vkAllocateCommandBuffers" :pointer #(vk-allocate-commands dev (struct! a :u32 40 :ptr 0 :u64 pool :u32 0 :u32 1) %))
       :fence (out! "vkCreateFence" :uint64 #(vk-create-fence dev (struct! a :u32 8 :ptr 0 :u32 0) 0 %))})))

(defn- groups
  "The workgroups along each axis that cover a grid."
  [[x y z] ndims]
  (let [up (fn [n s] (quot (+ n s -1) s))
        [lx ly lz] (spirv/local-size ndims)]
    (if (= 1 ndims)
      (let [g (up x lx)]
        (if (<= g spirv/row-groups) [g 1 1] [spirv/row-groups (up g spirv/row-groups) 1]))
      [(up x lx) (up y ly) (up z lz)])))

(defn- pieces
  "A grid's workgroups as dispatches a device takes that allows max-groups along
  each axis: [[first-group groups]], each three numbers. One, for most grids."
  [grid ndims max-groups]
  (reduce (fn [ps [n most]] (for [[from gs] ps at (range 0 n most)] [(conj from at) (conj gs (min most (- n at)))]))
          [[[] []]]
          (map vector (groups grid ndims) max-groups)))

(defn- run-commands
  "Submit what (record! arena command-buffer) records, and wait for it."
  [{:keys [dev queue lock idle family portability?] :as state} record!]
  (let [{:keys [pool cb fence] :as r} (or (locking lock (let [r (peek @idle)] (when r (swap! idle pop)) r))
                                          (recorder dev family))
        submitted? (volatile! false)
        waited? (volatile! false)]
    (try
      (ffi/with-arena [a]
        (check! "vkResetCommandPool" (vk-reset-command-pool dev pool 0))
        ;; ONE_TIME_SUBMIT
        (check! "vkBeginCommandBuffer" (vk-begin cb (struct! a :u32 42 :ptr 0 :u32 1 :ptr 0)))
        (record! a cb)
        (check! "vkEndCommandBuffer" (vk-end cb))
        (let [fences (struct! a :u64 fence)
              info (struct! a :u32 4 :ptr 0 :u32 0 :ptr 0 :ptr 0 :u32 1 :ptr (struct! a :ptr cb) :u32 0 :ptr 0)]
          (check! "vkResetFences" (vk-reset-fences dev 1 fences))
          ;; a queue takes one caller at a time
          (started! state #(check! "vkQueueSubmit" (vk-submit queue 1 info fence)))
          (vreset! submitted? true)
          (try
            (check! "vkWaitForFences" (vk-wait dev 1 fences 1 0xffffffffffffffff))
            (vreset! waited? true)
            (finally
              ;; On MoltenVK, freeing queued buffers while an unawaited submit may
              ;; still be in flight risks VK_ERROR_DEVICE_LOST.
              (when (or @waited? (not portability?))
                (finished! state))))))
      (finally
        ;; Reuse the recorder unless it was submitted and wait failed (may still be in flight).
        (when (or (not @submitted?) @waited?)
          (locking lock (swap! idle conj r)))))
    nil))

(defn- submit [{:keys [layout max-groups] :as state} block items]
  (run-commands state
    (fn [a cb]
      (let [;; SHADER_WRITE to SHADER_READ | SHADER_WRITE, then to HOST_READ
            between (struct! a :u32 46 :ptr 0 :u32 0x40 :u32 0x60)
            after (struct! a :u32 46 :ptr 0 :u32 0x40 :u32 0x2000)
            push (ffi/alloc a spirv/push-size)]
        (dorun
         (map-indexed
          (fn [i {:keys [pipeline offset grid ndims]}]
            (when (pos? i) (vk-cmd-barrier cb 0x800 0x800 0 1 between 0 0 0 0))
            (vk-cmd-pipeline cb 1 (:state pipeline))
            (ffi/write push :uint64 (+ (:address block) offset))
            ;; the pieces of one kernel share no cell, so need no barrier
            (doseq [[from gs] (pieces grid ndims max-groups)]
              (dorun (map (fn [k at size] (ffi/write push :uint32 (* at size) (+ spirv/first-offset (* 4 k))))
                          (range 3) from (spirv/local-size ndims)))
              (vk-cmd-push cb layout 0x20 0 spirv/push-size push)
              (vk-cmd-dispatch cb (gs 0) (gs 1) (gs 2))))
          items))
        (vk-cmd-barrier cb 0x800 0x4000 0 1 after 0 0 0 0)))))

;; --- reading back ------------------------------------------------------------------------
;; Kernels run fastest over the device's own memory, which a driver may map
;; uncached: the CPU then reads it at a few hundred MB/s. So the device copies
;; what is read into memory the CPU caches, a piece at a time.

(def ^:private staging-size (* 4 1024 1024))

(defn- fetch
  "Call (f address offset n) with the address of a cached copy of each piece in turn
  of m's size bytes starting from byte from: n bytes, offset after the first.
  Answers false, having called nothing, when there is no cached memory to be had.
  cached: the memory types the CPU caches. staging: an atom with the buffer copied
  to, nil until there was memory for one."
  [{:keys [dev cached staging] :as state} m from size f]
  ;; one staging buffer, so one read at a time
  (locking staging
    (if-let [s (or @staging (when cached (reset! staging (alloc dev cached staging-size))))]
      (loop [offset 0]
        (if (< offset size)
          (let [n (min staging-size (- size offset))]
            (run-commands state
              (fn [a cb]
                ;; SHADER_WRITE to TRANSFER_READ, the copy, TRANSFER_WRITE to HOST_READ
                (vk-cmd-barrier cb 0x800 0x1000 0 1 (struct! a :u32 46 :ptr 0 :u32 0x40 :u32 0x800) 0 0 0 0)
                (vk-cmd-copy cb (:handle m) (:handle s) 1 (struct! a :u64 (+ (:offset m 0) from offset) :u64 0 :u64 n))
                (vk-cmd-barrier cb 0x1000 0x4000 0 1 (struct! a :u32 46 :ptr 0 :u32 0x1000 :u32 0x2000) 0 0 0 0)))
            (f (:ptr s) offset n)
            (recur (+ offset n)))
          true))
      false)))

(defn open
  "The Vulkan device to use, or nil where the machine has no Vulkan loader.
  Raises when it has one but no device that will do."
  []
  (when (some (fn [lib] (try (ffi/load-library lib) true (catch Throwable _ false)))
              (cond (mac?) ["libvulkan.1.dylib" "/opt/homebrew/lib/libvulkan.1.dylib" "/usr/local/lib/libvulkan.1.dylib"]
                    (str/starts-with? (str (System/getProperty "os.name")) "Windows") ["vulkan-1.dll"]
                    :else ["libvulkan.so.1" "libvulkan.so"]))
    (let [{:keys [pd family] :as chosen} (choose (physical-devices (instance)))
          dev (logical-device chosen)
          layout (ffi/with-arena [a]
                   (out! "vkCreatePipelineLayout" :uint64
                         #(vk-create-layout dev (struct! a :u32 30 :ptr 0 :u32 0 :u32 0 :ptr 0 :u32 1
                                                         :ptr (struct! a :u32 0x20 :u32 0 :u32 spirv/push-size))
                                            0 %)))
          types (memory-types pd)
          state {:dev dev :cached (seq (filter :cached? types)) :staging (atom nil) :family family :layout layout :max-groups (:max-groups chosen)
                 :lock (Object.) :idle (atom []) :running (atom 0) :waiting (atom [])
                 :portability? (extension? pd portability)
                 :queue (ffi/with-out [q :pointer] (vk-get-queue dev family 0 q) (ffi/read q :pointer))}]
      {:name (:name chosen)
       :backend :vulkan
       :lacks-bytes (when-not (:bytes? chosen) "storageBuffer8BitAccess")
       :alloc (fn [size] (alloc dev types size))
       :free (fn [m] (release! state m))
       :pipeline (fn [code] (pipeline dev layout code))
       :submit (fn [block items] (submit state block items))
       :fetch (fn [m from size f] (fetch state m from size f))})))
