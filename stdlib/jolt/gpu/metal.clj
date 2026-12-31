(ns jolt.gpu.metal
  "The Metal device behind jolt.gpu on macOS, reached through the Objective-C
  runtime. See jolt.gpu/device for what a backend answers."
  (:require [clojure.string :as str]
            [jolt.ffi :as ffi]
            [jolt.scheme :as scm]))

(ffi/defcfn ^:private c-device "MTLCreateSystemDefaultDevice" [] :pointer)
(ffi/defcfn ^:private c-sel "sel_registerName" [:string] :pointer)
(ffi/defcfn ^:private c-class "objc_getClass" [:string] :pointer)
(ffi/defcfn ^:private pool-push "objc_autoreleasePoolPush" [] :pointer)
(ffi/defcfn ^:private pool-pop "objc_autoreleasePoolPop" [:pointer] :void)

;; objc_msgSend, once per shape of message
(ffi/defcfn ^:private send0 "objc_msgSend" [:pointer :pointer] :pointer)
(ffi/defcfn ^:private send-wait "objc_msgSend" [:pointer :pointer] :void :blocking)
(ffi/defcfn ^:private send-str "objc_msgSend" [:pointer :pointer :string] :pointer)
(ffi/defcfn ^:private get-str "objc_msgSend" [:pointer :pointer] :string)
(ffi/defcfn ^:private send1 "objc_msgSend" [:pointer :pointer :pointer] :pointer)
;; the two that compile a kernel take 0.1 s, in which other threads must be able
;; to collect garbage
(ffi/defcfn ^:private send2 "objc_msgSend" [:pointer :pointer :pointer :pointer] :pointer :blocking)
(ffi/defcfn ^:private send3 "objc_msgSend" [:pointer :pointer :pointer :pointer :pointer] :pointer :blocking)
(ffi/defcfn ^:private send-bool "objc_msgSend" [:pointer :pointer :uint8] :void)
(ffi/defcfn ^:private send-new-buffer "objc_msgSend" [:pointer :pointer :size_t :size_t] :pointer)
(ffi/defcfn ^:private send-set-buffer "objc_msgSend" [:pointer :pointer :pointer :size_t :size_t] :void)
(ffi/defcfn ^:private send-dispatch "objc_msgSend"
  [:pointer :pointer
   [:by-value [:struct [[:x :size_t] [:y :size_t] [:z :size_t]]]]
   [:by-value [:struct [[:x :size_t] [:y :size_t] [:z :size_t]]]]]
  :void)

;; a lookup takes longer than most of the messages sent, so what runs often looks
;; its selectors up beforehand
(def ^:private sel (memoize (fn [s] (c-sel s))))
(defn- ns-string [s] (send-str (c-class "NSString") (sel "stringWithUTF8String:") s))

(defn- pooled
  "f's answer, run inside an autorelease pool. A pool belongs to its OS thread,
  so the thread takes no interrupt (a fiber switch) until it is popped."
  [f]
  (scm/call "disable-interrupts")
  (try
    (let [p (pool-push)]
      (try (f) (finally (pool-pop p))))
    (finally (scm/call "enable-interrupts"))))

(defn- error-text [err]
  (if (ffi/null? err) "unknown error" (get-str (send0 err (sel "localizedDescription")) (sel "UTF8String"))))

(defn- pipeline [dev {:keys [msl]}]
  (pooled
   (fn []
     (ffi/with-out [err :pointer]
       (ffi/write err :pointer 0)
       (let [opts (send0 (send0 (c-class "MTLCompileOptions") (sel "alloc")) (sel "init"))
             ;; fast math assumes no NaN or infinity and reorders additions
             _ (send-bool opts (sel "setFastMathEnabled:") 0)
             lib (send3 dev (sel "newLibraryWithSource:options:error:") (ns-string msl) opts err)
             _ (send0 opts (sel "release"))
             _ (when (ffi/null? lib)
                 (throw (ex-info (str "jolt.gpu: Metal refused a kernel: " (error-text (ffi/read err :pointer)))
                                 {:source msl})))
             f (send1 lib (sel "newFunctionWithName:") (ns-string "kern"))
             p (send2 dev (sel "newComputePipelineStateWithFunction:error:") f err)]
         (send0 f (sel "release"))
         (send0 lib (sel "release"))
         (when (ffi/null? p)
           (throw (ex-info (str "jolt.gpu: Metal refused a kernel: " (error-text (ffi/read err :pointer)))
                           {:source msl})))
         {:state p
          :max (send0 p (sel "maxTotalThreadsPerThreadgroup"))
          :width (send0 p (sel "threadExecutionWidth"))})))))

(defn- group-size
  "The threadgroup for a grid: about 128 iterations. The most a pipeline allows
  (1024) leaves some of the GPU's cores without a group on grids of a few tens
  of thousands, which cost an n-body step over 16384 bodies 1.6x."
  [{:keys [max width]} [x _ _] ndims]
  (let [room (quot max width)]
    (case (long ndims)
      1 [(min max 128 x) 1 1]
      2 [width (min room 4) 1]
      (if (>= room 4) [width 2 2] [width 1 1]))))

(defn- write-size! [p [x y z]]
  (ffi/write p :size_t x 0) (ffi/write p :size_t y 8) (ffi/write p :size_t z 16))

(defn- submit
  "Run the dispatches in order; answers once the device is done."
  [queue block items]
  (let [cb (pooled
            (fn []
              (let [cb (send0 (send0 queue (sel "commandBuffer")) (sel "retain"))
                    ;; a serial encoder: each dispatch sees what those before it wrote
                    enc (send0 cb (sel "computeCommandEncoder"))
                    set-state (sel "setComputePipelineState:")
                    set-buffer (sel "setBuffer:offset:atIndex:")
                    dispatch (sel "dispatchThreads:threadsPerThreadgroup:")]
                (ffi/with-alloc [sizes 48]
                  (doseq [{:keys [pipeline offset buffers grid ndims]} items]
                    (send1 enc set-state (:state pipeline))
                    (send-set-buffer enc set-buffer (:handle block) offset 0)
                    (dorun (map-indexed (fn [i b] (send-set-buffer enc set-buffer (:handle b) (:offset b 0) (inc i))) buffers))
                    (write-size! sizes grid)
                    (write-size! (+ sizes 24) (group-size pipeline grid ndims))
                    (send-dispatch enc dispatch sizes (+ sizes 24))))
                (send0 enc (sel "endEncoding"))
                (send0 cb (sel "commit"))
                cb)))]
    (send-wait cb (sel "waitUntilCompleted"))
    (let [failure (pooled (fn []
                            ;; MTLCommandBufferStatusCompleted is 4
                            (when-not (= 4 (send0 cb (sel "status")))
                              (error-text (send0 cb (sel "error"))))))]
      (send0 cb (sel "release"))
      (when failure (throw (ex-info (str "jolt.gpu: the device stopped a kernel: " failure) {}))))))

(defn open
  "The system's Metal device, or nil where there is none."
  []
  (when (str/starts-with? (str (System/getProperty "os.name")) "Mac")
    (ffi/load-library "/usr/lib/libobjc.A.dylib")
    (ffi/load-library "/System/Library/Frameworks/Foundation.framework/Foundation")
    (ffi/load-library "/System/Library/Frameworks/Metal.framework/Metal")
    (let [dev (pooled c-device)]
      (when-not (ffi/null? dev)
        (let [queue (pooled #(send0 dev (sel "newCommandQueue")))
              new-buffer (sel "newBufferWithLength:options:") contents (sel "contents") release (sel "release")]
          {:name (pooled #(get-str (send0 dev (sel "name")) (sel "UTF8String")))
           :backend :metal
           :alloc (fn [size]
                    ;; options 0: storage the CPU and the GPU share
                    (pooled
                     #(let [b (send-new-buffer dev new-buffer size 0)]
                        (when-not (ffi/null? b) {:handle b :ptr (send0 b contents) :address 0}))))
           :free (fn [{:keys [handle]}] (pooled #(send0 handle release)))
           :pipeline (fn [code] (pipeline dev code))
           :submit (fn [block items] (submit queue block items))})))))
