(ns jolt-ffi-callback-var-test)

;; A callback over a VAR, the way babashka.ffi code writes it so C calls the
;; current definition after a redefinition: (ffi/callback arena #'f ...).

(require '[clojure.string :as str]
         '[jolt.ffi :as ffi])

(def failures (atom []))
(defmacro check [label expr]
  `(when-not (try ~expr (catch Throwable t# (println ~label "threw" (ex-message t#)) false))
     (swap! failures conj ~label)))

(defn sq [x] (* x x))
(defn shout [s] (count s))
(defn half [x] (float (/ x 2)))

(def call-int (ffi/pointer-fn [:int] :int))
(def call-string (ffi/pointer-fn [:string] :int))
(def call-float (ffi/pointer-fn [:float] :float))

(check "callback on a fn still works"
       (= 9 (call-int (ffi/callback (ffi/global-arena) sq [:int] :int) 3)))
(check "callback on a var calls the var's function"
       (= 9 (call-int (ffi/callback (ffi/global-arena) #'sq [:int] :int) 3)))
(check "foreign-callable on a var"
       (let [p (ffi/foreign-callable #'sq [:int] :int)]
         (try (= 16 (call-int p 4)) (finally (ffi/free-callable p)))))
(check "a var callback with a converted argument"
       (= 3 (call-string (ffi/callback (ffi/global-arena) #'shout [:string] :int) "abc")))
(check "a var callback with a float argument and result"
       (= 1.5 (double (call-float (ffi/callback (ffi/global-arena) #'half [:float] :float) (float 3)))))
(check "a :collect-safe var callback"
       (= 25 (call-int (ffi/callback (ffi/global-arena) #'sq [:int] :int :collect-safe) 5)))

(def follows (ffi/callback (ffi/global-arena) #'sq [:int] :int))
(def fixed (ffi/callback (ffi/global-arena) sq [:int] :int))
(defn sq [x] (* 10 x))
(check "a var callback follows the redefinition"
       (= 30 (call-int follows 3)))
(check "a fn callback keeps the function it was given"
       (= 9 (call-int fixed 3)))

;; what is callable without being a fn, and what is not callable at all
(defmulti sign (fn [x] (neg? x)))
(defmethod sign true [_] -1)
(defmethod sign false [_] 1)
(check "a multimethod" (= [-1 1] (let [p (ffi/callback (ffi/global-arena) sign [:int] :int)] [(call-int p -5) (call-int p 5)])))
(check "a map" (= 7 (call-int (ffi/callback (ffi/global-arena) {3 7} [:int] :int) 3)))
(check "a var through export!"
       (do (ffi/export! "jolt_callback_var_test" #'sq [:int] :int) true))

;; (in atoms, since a literal one is already a compile error)
(defn message [f] (try (f) nil (catch IllegalArgumentException e (ex-message e))))
(doseq [[label f] [["callback" #(ffi/callback (ffi/global-arena) @(atom 42) [:int] :int)]
                   ["foreign-callable" #(ffi/foreign-callable @(atom nil) [:int] :int)]
                   ["export!" #(ffi/export! "jolt_callback_var_bad" @(atom "f") [:int] :int)]]]
  (check (str label " over a value that cannot be called raises when it is built")
         (str/starts-with? (str (message f)) "jolt.ffi: a callback needs a function or a var, got ")))
(check "an option that is not :collect-safe does not compile"
       (str/includes? (str (try (eval '(jolt.ffi/foreign-callable inc [:int] :int :collect_safe))
                                (catch Throwable e (str (ex-message e) (some-> (ex-cause e) ex-message)))))
                      "only option is :collect-safe"))

;; a callback refused by its arena leaves nothing registered
(defn refused [arena f]                 ; what (f arena) raises, and the pointers released
  (let [release ffi/free-callable
        released (atom 0)]
    (with-redefs [ffi/free-callable (fn [p] (swap! released inc) (release p))]
      [(try (f arena) (catch Throwable e (ex-message e))) @released])))
(check "a closed arena refuses a callback before it makes one"
       (= ["jolt.ffi/callback: the arena is closed" 0]
          (refused (doto (ffi/confined-arena) ffi/close-arena)
                   #(ffi/callback % sq [:int] :int))))
(check "an arena that closes while a callback is made releases its pointer"
       (= ["jolt.ffi: the arena closed while this allocation was in flight" 1]
          (refused (ffi/confined-arena)
                   (fn [arena]
                     (ffi/__arena-callback arena
                       (fn [] (let [p (ffi/foreign-callable sq [:int] :int)]
                                (ffi/close-arena arena)
                                p)))))))

(when (seq @failures)
  (binding [*out* *err*]
    (println "jolt.ffi callback var failures:" @failures))
  (System/exit 1))
(println "jolt.ffi callback var: ok")
