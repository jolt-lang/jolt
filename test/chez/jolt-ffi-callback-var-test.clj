(ns jolt-ffi-callback-var-test)

;; A callback over a VAR, the way babashka.ffi code writes it so C calls the
;; current definition after a redefinition: (ffi/callback arena #'f ...).

(require '[jolt.ffi :as ffi])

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

(when (seq @failures)
  (binding [*out* *err*]
    (println "jolt.ffi callback var failures:" @failures))
  (System/exit 1))
(println "jolt.ffi callback var: ok")
