;; clojure.edn — reading EDN data with the reader (host/chez/reader.ss), in its strict
;; grammar: it makes every value but a tagged element's, which opts have a say in.
(ns clojure.edn
  "Reading EDN data."
  (:refer-clojure :exclude [read read-string]))

(defn- element-maker
  "What makes the value of a tagged element, from its tag, a symbol, and the element: the
  tag's function in the :readers of opts, a built-in one, or the :default of opts."
  [opts]
  (fn [tag v]
    (if-let [reader (or (get (get opts :readers) tag) (get default-data-readers tag))]
      (reader v)
      (if-let [default (get opts :default)]
        (default tag v)
        (throw (RuntimeException. (str "No reader function for tag " tag)))))))

(defn read-string
  "Reads one object from the string s, nil when s is nil. The no-opts arity returns
  nil at end of input; with an opts map, :eof sets the value returned at end of input
  and its absence makes end-of-input an error."
  ([s] (read-string {:eof nil} s))
  ([opts s]
   (when s
     (__read-edn-string s (element-maker opts) (not (contains? opts :eof)) (get opts :eof)))))

(defn read
  "Reads the next object from stream, a java.io.PushbackReader or any other reader of
  jolt's, *in* by default. opts are read-string's: without an :eof the end of the input is
  an error."
  ([] (read *in*))
  ([stream] (read {} stream))
  ([opts stream]
   (__read-edn-from stream (element-maker opts) (not (contains? opts :eof)) (get opts :eof))))
