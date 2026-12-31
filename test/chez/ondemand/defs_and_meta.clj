(ns ondemand.defs-and-meta)

(declare later-fn)

(def no-init-v)
(def plain-v 123)
(def doc-v "a documented var" 456)
(def ^:private ^{:custom :yes} meta-v "meta doc" [1 2 3])

(defn call-later [x] (later-fn x))

(defn add-one
  "Adds 1 to x."
  {:tag-a 1}
  [x]
  (+ x 1))

(defn multi-meta
  "Multi-arity with trailing attr map."
  {:pre-attr :ok}
  ([x] (+ x 10))
  ([x y] (+ x y))
  {:post-attr :also-ok})

(defn- helper
  "Private helper."
  [x]
  (* x 2))

(defn later-fn [x] (helper (add-one x)))

(println "bounds" (bound? #'no-init-v) (bound? #'plain-v) (bound? #'doc-v))
(println "vals" plain-v doc-v meta-v (call-later 5) (multi-meta 4) (multi-meta 4 5))

(let [m-doc (meta #'doc-v)
      m-meta (meta #'meta-v)
      m-add (meta #'add-one)
      m-multi (meta #'multi-meta)
      m-priv (meta #'helper)]
  (println "doc-v" (:doc m-doc))
  (println "meta-v" (:private m-meta) (:custom m-meta) (:doc m-meta))
  (println "add-one" (:doc m-add) (:tag-a m-add) (:arglists m-add))
  (println "multi-meta" (:doc m-multi) (:pre-attr m-multi) (:post-attr m-multi) (:arglists m-multi))
  (println "helper" (:private m-priv) (:doc m-priv) (:arglists m-priv)))

;; a literal's metadata is evaluated, and a quoted one's is not
(let [x 5]
  (println "literals" (map #(:a (meta %)) [^{:a (inc x)} [] ^{:a (inc x)} {} ^{:a (inc x)} #{} ^{:a (inc x)} ()])
           (:a (meta '^{:a (inc x)} ())) (identical? () ())))
