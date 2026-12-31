(ns jolt.passes.types.impls
  "The fns a program gives each protocol method, read off its analyzed nodes: what
  the whole-program pass joins a method call's return type over. A way of giving a
  method a fn that cannot be read here leaves the method unknown."
  (:require [jolt.ir :refer [reduce-ir-children]]))

(defn- const-str [node]
  (when (and (= :const (get node :op)) (string? (get node :val))) (get node :val)))
(defn- const-strs
  "The strings of a vector literal of them, or nil."
  [node]
  (when (= :vector (get node :op))
    (let [ss (mapv const-str (get node :items))]
      (when (every? some? ss) ss))))

;; A type's own impls are emitted one by one, (register-inline-method TAG "Proto"
;; "method" (fn ...)), and an extend form's together, (register-extension! TAG
;; "Proto" "method" (fn ...) "method" (fn ...) ...).
(defn registered-impls
  "The impls that NODE, a register-inline-method or register-extension! invoke, gives
  as fn literals, each [type-name proto method fn-node arg-index], or nil. The one
  shared predicate — the backend and both inference paths use it so the checks can't
  drift."
  [node]
  (let [f (get node :fn)]
    (when (and (= :invoke (get node :op)) (= :var (get f :op)) (= "clojure.core" (get f :ns))
               (#{"register-inline-method" "register-extension!"} (get f :name)))
      (let [a (get node :args) tn (const-str (first a)) pn (const-str (second a))]
        (when (and tn pn)
          (seq (keep (fn [i]
                       (let [m (const-str (nth a i)) fc (nth a (inc i))]
                         (when (and m (= :fn (get fc :op))) [tn pn m fc (inc i)])))
                     (range 2 (dec (count a)) 2))))))))

;; The type a registration names: a type's own body by its simple name, in the
;; namespace the form runs in, extend-type by its tag, "ns.Name".
(defn tag? [type-name] (>= (.indexOf ^String type-name ".") 0))
(defn impl-tag
  "The tag the impl of a registration that names TYPE-NAME in namespace NS is filed under."
  [ns type-name]
  (if (tag? type-name) type-name (str ns "." type-name)))

;; ACC is {:impls {"Proto/method" [[type-name fn-node] ...]}, :unknown #{proto or
;; "Proto/method" ...}, :all-unknown? bool, :declared #{proto ...}}.
(defn- all-unknown [acc] (assoc acc :all-unknown? true))
(defn- unknown [acc k] (if k (update acc :unknown conj k) (all-unknown acc)))
(defn- impl [acc proto method type-name f]
  (let [k (str proto "/" method)]
    (if (= :fn (get f :op))
      (update-in acc [:impls k] (fnil conj []) [type-name f])
      (unknown acc k))))

;; (register-(inline-method|extension!) tag proto method f method f ...). The type name
;; may be computed; it only types the receiver.
(defn- registration [acc [tag proto & impls]]
  (let [p (const-str proto)]
    (if (and p (even? (count impls)) (every? const-str (take-nth 2 impls)))
      (reduce (fn [acc [m f]] (impl acc p (const-str m) (const-str tag) f)) acc (partition 2 impls))
      (unknown acc p))))

;; (make-reified-at (load-time-value (reify-site-shape [[name ...] [proto ...] cls])) f ...)
;; does not say which protocol a name is of, so it is of each.
(defn- reified [acc [shape & fs]]
  (let [[names protos] (get (first (get (get shape :expr) :args)) :items)
        names (when names (const-strs names))
        protos (when protos (const-strs protos))]
    (if (and names protos (= (count names) (count fs)))
      (reduce (fn [acc [p m f]] (impl acc p m nil f)) acc
              (for [p protos [m f] (map vector names fs)] [p m f]))
      (all-unknown acc))))

;; (extend type proto map proto map ...): the maps are not read.
(defn- extended [acc args]
  (reduce (fn [acc p] (unknown acc (when (= :var (get p :op)) (str (get p :ns) "/" (get p :name)))))
          acc (take-nth 2 (rest args))))

(defn- proxied [acc args]
  (if-let [supers (when (= 4 (count args)) (const-strs (nth args 3)))]
    (reduce unknown acc supers)
    (all-unknown acc)))

(def ^:private givers
  {"clojure.core/register-inline-method" registration
   "clojure.core/register-extension!" registration
   "clojure.core/make-reified-at" reified
   "clojure.core/make-reified" (fn [acc _] (all-unknown acc))
   "clojure.core/extend" extended
   "jolt.host/make-proxy-in" proxied
   "clojure.core/register-protocol-methods!"
   (fn [acc args] (if-let [p (const-str (first args))] (update acc :declared conj p) acc))})

(defn- var-giver [node]
  (when (or (= :var (get node :op)) (= :the-var (get node :op)))
    (get givers (str (get node :ns) "/" (get node :name)))))

(defn- walk [acc node]
  (let [f (get node :fn)
        give (when (and (= :invoke (get node :op)) (= :var (get f :op))) (var-giver f))]
    (cond
      give (reduce walk (give acc (get node :args)) (get node :args))
      ;; one of them used as a value
      (var-giver node) (all-unknown acc)
      :else (reduce-ir-children walk acc node))))

(defn method-impls
  "{\"Proto/method\" [[type-name fn-node] ...]} for each protocol method NODES give
  every fn of: one of a protocol they declare (another, clojure.core's say, has
  impls outside them), whose impls are all fn literals. type-name is nil where the
  registration names no type."
  [nodes]
  (let [{:keys [impls unknown declared all-unknown?]}
        (reduce walk {:impls {} :unknown #{} :declared #{} :all-unknown? false} nodes)
        proto (fn [k] (subs k 0 (.lastIndexOf ^String k "/")))]
    (if all-unknown?
      {}
      (into {} (remove (fn [[k _]] (let [p (proto k)]
                                     (or (unknown k) (unknown p) (not (declared p))))))
            impls))))
