(ns jolt.passes.types.impls
  "The fns a program gives each protocol method, read off its analyzed nodes: what
  the whole-program pass joins a method call's return type over, and whom a call of the
  method is for. A way of giving a method a fn that cannot be read here leaves the
  method unknown."
  (:require [jolt.ir :refer [reduce-ir-children]]
            [jolt.passes.types.kinds :as k]))

(defn- const-str [node]
  (when (and (= :const (get node :op)) (string? (get node :val))) (get node :val)))
(defn- const-strs
  "The strings of a vector literal of them, or nil."
  [node]
  (when (= :vector (get node :op))
    (let [ss (mapv const-str (get node :items))]
      (when (every? some? ss) ss))))

;; An impl is emitted as (register-(inline-)method TAG "Proto" "method" (fn ...)).
(defn register-impl-invoke?
  "Recognize a register-inline-method / register-method invoke node whose first
  three args are const strings and whose fn arg is a fn literal. Returns
  [type-name proto method fn-node] or nil. The one shared predicate — the
  backend and both inference paths use it so the checks can't drift."
  [node]
  (let [f (get node :fn) a (get node :args)]
    (when (and (= :var (get f :op)) (= "clojure.core" (get f :ns))
               (#{"register-inline-method" "register-method"} (get f :name))
               (= 4 (count a)))
      (let [[tc pc mc fc] a]
        (when (and (const-str tc) (const-str pc) (const-str mc) (= :fn (get fc :op)))
          [(const-str tc) (const-str pc) (const-str mc) fc])))))

;; ACC is {:impls {"Proto/method" [[who fn-node ns] ...]}, :unknown #{proto or
;; "Proto/method" ...}, :all-unknown? bool, :declared #{proto ...}, :ns that of the form
;; being read}. WHO an impl is for is the name of a type, :reified or nil for a computed one.
(defn- all-unknown [acc] (assoc acc :all-unknown? true))
(defn- unknown [acc k] (if k (update acc :unknown conj k) (all-unknown acc)))
(defn- impl [acc proto method who f]
  (let [k (str proto "/" method)]
    (if (= :fn (get f :op))
      (update-in acc [:impls k] (fnil conj []) [who f (get acc :ns)])
      (unknown acc k))))

(defn- registration [acc [tag proto method f :as args]]
  (let [p (const-str proto) m (const-str method)]
    (if (and p m (= 4 (count args)))
      (impl acc p m (const-str tag) f)
      (unknown acc p))))

;; (make-reified-at (load-time-value (reify-site-shape [[name ...] [proto ...] cls])) f ...)
;; does not say which protocol a name is of, so it is of each.
(defn- reified [acc [shape & fs]]
  (let [[names protos] (get (first (get (get shape :expr) :args)) :items)
        names (when names (const-strs names))
        protos (when protos (const-strs protos))]
    (if (and names protos (= (count names) (count fs)))
      (reduce (fn [acc [p m f]] (impl acc p m :reified f)) acc
              (for [p protos [m f] (map vector names fs)] [p m f]))
      (all-unknown acc))))

;; (extend type proto map proto map ...): the maps are not read.
(defn- extended [acc args]
  (reduce (fn [acc p]
            (if (= :var (get p :op))
              (let [k (str (get p :ns) "/" (get p :name))]
                (update (unknown acc k) :extended conj k))
              (all-unknown acc)))
          acc (take-nth 2 (rest args))))

(defn- proxied [acc args]
  (if-let [supers (when (= 4 (count args)) (const-strs (nth args 3)))]
    (reduce unknown acc supers)
    (all-unknown acc)))

(def ^:private givers
  {"clojure.core/register-method" registration
   "clojure.core/register-inline-method" registration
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
  (let [op (get node :op)
        acc (if (= :def op) (update acc :defs conj (str (get node :ns) "/" (get node :name))) acc)
        f (get node :fn)
        give (when (and (= :invoke op) (= :var (get f :op))) (var-giver f))]
    (cond
      give (reduce walk (give acc (get node :args)) (get node :args))
      ;; one of them used as a value
      (var-giver node) (all-unknown acc)
      :else (reduce-ir-children walk acc node))))

(defn method-impls
  "{\"Proto/method\" [[who fn-node ns] ...]} for each protocol method NODES give
  every fn of: one of a protocol they declare (another, clojure.core's say, has
  impls outside them), whose impls are all fn literals. WHO one is for is the name of a
  type, as written in the namespace NS, :reified, or nil where it is computed."
  [nodes]
  (let [{:keys [impls unknown declared extended defs all-unknown?]}
        (reduce (fn [acc node] (walk (assoc acc :ns (get node :fnsrc-ns)) node))
                {:impls {} :unknown #{} :declared #{} :extended #{} :defs #{} :all-unknown? false} nodes)
        proto (fn [k] (subs k 0 (.lastIndexOf ^String k "/")))
        aliased? (some (fn [k] (and (contains? defs k) (not (contains? declared k)))) extended)]
    (if (or all-unknown? aliased?)
      {}
      (into {} (remove (fn [[k _]] (let [p (proto k)]
                                     (or (unknown k) (unknown p) (not (declared p))))))
            impls))))

;; --- whom they are for -----------------------------------------------------------
(def ^:private non-nil (k/without k/all k/nil-kind))
(defn- simple-name [class] (subs class (inc (.lastIndexOf ^String class "."))))
(defn- instances
  "What the class is called that the namespace NS calls NM, if it is one of TAGS, the records
  and deftypes there are, or else the kinds an instance may be of. Another name can be that of
  anything: an import, an interface, a class a library makes."
  [nm ns tags]
  (let [local (str ns "." nm) host (k/class-named nm)]
    (cond (= "nil" nm) k/nil-kind
          (contains? tags local) local
          (contains? tags nm) nm
          (and host (not-any? (fn [tag] (= nm (simple-name tag))) tags)) (nth (get k/classes host) 0)
          :else non-nil)))

(defn receivers
  "Whom IMPLS, a method's in method-impls, are for, [mask tags]: the kinds any value of
  which has one, and those of TAGS, a set of every record's and deftype's, that do."
  [impls tags]
  (reduce (fn [[mask own] [who _ ns]]
            (let [them (case who nil k/all :reified (k/mask :object) (instances who ns tags))]
              (if (string? them) [mask (conj own them)] [(bit-or mask them) own])))
          [0 #{}] impls))
