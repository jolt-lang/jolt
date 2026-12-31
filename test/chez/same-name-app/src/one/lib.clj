;; one.lib and two.my-lib each define a type, a record, an interface and a protocol
;; of the same simple names, with other fields. app.core imports some from each.
(ns one.lib)

(definterface Ifc (im [x]))
(defprotocol P (pm [x]))
(defrecord Rec [a b] P (pm [_] [:one a]) Ifc (im [_ x] [:one x]))
(deftype Typ [a] P (pm [_] [:one-typ a]))
(defrecord Holder [^Rec r])
(defn rec [] (Rec. 1 2))
(defn reified [] (reify Ifc (im [_ x] [:one-reify x])))
(defn held [^Holder h] (:b (:r h)))

;; A class a macro names is the one its own namespace maps the name to, wherever
;; the form runs.
(defmacro make [x] `(Rec. ~x 0))
(defmacro make-new [x] `(new Rec ~x 0))
(defmacro create [m] `(Rec/create ~m))
(defmacro rec? [x] `(instance? Rec ~x))
(defmacro ifc? [x] `(instance? Ifc ~x))
(defmacro classes [] `[Rec Rec/1])
(defmacro hinted [x] `(let [r# ~(with-meta x {:tag `Rec})] (.-b r#)))
(defmacro extend-rec [p m] `(extend-type Rec ~p (~m [_#] :one-ext)))
(defmacro reifying [] `(reify Ifc (~'im [_# x#] [:mac x#])))
(defmacro defsub [n] `(defrecord ~n [q#] Ifc (~'im [_# x#] [:sub x#])))
(defn eval-here [form] (binding [*ns* (the-ns 'one.lib)] (eval form)))
