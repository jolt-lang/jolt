;;   Portions of this file are from Clojure's src/clj/clojure/uuid.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

(ns clojure.uuid)

(defn default-uuid-reader [form]
  {:pre [(string? form)]}
  (java.util.UUID/fromString form))
