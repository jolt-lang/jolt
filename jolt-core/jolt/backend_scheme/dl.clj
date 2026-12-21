;; Direct linking on the runtime spine (*compiler-options* {:direct-linking
;; true}): a fn def stamps its var with the return type its body proves, and a
;; call typed by that stamp is linked to the fn the def made (rt.ss
;; jolt-dl-mark! / jolt-dl-root, jolt.host/dl-mark). Comments rather than
;; docstrings: host/chez/emitted-heads-check.clj reads every string literal
;; here as emitted text.
(ns jolt.backend-scheme.dl
  (:require [jolt.host :refer [dl-mark]]
            [jolt.backend-scheme.names :refer [chez-str-lit dl-fqn]]
            [jolt.backend-scheme.session :refer [cur *dl-self*]]
            [jolt.backend-scheme.hoist :refer [hoist-load-time]]
            [jolt.backend-scheme.literals :refer [emit-quoted]]))

;; What a direct call to NS/NM with N args applies, given the callee's linked
;; binding BINDING-NM: the binding, which a later def, alter-var-root or
;; with-redefs writes through to (jolt#1009) -- except a call a form the runtime
;; spine compiles direct-linked makes to a fn whose def stamped the return type
;; the types pass gave this call (jolt.host/dl-mark, asked with the same
;; arguments there). That call is linked, as the caller loads, to the procedure
;; the def made, so no redefinition can hand it a value of another type; a JVM
;; caller that has run once stays on the class it linked the same way. Not the
;; def being compiled: a call to it from its own init reaches the binding, which
;; holds it once the def runs.
(defn call-target [ns nm n binding-nm]
  (let [m (when-not (or @(:direct-link? (cur)) (= (dl-fqn ns nm) (first *dl-self*)))
            (dl-mark nil ns nm n))]
    (if m
      (hoist-load-time
        (str "(jolt-dl-root (jolt-var " (chez-str-lit ns) " " (chez-str-lit nm) ") "
             (chez-str-lit (nth m 0)) ")"))
      binding-nm)))

;; LINKED, the emitted def-var-linked! of def NODE, stamping the var with the
;; return type its body proves when the runtime spine compiled it direct-linked
;; (jolt.passes :dl-ret, :dl-token).
(defn stamp-def [node linked]
  (if (and (:dl-ret node) (not @(:direct-link? (cur))))
    (str "(jolt-dl-mark! " linked " " (chez-str-lit (:dl-token node)) " "
         (emit-quoted (:dl-ret node)) ")")
    linked))
