;; Direct linking on the runtime spine (*compiler-options* {:direct-linking
;; true}): a fn def stamps its var with the return type its body proves, and a
;; call typed by that stamp is linked to the fn the def made (rt.ss
;; jolt-dl-mark! / jolt-dl-root, jolt.host/dl-mark). Comments rather than
;; docstrings: host/chez/emitted-heads-check.clj reads every string literal
;; here as emitted text.
(ns jolt.backend-scheme.dl
  (:require [jolt.backend-scheme.names :refer [chez-str-lit dl-fqn]]
            [jolt.backend-scheme.session :refer [cur *dl-self*]]
            [jolt.backend-scheme.hoist :refer [hoist-load-time]]
            [jolt.backend-scheme.literals :refer [emit-quoted]]))

;; What a direct call to NS/NM, the invoke NODE, applies, given the callee's
;; linked binding BINDING-NM: the binding, which a later def, alter-var-root or
;; with-redefs writes through to (jolt#1009) -- except a call the types pass typed
;; by the return type a def stamped (jolt.passes.types :dl-link, the stamp's
;; token). That call is linked, as the caller loads, to the procedure the def made
;; (rt.ss jolt-dl-root), so no redefinition can hand it a value of another type; a
;; JVM caller that has run once stays on the class it linked the same way. The
;; token is the one the types pass saw: if the var was stamped again since, the
;; load refuses rather than link a definition the call was not typed against. Not
;; the def being compiled: a call to it from its own init reaches the binding,
;; which holds it once the def runs.
(defn call-target [ns nm node binding-nm]
  (let [token (when-not (or @(:direct-link? (cur)) (= (dl-fqn ns nm) (first *dl-self*)))
                (:dl-link node))]
    (if token
      (hoist-load-time
        (str "(jolt-dl-root (jolt-var " (chez-str-lit ns) " " (chez-str-lit nm) ") "
             (chez-str-lit token) ")"))
      binding-nm)))

;; LINKED, the emitted def-var-linked! of def NODE, stamping the var with the
;; return type its body proves when the runtime spine compiled it direct-linked
;; (jolt.passes :dl-ret, :dl-token).
(defn stamp-def [node linked]
  (if (and (:dl-ret node) (not @(:direct-link? (cur))))
    (str "(jolt-dl-mark! " linked " " (chez-str-lit (:dl-token node)) " "
         (emit-quoted (:dl-ret node)) ")")
    linked))
