(ns jolt.backend-scheme.try-catch
  "try/catch/finally for the Scheme back end: the body run in place under a
  one-shot escape on Chez (guard on Gambit), the catch handler with its trace
  slots put back, and the finally as a wind whose edges are masked against an
  interrupt's escape. The body, handler and finally are lowered through the
  `emit` the back end passes in."
  (:require [jolt.backend-scheme.names :refer [munge-name]]
            [jolt.backend-scheme.session
             :refer [*array-vecs* *dbg-scope* *site-call* *tail?* *trace-frame*
                     fresh-label target trace-frames? with-site]]))

;; A try's body runs in a closure of guard's or dynamic-wind's. Under debug
;; locals it is a tail region of its own, so its leaves keep the scope live there.
;; On Chez a catch or a finally runs its body IN PLACE (rt.ss jolt-guard and
;; jolt-wind-inline), so nothing erases the enclosing fn's frame and the body's
;; last call is an ordinary non-tail call: it is emitted as one, restoring the
;; site slot as it returns, or its stale tail pair would name the wrong frame
;; and line in the next trace. (Under guard and dynamic-wind the call into them
;; was the tail call, and the body's last call stood for the fn's exit.)
(defn- emit-try-body [emit node]
  (let [in-place? (and (or (:catch-sym node) (:finally node)) (not= :gambit (target)))]
    (binding [*tail?* (or (some? *dbg-scope*) (and *tail?* (not in-place?)))]
      (emit (:body node)))))

;; Chez names a lambda after its binding. These thunks contain the enclosing
;; fn's code, so keep its name when dynamic-wind replaces its physical frame.
;; A non-recursive let leaves self-calls in BODY bound to the original fn.
(defn- emit-finally-thunk [body]
  (let [f (str "(lambda () " body ")")]
    (if (and (trace-frames?) *trace-frame*)
      (str "(let ((" *trace-frame* " " f ")) " *trace-frame* ")")
      f)))

;; A catch's handler: binds the user's name to the unwrapped throwable, puts the
;; trace slots back, runs the catch body. The same text under Chez's one-shot
;; escape and Gambit's guard (emit-try).
(defn- emit-catch-handler [emit node raw cl ts to chez-slot]
  (let [cs (munge-name (:catch-sym node))]
    (str "(let ((" cs " (jolt-unwrap-throw " raw "))) "
         (if cl (str "(let ((" cl " (jolt-catch-enter!))) ") "")
         (cond ts (str "(set-virtual-register! 2 " ts ") (set-virtual-register! 12 " to ") ")
               chez-slot (str "(set-virtual-register! 2 " chez-slot ") ")
               :else "")
         "(let ((r " (binding [*array-vecs* (dissoc *array-vecs* cs raw)]
                      ;; debug locals: the handler body is a tail region.
                      ;; cs is the analyzer's; the user's name is a let
                      ;; inside, which records itself.
                      (binding [*tail?* (or (some? *dbg-scope*) *tail?*)]
                        (emit (:catch-body node)))) ")) "
         (if cl (str "(jolt-catch-leave! " cl ") ") "")
         "(jolt-catch-complete!) r)"
         (if cl ")" "")
         ")")))

;; A finally around CORE: the counted-lock mask edges emit-try describes, and on
;; Chez the body run in place (rt.ss jolt-wind-inline) where Gambit hands a thunk
;; to dynamic-wind (#1713).
(defn- emit-finally-wind [emit core fin]
  (let [lv (fresh-label "_wl$")
        r (fresh-label "_wr$")
        body (str "(set-virtual-register! 7 (fx- (virtual-register 7) 1))"
                  " (let ((" r " " core ")) (set-virtual-register! 7 (fx+ (virtual-register 7) 1)) " r ")")
        after (emit-finally-thunk
               (str "(if (fx> (virtual-register 7) " lv ") (set-virtual-register! 7 (fx- (virtual-register 7) 1)))"
                    " " (binding [*tail?* false] (emit fin))))]
    (str "(let ((" lv " (virtual-register 7))) (set-virtual-register! 7 (fx+ " lv " 1))"
         (if (= :gambit (target))
           (str " (dynamic-wind jolt-finally-in " (emit-finally-thunk body) " " after "))")
           (str " (jolt-wind-inline jolt-finally-in (begin " body ") " after "))")))))

;; try/catch/finally. throw raises a Chez condition wrapping the jolt value
;; (jolt-throw = Scheme `raise` of a &jolt-throw condition); catch lowers to
;; `guard`, whose raw binding is unwrapped via jolt-unwrap-throw so the catch var
;; receives the jolt value (preserving ex-data/ex-message and the backtrace
;; identity tag). finally lowers to `dynamic-wind`'s after-thunk, and runs on
;; success, on catch and on a real escape, but NOT while a fiber park is
;; unwinding. A park is not an exit — the computation resumes — so running the
;; finally there would close a file still in use. Every other escape, an
;; interrupt abort included, is an exit and still runs it.
;;
;; The park case is handled by the BEFORE-thunk, which is the shared marker
;; procedure jolt-finally-in (values.ss) rather than a fresh (lambda () #f) per
;; site. A park drops exactly the winders carrying that marker before it escapes
;; (fibers.ss jolt-park-winders), so the after-thunk below never runs on a park
;; and needs no guard of its own. It used to ask jolt-park-unwinding?, which
;; cost two procedure calls on every finally exit — and `binding` expands to a
;; try/finally, so every binding form paid it too.
;;
;; This is why the marker must be emitted by NAME and not inlined: the filter
;; recognises it with eq?.
;;
;; THIS IS ALSO THE ONLY dynamic-wind THE BACK END EMITS FOR A jolt FORM -- on
;; Chez spelled jolt-wind-inline, the same winder with the body run in place, and
;; a catch's jolt-guard pushes one too (rt.ss) -- and
;; that fact is load-bearing elsewhere. The cheap park in host/chez/java/sm.ss
;; escapes the whole winder chain above the carrier's base and resumes through
;; the fiber thunk, so it does not rewind: any wind between the CPS driver and a
;; rewritten park site would have its after-thunk fire mid-computation and its
;; before-thunk never run again. clojure.core.async's pass keeps that from
;; happening by treating `try` and `fn*` as opaque — `try` because of this clause,
;; and `fn*` NOT because it winds. A bare fn* emits a plain lambda, which is what
;; lets the pass wrap its own continuations around park sites; it is opaque because
;; the pass cannot see what the thunk is handed to, and a host form that takes one
;; winds around the call. Emitting a wind for anything else means adding that head
;; to sm-opaque in the same change, and run-gosm.ss section 1c fails if it does
;; not: it scans the emission for a rewritten park site inside a wind's extent. See
;; the invariant note at jolt-sm-park!.
;; Both keys optional.
;;
;; With tracing on, a catch also puts the site slots back as they were when the
;; try began. A non-tail call restores them when it returns, but a throw does not
;; return: what the throw and the calls it left behind stored would stay there, and
;; the next host fault would report the thrower as its innermost frame. On Chez the
;; slot holds the value the fn clause read at entry whenever the clause's own code
;; runs (lambda.clj site-entry), so the handler stores that, or 0 outside any fn,
;; with nothing read when the try begins; Gambit saves and restores both slots.
(defn emit-try [emit node]
  (let [chez-slot (when (and (:catch-sym node) (trace-frames?) (= :chez (target)))
                    (if *site-call*
                      (do (reset! *site-call* :site) "_sw$")
                      "0"))
        ts (when (and (:catch-sym node) (trace-frames?) (not chez-slot)) (fresh-label "_ts$"))
        to (when ts (fresh-label "_to$"))
        core (if (:catch-sym node)
               (let [raw (munge-name (:catch-raw-sym node))
                     ;; Snapshot the throwing line BEFORE the handler body runs:
                     ;; the body's own calls move the current line, so by the time
                     ;; it reaches .printStackTrace the line would be the handler's
                     ;; rather than the fault's. Saved and restored, so a nested
                     ;; catch cannot leave its throw's line behind for an outer
                     ;; handler that runs later. Only under tracing — with it off
                     ;; there are no line stores to snapshot.
                     cl (when (trace-frames?) (fresh-label "_cl$"))
                     ;; On Chez a one-shot escape where guard takes a full
                     ;; continuation, which costs in proportion to the stack
                     ;; depth at the try, around a body run in place (rt.ss
                     ;; jolt-guard-body, #1713); guard on Gambit
                     handler (emit-catch-handler emit node raw cl ts to chez-slot)
                     body (if (= :gambit (target))
                            (str "(guard (" raw " (else " handler ")) " (emit-try-body emit node) ")")
                            ;; Chez: a one-shot escape around the body run in place
                            ;; (rt.ss jolt-guard-body). The call/1cc call is written
                            ;; here, with the try's line marker, so the fn's frame
                            ;; that returns to it while the body runs has its line.
                            (let [k (fresh-label "_gk$") gr (fresh-label "_gr$")]
                              (str "(let ((" gr " " (with-site node (str "(call/1cc (lambda (" k ") (jolt-guard-body " k " " (emit-try-body emit node) ")))")) "))"
                                   " (if (jolt-caught? " gr ") (let ((" raw " (jolt-caught-val " gr "))) " handler ") " gr "))")))]
                 (if ts
                   (str "(let ((" ts " (virtual-register 2)) (" to " (virtual-register 12))) " body ")")
                   body))
               (emit-try-body emit node))]
    (if-let [fin (:finally node)]
      ;; The edges are masked against an interrupt's escape. run-interruptible
      ;; leaves its body by jumping out of a timer interrupt, and Chez checks for
      ;; one at the call into dynamic-wind (after binding's push-thread-bindings,
      ;; before the winder is up) and between the body's return and the
      ;; after-thunk (the winder already popped), so an escape there skipped the
      ;; finally. The counted-lock depth (virtual register 7, host/chez/locks.ss)
      ;; holds the escape off: raised before the wind, dropped as the body starts,
      ;; raised again as it returns and dropped as the finally starts, which then
      ;; runs unmasked and may park. The finally tells a normal exit from a raise
      ;; or an escape by the depth: only the normal exit left it above the level
      ;; at entry. Inline register ops and not the jolt-locks syntax, because the
      ;; emission is also eval'd where only procedures are bound (Gambit's eval
      ;; sees no shim macro, which is also why this says fx> and not fx>?).
      (emit-finally-wind emit core fin)
      core)))
