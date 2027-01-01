(ns jolt.backend-scheme.sentinel
  ;; Try/catch/finally emission and lexical sentinel-throw lowering for the
  ;; Scheme back end.
  ;;
  ;; On Chez, recognizes `(try BODY (catch C e (if (identical? e S) HANDLER (throw e))))`
  ;; where C is Exception or a catch-all Throwable/Object and `e` is unused in
  ;; HANDLER. Keeps `jolt-guard-body` intact so dynamic throws from callees,
  ;; lazy seqs, deftype methods, IIFEs, and non-throwable broad catches behave
  ;; identically. A lexical `(throw S)` at the result of BODY returns the private
  ;; marker directly. At other sites it takes a one-shot `call/1cc` escape.
  ;;
  ;; HANDLER is emitted once as a local thunk so nested tries stay O(N) in size.
  (:require [clojure.string :as str]
            [jolt.host :refer [var-dynamic?]]
            [jolt.analyzer.tree :as tree]
            [jolt.ir :as ir]
            [jolt.backend-scheme.names :refer [munge-name]]
            [jolt.backend-scheme.calls :refer [plain-call]]
            [jolt.backend-scheme.session :as session
             :refer [*array-vecs* *dbg-scope* *known-procs* *self-wrap*
                     *sentinel-catches* *site-call* *tail?* *trace-frame*
                     fresh-label target trace-frames? unsafe-prefix with-site]]))

(defn dissoc-names [sc names]
  (if (empty? sc)
    sc
    (apply dissoc sc (map (fn [n] [:local n]) names))))

(defn dissoc-locals [sc bindings]
  (dissoc-names sc (map first bindings)))

(defn- sentinel-key-of [expr]
  (when (map? expr)
    (case (:op expr)
      :var   (when-not (var-dynamic? nil (:ns expr) (:name expr))
               [:var (:ns expr) (:name expr)])
      :local [:local (:name expr)]
      nil)))

(defn- local-ref? [node nm]
  (and (map? node) (= :local (:op node)) (= nm (:name node))))

(defn- throw-of-local? [node nm]
  (and (map? node) (= :throw (:op node)) (local-ref? (:expr node) nm)))

(defn- shadows-name? [bindings nm]
  (boolean (some (fn [b] (= nm (nth b 0))) bindings)))

(defn- node-refs-local? [node nm]
  (if-not (map? node)
    false
    (case (:op node)
      :local (= nm (:name node))
      (:const :quote :regex :var :the-var :host :host-static :load-time-value) false
      (:let :loop)
      (let [bs (:bindings node)]
        (or (boolean (some (fn [b] (node-refs-local? (nth b 1) nm)) bs))
            (and (not (shadows-name? bs nm))
                 (node-refs-local? (:body node) nm))))
      :fn
      (boolean (some (fn [a]
                       (and (not (some (fn [p] (= nm p)) (:params a)))
                            (not= nm (:rest a))
                            (node-refs-local? (:body a) nm)))
                     (:arities node)))
      (ir/reduce-ir-children
        (fn [acc c] (if acc true (node-refs-local? c nm)))
        false
        node))))

(defn- extract-broad-class [node evar]
  (when (and (map? node) (= :invoke (:op node))
             (= :var (:op (:fn node)))
             (= "clojure.core" (:ns (:fn node)))
             (= "__catch-broad?" (:name (:fn node)))
             (= 2 (count (:args node)))
             (= :const (:op (nth (:args node) 0)))
             (local-ref? (nth (:args node) 1) evar))
    (:val (nth (:args node) 0))))

(defn- extract-catch-class [test-node evar]
  (when (and (map? test-node) (= :let (:op test-node))
             (= :if (:op (:body test-node))))
    (extract-broad-class (:else (:body test-node)) evar)))

(defn- match-identical-sentinel [test-node ue]
  (when (and (map? test-node) (= :invoke (:op test-node))
             (= :var (:op (:fn test-node)))
             (= "clojure.core" (:ns (:fn test-node)))
             (= "identical?" (:name (:fn test-node)))
             (= 2 (count (:args test-node))))
    (let [a0 (nth (:args test-node) 0)
          a1 (nth (:args test-node) 1)
          sn (cond (local-ref? a0 ue) a1
                   (local-ref? a1 ue) a0
                   :else nil)]
      (sentinel-key-of sn))))

(defn- unwrap-catch-class [cb evar]
  (if (and (map? cb) (= :if (:op cb)) (throw-of-local? (:else cb) evar))
    (when-let [c (extract-catch-class (:test cb) evar)]
      {:catch-class c :class-test (:test cb) :class-else (:else cb) :inner (:then cb)})
    {:catch-class nil :class-test nil :class-else nil :inner cb}))

(defn- unwrap-user-binding [inner evar]
  (if (and (map? inner) (= :let (:op inner))
           (= 1 (count (:bindings inner)))
           (local-ref? (nth (first (:bindings inner)) 1) evar))
    [(nth (first (:bindings inner)) 0) (:body inner)]
    [evar inner]))

(defn- sentinel-class-allowed? [cc]
  (or (nil? cc) (= cc "Exception") (= cc "java.lang.Exception")))

(defn- match-sentinel-if [if-node ue evar cls-info]
  (when (and (map? if-node) (= :if (:op if-node))
             (throw-of-local? (:else if-node) ue))
    (when-let [sk (match-identical-sentinel (:test if-node) ue)]
      (let [h (:then if-node)]
        (when (and (not (node-refs-local? h ue))
                   (or (= ue evar) (not (node-refs-local? h evar))))
          (assoc cls-info
                 :sentinel-key sk
                 :evar         evar
                 :user-e       ue
                 :ident-test   (:test if-node)
                 :ident-else   (:else if-node)
                 :handler      h))))))

(defn- match-sentinel-catch [node]
  (when (and (:catch-sym node)
             (not (:finally node))
             (= :chez (target))
             (not (session/debug-locals?))
             (not (session/keep-frames?)))
    (let [evar (:catch-sym node)]
      (when-let [cls-info (unwrap-catch-class (:catch-body node) evar)]
        (when (sentinel-class-allowed? (:catch-class cls-info))
          (let [[ue if-node] (unwrap-user-binding (:inner cls-info) evar)]
            (match-sentinel-if if-node ue evar cls-info)))))))

;; Does BODY hold a throw of the sentinel that the try can jump for? Only a
;; throw written in the try's own code counts: a fn body runs who knows when
;; (lambda.clj clears the table at every fn boundary), and a load-time-value's
;; expression is hoisted out to run as the unit loads, where the try's escape
;; continuation does not exist. A nested try with a catch takes its body's
;; throws itself; its handler and finally still run in this try's extent.
(defn- has-lexical-throw? [node sk]
  (if-not (map? node)
    false
    (case (:op node)
      (:const :quote :regex :local :var :the-var :host :host-static :fn :load-time-value) false
      :throw (or (= sk (sentinel-key-of (:expr node)))
                 (has-lexical-throw? (:expr node) sk))
      (:let :loop)
      (let [bs (:bindings node)]
        (or (boolean (some (fn [b] (has-lexical-throw? (nth b 1) sk)) bs))
            (and (not (and (= :local (first sk)) (shadows-name? bs (second sk))))
                 (has-lexical-throw? (:body node) sk))))
      :let-values
      (or (has-lexical-throw? (:init node) sk)
          (and (not (and (= :local (first sk)) (some (fn [n] (= n (second sk))) (:names node))))
               (has-lexical-throw? (:body node) sk)))
      :try
      (if-let [cs (:catch-sym node)]
        (or (and (not (and (= :local (first sk)) (= cs (second sk))))
                 (has-lexical-throw? (:catch-body node) sk))
            (has-lexical-throw? (:finally node) sk))
        (or (has-lexical-throw? (:body node) sk)
            (has-lexical-throw? (:finally node) sk)))
      (ir/reduce-ir-children
        (fn [acc c] (if acc true (has-lexical-throw? c sk)))
        false
        node))))

(defn- body-has-finally? [node]
  (if-not (map? node)
    false
    (case (:op node)
      (:const :quote :regex :local :var :the-var :host :host-static :fn :load-time-value) false
      :try (or (some? (:finally node))
               (body-has-finally? (:body node))
               (body-has-finally? (:catch-body node)))
      (ir/reduce-ir-children
        (fn [acc c] (if acc true (body-has-finally? c)))
        false
        node))))

;; ---------------------------------------------------------------------------
;; The lambdas of a try, and what they hold
;;
;; On Chez a catch's body runs in the lambda call/1cc takes (rt.ss jolt-guard-body)
;; and a finally in the winder's, where the reference writes both into the fn's code
;; and lets go of a local at its last use. While a call in such a lambda runs, the
;; frame holds the lambda if its code has anything the lambda captured still to read,
;; a constant or a var's cell among them, and with it all the lambda captured: the
;; head of the seq that (try (run! f rows) (g) (catch ...)) walks. So a local that a
;; call there may find dead is not captured: it comes in a box, which the code empties
;; as it starts, since it runs once. A local that the code's last call takes stays
;; captured. Nothing is read after that call, as the entry value of the site slot,
;; which the restore after a call reads, is read again from the slot and not from the
;; lambda (session.clj site-entry).

(defn- names-read [node]
  (if node (set (tree/emitted-free-names node)) #{}))

(defn- at-hand? [node]
  (contains? #{:const :quote :local :var :the-var :host-static :fn} (:op node)))

;; [before last]: the locals NODE reads ahead of the call in its result position, bar
;; the ones that call takes on the same path, and those it takes.
(defn- reads-by-last-call [node]
  (case (:op node)
    :if (let [[tb tl] (reads-by-last-call (:then node))
              [eb el] (reads-by-last-call (:else node))
              last (into tl el)]
          [(into (into tb eb) (remove last) (names-read (:test node))) last])
    :do (let [[before last] (reads-by-last-call (:ret node))]
          [(into before (remove last) (mapcat names-read (:statements node))) last])
    :let (let [bound (map first (:bindings node))
               [before last] (reads-by-last-call (:body node))
               last (reduce disj last bound)
               inits (names-read (assoc node :body {:op :const :val nil}))]
           [(into (reduce disj before bound) (remove last) inits) last])
    (:loop :let-values :try) [(names-read node) #{}]
    (if (at-hand? node)
      [#{} (names-read node)]
      (let [kids (ir/reduce-ir-children conj [] node)
            last (into #{} (mapcat names-read) (filter at-hand? kids))]
        [(into #{} (comp (mapcat names-read) (remove last)) (remove at-hand? kids)) last]))))

;; The Scheme names of the locals NODE's lambda takes from a box. KEPT are live for as
;; long as the lambda runs, and a fn's own name is a procedure Chez calls directly.
;; Under debug locals the scope chain holds every local anyway.
(defn- boxed-names [node kept]
  (when-not (or (= :gambit (target)) *dbg-scope* (session/debug-locals?))
    (->> (first (reads-by-last-call node))
         (remove kept)
         (map munge-name)
         (remove (fn [n] (contains? *known-procs* n)))
         sort)))

;; What a throw leaves in the site slot is put back to on Chez: the value it had as the
;; fn's clause began, or 0 outside any fn (emit-standard-try).
(defn- entry-site []
  (when (and (trace-frames?) (= :chez (target)))
    (if *site-call*
      (do (reset! *site-call* :site) "_sw$")
      "0")))

;; (WRAP CODE), whose lambda runs CODE, the text EMIT-CODE makes of NODE, once.
(defn- emit-run-once [emit-code node kept wrap]
  (let [names (boxed-names node kept)
        used  (when *site-call* (atom nil))
        code  (binding [*site-call* used] (emit-code))
        site  (when used @used)
        self  (when (= :self site) (:tok *self-wrap*))
        code  (if site
                (str "(let ((_sw$ " (if self (str "(" self "r)") "(virtual-register 2)") ")) " code ")")
                code)
        bx    (fresh-label "_bx$")
        each  (fn [g] (str/join " " (map-indexed g names)))
        code  (if (seq names)
                (str "(let (" (each (fn [i n] (str "(" n " (" (unsafe-prefix) "vector-ref " bx " " i "))"))) ") "
                     (each (fn [i _] (str "(" (unsafe-prefix) "vector-set! " bx " " i " #f)"))) " " code ")")
                code)]
    (when (and site (not= :site @*site-call*)) (reset! *site-call* site))
    (if (seq names)
      (str "(let ((" bx " (vector " (str/join " " names) "))) " (wrap code) ")")
      (wrap code))))

;; ---------------------------------------------------------------------------
;; Standard try/catch/finally emission

;; A try's body runs in a closure of guard's or dynamic-wind's. Under debug
;; locals it is a tail region of its own, so its leaves keep the scope live there.
;; On Chez a catch or a finally runs its body IN PLACE (rt.ss jolt-guard and
;; jolt-wind-inline), so nothing erases the enclosing fn's frame and the body's
;; last call is an ordinary non-tail call: it is emitted as one, restoring the
;; site slot as it returns, or its stale tail pair would name the wrong frame
;; and line in the next trace. (Under guard and dynamic-wind the call into them
;; was the tail call, and the body's last call stood for the fn's exit.)
(defn- emit-try-body [emit node]
  (let [in-place? (and (or (:catch-sym node) (:finally node))
                       (not= :gambit (session/target)))]
    (binding [*tail?* (or (some? *dbg-scope*) (and *tail?* (not in-place?)))]
      (emit (:body node)))))

;; Chez names a lambda after its binding. These thunks contain the enclosing
;; fn's code, so keep its name when dynamic-wind replaces its physical frame,
;; or when a sentinel try's handler runs as a thunk of its own.
;; A non-recursive let leaves self-calls in BODY bound to the original fn.
(defn- emit-named-thunk [body]
  (let [f (str "(lambda () " body ")")]
    (if *trace-frame*
      (str "(let ((" *trace-frame* " " f ")) " *trace-frame* ")")
      f)))

(defn- emit-finally-thunk [body]
  (if (trace-frames?)
    (emit-named-thunk body)
    (str "(lambda () " body ")")))

;; A catch's handler: binds the user's name to the unwrapped throwable, puts the
;; trace slots back, runs the catch body. The same text under Chez's one-shot
;; escape and Gambit's guard (emit-standard-try).
(defn- emit-catch-handler [emit node {:keys [cs raw cl ts to chez-slot]}]
  (str "(let ((" (munge-name cs) " (jolt-unwrap-throw " raw "))) "
       (if cl (str "(let ((" cl " (jolt-catch-enter!))) ") "")
       (cond ts (str "(set-virtual-register! 2 " ts ") (set-virtual-register! 12 " to ") ")
             chez-slot (str "(set-virtual-register! 2 " chez-slot ") ")
             :else "")
       "(let ((r " (binding [*array-vecs* (dissoc *array-vecs* (munge-name cs) raw)
                             *sentinel-catches* (dissoc *sentinel-catches* [:local cs])
                             *tail?* (or (some? *dbg-scope*) *tail?*)]
                    (emit (:catch-body node))) ")) "
       (if cl (str "(jolt-catch-leave! " cl ") ") "")
       "(jolt-catch-complete!) r)"
       (if cl ")" "")
       ")"))

;; A finally around CORE: the counted-lock mask edges emit-standard-try
;; describes, and on Chez the body run in place (rt.ss jolt-wind-inline) where
;; Gambit hands a thunk to dynamic-wind (#1713). A throw or an escape, which left the
;; depth as it was, also left its own pair in the site slot.
(defn- emit-finally-wind [emit core fin]
  (let [lv    (fresh-label "_wl$")
        slot  (entry-site)
        r     (fresh-label "_wr$")
        body  (str "(set-virtual-register! 7 (fx- (virtual-register 7) 1))"
                   " (let ((" r " " core ")) (set-virtual-register! 7 (fx+ (virtual-register 7) 1)) " r ")")
        after (emit-run-once
                (fn [] (binding [*tail?* false] (emit fin))) fin #{}
                (fn [code]
                  (emit-finally-thunk
                    (str "(if (fx> (virtual-register 7) " lv ") (set-virtual-register! 7 (fx- (virtual-register 7) 1))"
                         (if slot (str " (set-virtual-register! 2 " slot ")") "") ")"
                         " " code))))]
    (str "(let ((" lv " (virtual-register 7))) (set-virtual-register! 7 (fx+ " lv " 1))"
         (if (= :gambit (session/target))
           (str " (dynamic-wind jolt-finally-in " (emit-finally-thunk body) " " after "))")
           (str " (jolt-wind-inline jolt-finally-in (begin " body ") " after "))")))))

;; What the handler or the finally reads is live for as long as a catch's body runs.
(defn- read-past-body [node]
  (into (disj (names-read (:catch-body node)) (:catch-sym node)) (names-read (:finally node))))

;; A catch's body under the one-shot escape K, where guard takes a full continuation,
;; which costs in proportion to the stack depth at the try (rt.ss jolt-guard-body,
;; #1713). The call/1cc call is written here, with the try's line marker, so the fn's
;; frame that returns to it while the body runs has its line.
(defn- emit-guarded-body [emit node k]
  (emit-run-once
    (fn [] (emit-try-body emit node)) (:body node) (read-past-body node)
    (fn [code] (with-site node (str "(call/1cc (lambda (" k ") (jolt-guard-body " k " " code ")))")))))

;; ---------------------------------------------------------------------------
;; Deduplicated Path C sentinel-try emission

;; A marker can travel only along the result of the guarded expression, never
;; into a test, an initializer, a call or a discarded statement. A nested
;; sentinel try forwards this position to its handler, which runs outside its
;; own guard. Its body gets a fresh result position for its own sentinel.
(defn- mark-sentinel-result [node]
  (case (:op node)
    :if (-> node
            (update :then mark-sentinel-result)
            (update :else mark-sentinel-result))
    :do (update node :ret mark-sentinel-result)
    :let (update node :body mark-sentinel-result)
    (:try :throw) (assoc node :sentinel-result? true)
    node))

(defn- emit-catch-thunk-body
  [emit {:keys [evar user-e class-test class-else ident-test ident-else]} thunk-lbl]
  (let [emit-inner (fn []
                     (let [ident-t (binding [*tail?* false] (emit ident-test))
                           ident-e (emit ident-else)]
                       (str "(if (jolt-truthy? " ident-t ") (" thunk-lbl ") " ident-e ")")))
        bound (if (= user-e evar)
                (emit-inner)
                (str "(let ((" (munge-name user-e) " " (munge-name evar) ")) "
                     (session/with-shadowed [user-e]
                       #(binding [*array-vecs* (dissoc *array-vecs* (munge-name user-e))]
                          (emit-inner)))
                     ")"))]
    (if class-test
      (str "(if (jolt-truthy? " (binding [*tail?* false] (emit class-test)) ") "
           bound " " (emit class-else) ")")
      bound)))

(defn- emit-sentinel-full-handler [emit node sc-match {:keys [thunk-lbl raw cl chez-slot]}]
  (let [cs   (munge-name (:catch-sym node))
        body (binding [*array-vecs* (dissoc *array-vecs* cs raw)
                       *sentinel-catches* {}]
               (emit-catch-thunk-body emit sc-match thunk-lbl))]
    (str "(let ((" cs " (jolt-unwrap-throw " raw "))) "
         (if cl (str "(let ((" cl " (jolt-catch-enter!))) ") "")
         (if chez-slot (str "(set-virtual-register! 2 " chez-slot ") ") "")
         "(let ((r " body ")) "
         (if cl (str "(jolt-catch-leave! " cl ") ") "")
         "(jolt-catch-complete!) r)"
         (if cl ")" "")
         ")")))

(defn- emit-sentinel-try [emit node sc-match]
  (let [{:keys [sentinel-key catch-class handler]} sc-match
        chez-slot (entry-site)
        cl        (when (trace-frames?) (fresh-label "_cl$"))
        raw       (munge-name (:catch-raw-sym node))
        sh        (fresh-label "_sh$")
        k         (fresh-label "_gk$")
        gr        (fresh-label "_gr$")
        h-str     (emit (if (:sentinel-result? node) (mark-sentinel-result handler) handler))
        full-h    (emit-sentinel-full-handler emit node sc-match
                                              {:thunk-lbl sh :raw raw :cl cl :chez-slot chez-slot})
        fast-h    (str "(begin "
                       (if chez-slot (str "(set-virtual-register! 2 " chez-slot ") ") "")
                       "(jolt-catch-complete!) (" sh "))")
        guarded   (binding [*sentinel-catches* {sentinel-key {:k k :catch-class catch-class}}]
                    (emit-guarded-body emit (update node :body mark-sentinel-result) k))]
    (str "(let ((" sh " " (emit-named-thunk h-str) ")) "
         "(let ((" gr " " guarded ")) "
         "(if (eq? " gr " jolt-lex-bt) " fast-h
         " (if (jolt-caught? " gr ") (let ((" raw " (jolt-caught-val " gr "))) " full-h ") " gr "))))")))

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
;; runs (session.clj site-entry), so the handler stores that, or 0 outside any fn,
;; with nothing read when the try begins; Gambit saves and restores both slots.
(defn- emit-standard-try [emit node]
  (let [chez-slot (when (:catch-sym node) (entry-site))
        ts   (when (and (:catch-sym node) (trace-frames?) (not chez-slot)) (fresh-label "_ts$"))
        to   (when ts (fresh-label "_to$"))
        core (if-let [cs (:catch-sym node)]
               (let [raw     (munge-name (:catch-raw-sym node))
                     ;; Snapshot the throwing line BEFORE the handler body runs:
                     ;; the body's own calls move the current line, so by the time
                     ;; it reaches .printStackTrace the line would be the handler's
                     ;; rather than the fault's. Saved and restored, so a nested
                     ;; catch cannot leave its throw's line behind for an outer
                     ;; handler that runs later. Only under tracing — with it off
                     ;; there are no line stores to snapshot.
                     cl      (when (trace-frames?) (fresh-label "_cl$"))
                     handler (emit-catch-handler emit node {:cs cs :raw raw :cl cl
                                                            :ts ts :to to :chez-slot chez-slot})
                     body    (binding [*sentinel-catches* {}]
                               (if (= :gambit (session/target))
                                 (str "(guard (" raw " (else " handler ")) " (emit-try-body emit node) ")")
                                 (let [k (fresh-label "_gk$") gr (fresh-label "_gr$")]
                                   (str "(let ((" gr " " (emit-guarded-body emit node k) "))"
                                        " (if (jolt-caught? " gr ") (let ((" raw " (jolt-caught-val " gr "))) " handler ") " gr "))"))))]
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

(defn- pop-thread-bindings-node? [node]
  (when (map? node)
    (let [n (if (and (= :do (:op node)) (empty? (:statements node))) (:ret node) node)]
      (and (= :invoke (:op n))
           (empty? (:args n))
           (let [f (:fn n)]
             (and (= :var (:op f))
                  (= "clojure.core" (:ns f))
                  (= "pop-thread-bindings" (:name f))))))))

(defn- push-binding-kind [node]
  (when (and (map? node) (= :invoke (:op node)))
    (let [f (:fn node)
          args (:args node)]
      (when (= :var (:op f))
        (cond
          (and (= "jolt.host" (:ns f)) (= "push-binding1!" (:name f)) (= 2 (count args)))
          [:single args]
          (and (= "clojure.core" (:ns f)) (= "push-thread-bindings" (:name f)) (= 1 (count args)))
          [:frame args]
          :else nil)))))

;; Emit a (:do [..., (push-binding1! cell val)|(push-thread-bindings frame)]
;;             (try BODY (finally (pop-thread-bindings)))) on Chez with vreg 7
;; raised across both the push->winder edge and the pop, keeping BODY inline
;; with no extra fn* or frame change. Returns nil when NODE is not that shape.
(defn emit-masked-binding-do [emit node]
  (when (not= :gambit (target))
    (let [stmts (:statements node)
          ret   (:ret node)]
      (when (and (seq stmts)
                 (= :try (:op ret))
                 (nil? (:catch-sym ret))
                 (pop-thread-bindings-node? (:finally ret)))
        (let [sv (vec stmts)]
          (when-let [[kind args] (push-binding-kind (peek sv))]
            (let [pre    (pop sv)
                  pre-s  (when (seq pre)
                           (binding [*tail?* false] (str/join " " (mapv emit pre))))
                  lv     (fresh-label "_wl$")
                  slot   (entry-site)
                  r      (fresh-label "_wr$")
                  core   (emit-try-body emit ret)
                  after  (emit-finally-thunk
                           (str (if slot (str "(if (not (fx> (virtual-register 7) " lv ")) (set-virtual-register! 2 " slot ")) ") "")
                                "(jolt-pop-thread-bindings/masked! " lv ")"))
                  wind   (str "(jolt-wind-inline jolt-finally-in (begin"
                              " (set-virtual-register! 7 (fx- (virtual-register 7) 1))"
                              " (let ((" r " " core ")) (set-virtual-register! 7 (fx+ (virtual-register 7) 1)) " r "))"
                              " " after ")")
                  block  (if (= kind :single)
                           (let [c  (fresh-label "_bc$")
                                 v  (fresh-label "_bv$")
                                 cs (binding [*tail?* false] (emit (nth args 0)))
                                 vs (binding [*tail?* false] (emit (nth args 1)))]
                             (str "(let* ((" c " " cs ") (" v " " vs "))"
                                  " (dyn-check-push " c " " v ")"
                                  " (let ((" lv " (virtual-register 7)))"
                                  " (set-virtual-register! 7 (fx+ " lv " 1))"
                                  " (dyn-push-frame! (list (cons " c " " v ")))"
                                  " " wind "))"))
                           (let [bp (fresh-label "_bp$")
                                 fs (binding [*tail?* false] (emit (nth args 0)))]
                             (str "(let ((" bp " (thread-binding-pairs " fs ")))"
                                  " (let ((" lv " (virtual-register 7)))"
                                  " (set-virtual-register! 7 (fx+ " lv " 1))"
                                  " (dyn-push-frame! " bp ")"
                                  " " wind "))")))]
              (if pre-s
                (str "(begin " pre-s " " block ")")
                block))))))))

(defn emit-try-node [emit node]
  (if-let [sc-match (match-sentinel-catch node)]
    (let [sk (:sentinel-key sc-match)
          b  (:body node)]
      (if (and (has-lexical-throw? b sk)
               (not (and (= :var (first sk)) (body-has-finally? b))))
        (emit-sentinel-try emit node sc-match)
        (emit-standard-try emit node)))
    (emit-standard-try emit node)))

(defn emit-sentinel-throw [emit node]
  (when-let [{:keys [k catch-class]} (and (seq *sentinel-catches*)
                                          (get *sentinel-catches* (sentinel-key-of (:expr node))))]
    (let [sv   (fresh-label "_sv$")
          e    (binding [*tail?* false] (emit (:expr node)))
          miss (if (:sentinel-result? node) "jolt-lex-bt" (str "(" k " jolt-lex-bt)"))
          fall (plain-call "jolt-throw" [sv])]
      (if (nil? catch-class)
        (str "(let ((" sv " " e ")) (if (eq? " sv " jolt-nil) " fall " " miss "))")
        (str "(let ((" sv " " e ")) (if (jolt-sentinel-exception? " sv ") " miss " " fall "))")))))
