(ns jolt.backend-scheme.sentinel
  ;; Try/catch/finally emission and lexical sentinel-throw lowering for the
  ;; Scheme back end.
  ;;
  ;; On Chez, recognizes `(try BODY (catch C e (if (identical? e S) HANDLER (throw e))))`
  ;; where C is Exception or a catch-all Throwable/Object and `e` is unused in
  ;; HANDLER. Keeps `jolt-guard-body` intact so dynamic throws from callees,
  ;; lazy seqs, deftype methods, IIFEs, and non-throwable broad catches behave
  ;; identically, while lowering lexical `(throw S)` inside BODY to a direct
  ;; one-shot `call/1cc` escape `(_gk$ jolt-lex-bt)`, bypassing `jolt-throw`'s
  ;; multi-shot `call/cc` backtrace capture.
  ;;
  ;; HANDLER is emitted once as a local thunk so nested tries stay O(N) in size.
  (:require [jolt.host :refer [var-dynamic?]]
            [jolt.ir :as ir]
            [jolt.backend-scheme.names :refer [munge-name]]
            [jolt.backend-scheme.calls :refer [plain-call]]
            [jolt.backend-scheme.session :as session
             :refer [*array-vecs* *dbg-scope* *sentinel-catches* *site-call*
                     *tail?* *trace-frame* fresh-label target trace-frames?
                     with-site]]))

(defn dissoc-locals [sc bindings]
  (if (empty? sc)
    sc
    (apply dissoc sc (map (fn [b] [:local (nth b 0)]) bindings))))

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
      (:const :quote :regex :var :the-var :host :host-static) false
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

(defn- has-lexical-throw? [node sk]
  (if-not (map? node)
    false
    (case (:op node)
      (:const :quote :regex :local :var :the-var :host :host-static :fn) false
      :throw (or (= sk (sentinel-key-of (:expr node)))
                 (has-lexical-throw? (:expr node) sk))
      (:let :loop)
      (let [bs (:bindings node)]
        (or (boolean (some (fn [b] (has-lexical-throw? (nth b 1) sk)) bs))
            (and (not (and (= :local (first sk)) (shadows-name? bs (second sk))))
                 (has-lexical-throw? (:body node) sk))))
      :try
      (if (:catch-sym node)
        (or (has-lexical-throw? (:catch-body node) sk)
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
      (:const :quote :regex :local :var :the-var :host :host-static :fn) false
      :try (or (some? (:finally node))
               (body-has-finally? (:body node))
               (body-has-finally? (:catch-body node)))
      (ir/reduce-ir-children
        (fn [acc c] (if acc true (body-has-finally? c)))
        false
        node))))

;; ---------------------------------------------------------------------------
;; Standard try/catch/finally emission

(defn- emit-try-body [emit node]
  (let [in-place? (and (or (:catch-sym node) (:finally node))
                       (not= :gambit (session/target)))]
    (binding [*tail?* (or (some? *dbg-scope*) (and *tail?* (not in-place?)))]
      (emit (:body node)))))

(defn- emit-named-thunk [body]
  (let [f (str "(lambda () " body ")")]
    (if *trace-frame*
      (str "(let ((" *trace-frame* " " f ")) " *trace-frame* ")")
      f)))

(defn- emit-finally-thunk [body]
  (if (trace-frames?)
    (emit-named-thunk body)
    (str "(lambda () " body ")")))

(defn- emit-catch-handler [emit node {:keys [cs raw cl ts to chez-slot]}]
  (str "(let ((" (munge-name cs) " (jolt-unwrap-throw " raw "))) "
       (if cl (str "(let ((" cl " (jolt-catch-enter!))) ") "")
       (cond ts (str "(set-virtual-register! 2 " ts ") (set-virtual-register! 12 " to ") ")
             chez-slot (str "(set-virtual-register! 2 " chez-slot ") ")
             :else "")
       "(let ((r " (binding [*array-vecs* (dissoc *array-vecs* (munge-name cs) raw)
                             *tail?* (or (some? *dbg-scope*) *tail?*)]
                    (emit (:catch-body node))) ")) "
       (if cl (str "(jolt-catch-leave! " cl ") ") "")
       "(jolt-catch-complete!) r)"
       (if cl ")" "")
       ")"))

(defn- emit-finally-wind [emit core fin]
  (let [lv    (fresh-label "_wl$")
        r     (fresh-label "_wr$")
        body  (str "(set-virtual-register! 7 (fx- (virtual-register 7) 1))"
                   " (let ((" r " " core ")) (set-virtual-register! 7 (fx+ (virtual-register 7) 1)) " r ")")
        after (emit-finally-thunk
                (str "(if (fx> (virtual-register 7) " lv ") (set-virtual-register! 7 (fx- (virtual-register 7) 1)))"
                     " " (binding [*tail?* false] (emit fin))))]
    (str "(let ((" lv " (virtual-register 7))) (set-virtual-register! 7 (fx+ " lv " 1))"
         (if (= :gambit (session/target))
           (str " (dynamic-wind jolt-finally-in " (emit-finally-thunk body) " " after "))")
           (str " (jolt-wind-inline jolt-finally-in (begin " body ") " after "))")))))

;; ---------------------------------------------------------------------------
;; Deduplicated Path C sentinel-try emission

(defn- emit-catch-thunk-body
  [emit {:keys [evar user-e class-test class-else ident-test ident-else]} thunk-lbl]
  (let [ident-t (binding [*tail?* false] (emit ident-test))
        ident-e (emit ident-else)
        inner   (str "(if (jolt-truthy? " ident-t ") (" thunk-lbl ") " ident-e ")")
        bound   (if (= user-e evar)
                  inner
                  (str "(let ((" (munge-name user-e) " " (munge-name evar) ")) " inner ")"))]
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
        chez-slot (when (trace-frames?)
                    (if *site-call*
                      (do (reset! *site-call* :site) "_sw$")
                      "0"))
        cl        (when (trace-frames?) (fresh-label "_cl$"))
        raw       (munge-name (:catch-raw-sym node))
        sh        (fresh-label "_sh$")
        k         (fresh-label "_gk$")
        gr        (fresh-label "_gr$")
        h-str     (emit handler)
        full-h    (emit-sentinel-full-handler emit node sc-match
                                              {:thunk-lbl sh :raw raw :cl cl :chez-slot chez-slot})
        fast-h    (str "(begin "
                       (if chez-slot (str "(set-virtual-register! 2 " chez-slot ") ") "")
                       "(jolt-catch-complete!) (" sh "))")
        b-str     (binding [*sentinel-catches* {sentinel-key {:k k :catch-class catch-class}}]
                    (emit-try-body emit node))]
    (str "(let ((" sh " " (emit-named-thunk h-str) ")) "
         "(let ((" gr " " (with-site node (str "(call/1cc (lambda (" k ") (jolt-guard-body " k " " b-str ")))")) ")) "
         "(if (eq? " gr " jolt-lex-bt) " fast-h
         " (if (jolt-caught? " gr ") (let ((" raw " (jolt-caught-val " gr "))) " full-h ") " gr "))))")))

(defn- emit-standard-try [emit node]
  (let [chez-slot (when (and (:catch-sym node) (trace-frames?) (= :chez (target)))
                    (if *site-call*
                      (do (reset! *site-call* :site) "_sw$")
                      "0"))
        ts   (when (and (:catch-sym node) (trace-frames?) (not chez-slot)) (fresh-label "_ts$"))
        to   (when ts (fresh-label "_to$"))
        core (if-let [cs (:catch-sym node)]
               (let [raw     (munge-name (:catch-raw-sym node))
                     cl      (when (trace-frames?) (fresh-label "_cl$"))
                     handler (emit-catch-handler emit node {:cs cs :raw raw :cl cl
                                                            :ts ts :to to :chez-slot chez-slot})
                     b-str   (binding [*sentinel-catches* {}] (emit-try-body emit node))
                     body    (if (= :gambit (session/target))
                               (str "(guard (" raw " (else " handler ")) " b-str ")")
                               (let [k (fresh-label "_gk$") gr (fresh-label "_gr$")]
                                 (str "(let ((" gr " " (with-site node (str "(call/1cc (lambda (" k ") (jolt-guard-body " k " " b-str ")))")) "))"
                                      " (if (jolt-caught? " gr ") (let ((" raw " (jolt-caught-val " gr "))) " handler ") " gr "))")))]
                 (if ts
                   (str "(let ((" ts " (virtual-register 2)) (" to " (virtual-register 12))) " body ")")
                   body))
               (emit-try-body emit node))]
    (if-let [fin (:finally node)]
      (emit-finally-wind emit core fin)
      core)))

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
          jump (str "(" k " jolt-lex-bt)")
          fall (plain-call "jolt-throw" [sv])]
      (if (nil? catch-class)
        (str "(let ((" sv " " e ")) (if (eq? " sv " jolt-nil) " fall " " jump "))")
        (str "(let ((" sv " " e ")) (if (jolt-sentinel-exception? " sv ") " jump " " fall "))")))))
