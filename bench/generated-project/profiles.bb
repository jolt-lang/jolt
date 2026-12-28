#!/usr/bin/env bb
(ns generated-project.profiles
  "Colorado-hunt-code-style composable workload profiles for Jolt (Blood vs. Chez).

  Hunt codes contain level 0..3 pairs in the order M D B P U G R J T C S F E V.
  Partial codes override the preset or the calibrated baseline. Omitted
  T/C/S/F/E/V axes retain the original generator's mix. An explicit zero
  selects the restrictive level, so it must survive a format/parse round trip.

  Axes M..R are calibrated from AST scans of 6 real Clojure/CLJS codebases
  (Penpot 194k LOC, ClojureScript 41.6k LOC, SCI 13.9k LOC, Malli+Reitit 9.7k LOC,
  DataScript 6.1k LOC, re-frame+Reagent+TodoMVC 6.9k LOC) plus a 100-library
  ~/.m2 + ~/.gitlibs census (226.7k SLOC, 1,152 files)."
  (:require [clojure.string :as str]))

(def axis-order [:M :D :B :P :U :G :R :J :T :C :S :F :E :V])
(def extension-axes (subvec axis-order 8))
(def core-axes [:M :D :B :P :U :G :R])

(def axis-meta
  {:M {:name "Macros"
       :levels {0 {:label "Macro Luddite"
                   :desc "0 custom defmacros, 0 macro namespaces (reitit-core, bb-cli, honeysql)"}
                1 {:label "Macro Enjoyer"
                   :desc "1 macro ns / 16 workers, ~8 custom calls/1k LOC (ecosystem median)"}
                2 {:label "Macro Apologist"
                   :desc "1 macro ns / 6 workers, ~45 custom calls/1k + cond+/unroll macros (Penpot, DataScript)"}
                3 {:label "Homoiconicity Fundamentalist"
                   :desc "Shared macro hub + local macro ns / 4 workers, ~120 calls/1k + recursive/arity-unrolling macros (SCI, persistent-sorted-set, encore)"}}}
   :D {:name "Data Literals"
       :levels {0 {:label "Data Vegan"
                   :desc "Minimal map/vec/set literals; scalars, locals & record fields (cljs-bean, persistent-sorted-set, promesa)"}
                1 {:label "EDN Microdoser"
                   :desc "~40 maps/1k (97% <=8 keys array-maps), shallow depth 1-2 (ecosystem median)"}
                2 {:label "Hiccup Sommelier"
                   :desc "~90 maps/1k + ~125 vecs/1k incl. depth 3-5 Hiccup/schema trees & 20-key const tables (Penpot, Malli)"}
                3 {:label "EDN Prepper"
                   :desc "~130 maps/1k, depth 4-6 nested trees, dynamic >8-key hash-maps & giant 160-key nested ^:const tables (Portal, SCI, zprint)"}}}
   :B {:name "Behavior"
       :levels {0 {:label "Compute Maxxer"
                   :desc "Dense loop/recur, bitops, arithmetic, transients & mutable deftype accumulators (core.rrb-vector, cljs.core)"}
                1 {:label "Balanced Enjoyer"
                   :desc "Calibrated blend of collection transforms, map ops, arithmetic & branching (DataScript, overall median)"}
                2 {:label "Map Connoisseur"
                   :desc "Heavy assoc/update/cond-> map pipelines, keyword-as-fn (:k m), :keys destructuring & closures (Penpot, Malli)"}
                3 {:label "Biz-Logic Sicko"
                   :desc "Extreme map-edit chains, sibling assoc-in prefix tries, (:k m) & :keys destructuring, near-zero compute (orchard, maestro, meander)"}}}
   :P {:name "Protocols & Types"
       :levels {0 {:label "Protocol Teetotaler"
                   :desc "0 protocols, 0 records, 0 deftypes, 0 reify, 0 extend-*; plain defns & anonymous closures (re-frame app, honeysql, zprint)"}
                1 {:label "Record Dabbler"
                   :desc "1-2 protocols & records per worker, occasional mutable deftype & extend-protocol (ecosystem median)"}
                2 {:label "Protocol Evangelist"
                   :desc "Dense protocols, multi-protocol records, mutable deftypes, reify/delay & ~20% multi-arity defns (Malli, Reitit, Penpot)"}
                3 {:label "Protocol Zealot"
                   :desc "Mega-protocol records (3-5 protos each), 2 mutable deftypes/worker, heavy reify, extend-protocol, satisfies? & multi-arity/variadic (core.logic, DataScript)"}}}
   :U {:name "Multimethods"
       :levels {0 {:label "Defmethod Hater"
                   :desc "0 defmulti, 0 defmethod, 0 derive/isa? (DataScript, cljs.core, Reagent, re-frame app)"}
                1 {:label "Dispatch Microdoser"
                   :desc "Occasional per-worker defmulti (~55% of workers, 2-4 defmethod arms + light derive)"}
                2 {:label "Defmethod Truther"
                   :desc "Every worker defines & extends defmultis with cross-ns defmethods and derive hierarchies (cljs.compiler)"}
                3 {:label "Multimethod Absolutist"
                   :desc "Mega-fanout shared hub defmulti visitors accumulating 30-150+ defmethod arms across workers + deep derive trees (Malli accept visitors, Penpot)"}}}
   :G {:name "Graph Topology"
       :levels {0 {:label "Extract-File Sicko"
                   :desc "Shallow depth <=2, 0-1 deps/worker, uniform file sizes"}
                1 {:label "F2 Enjoyer"
                   :desc "Depth ~6-10, 2-4 deps/worker, mild 0.6x-1.6x file-size spread (Malli, Reitit, DataScript)"}
                2 {:label "utils Hoarder"
                   :desc "Power-law file sizes (p50 small, p90 4x), central hubs (fan-in 50-60%), deep spine 15-25+ (Penpot, SCI)"}
                3 {:label "Ctrl-F Maximalist"
                   :desc "Giant 3x-6x core monolith namespaces (fan-in 60-80%) + wide barrel facades (cljs.core, malli.core)"}}}
   :R {:name "Reload & Cache"
       :levels {0 {:label "State Sober"
                   :desc "Minimal state, pure batch load/run, no reload-plan.edn"}
                1 {:label "Reload Dabbler"
                   :desc "Light defonce/atom state + 5-step reload-plan.edn (leaf, mid, hub)"}
                2 {:label "Reload Spiraler"
                   :desc "defonce registries, atom/watch/volatile + 10-step reload-plan.edn"}
                3 {:label "Reload Doomer"
                   :desc "Full AOT-cache & :reload torture: defonce + boot guard + 20-step multi-tier reload-plan.edn"}}}
   :J {:name "Jolt Runtime & Shims"
       :levels {0 {:label "Jolt Luddite"
                   :desc "0 Jolt-only fiber/continuation/JVM/bb.fs host calls (portable Clojure core only)"}
                1 {:label "Shim Microdoser"
                   :desc "Light mix of Jolt fibers, continuations, JVM shims & babashka.fs (2-3 calls/worker)"}
                2 {:label "Fiber-pilled"
                   :desc "Heavy jolt.fibers, channels, binding conveyance, one-shot escape & multi-shot call/cc"}
                3 {:label "Runtime Maximalist"
                   :desc "Dense mix of all 6 Jolt fiber/continuation ops + all JVM shims (ByteBuffer/CRC32/ArrayDeque/Time) & bb.fs"}}}
   :T {:name "Transducers & Laziness"
       :levels {0 {:label "Eager Purist"
                   :desc "Eager loops and vector operations, no lazy sequences or transducers"}
                1 {:label "Lazy Dabbler"
                   :desc "Short lazy map/filter chains"}
                2 {:label "Chunked-Seq Apologist"
                   :desc "Chunked traversal, for, mapcat, unfold and running reductions"}
                3 {:label "Transducer Evangelist"
                   :desc "Composed eduction, into and transduce with stateful steps and early termination"}}}
   :C {:name "Concurrency & core.async"
       :levels {0 {:label "Single-Thread Sober"
                   :desc "No atoms, channels or fibers, including in reload state and Jolt helpers"}
                1 {:label "Atom Microdoser"
                   :desc "Local atoms, volatiles and delays"}
                2 {:label "core.async Enjoyer"
                   :desc "Buffered channel fan-out and fan-in with blocking operations"}
                3 {:label "CSP Sicko"
                   :desc "Fiber swarms, go, alts! and order-independent reductions"}}}
   :S {:name "Strings, Regex & Parsing"
       :levels {0 {:label "Regex Teetotaler"
                   :desc "Numbers and static keywords in place of generated string operations"}
                1 {:label "str/join Enjoyer"
                   :desc "Basic string assembly, join and slicing"}
                2 {:label "Regex Connoisseur"
                   :desc "Regex search, matching, splitting and keyword construction"}
                3 {:label "Parser Prepper"
                   :desc "Round-trip EDN, build strings and scan dynamic patterns"}}}
   :F {:name "Higher-Order & Call-Shape"
       :levels {0 {:label "Direct-Call Luddite"
                   :desc "Fixed-arity direct calls"}
                1 {:label "Lambda Enjoyer"
                   :desc "Occasional lambdas and keyword lookup"}
                2 {:label "Point-Free Apologist"
                   :desc "Composition, partial application, juxt, apply and variadic calls"}
                3 {:label "Closure-Factory Sicko"
                   :desc "Curried factories, memoization, local recursion and callable collections"}}}
   :E {:name "Exceptions & Dynamic Scope"
       :levels {0 {:label "Happy-Path Purist"
                   :desc "No try/catch or dynamic binding"}
                1 {:label "Boundary Catcher"
                   :desc "Occasional boundary catches"}
                2 {:label "ex-info Connoisseur"
                   :desc "Exception data, dynamic bindings and finally cleanup"}
                3 {:label "Stack-Unwind Doomer"
                   :desc "Nested unwinding, including inside fibers when enabled"}}}
   :V {:name "Validation & Spec/Schema"
       :levels {0 {:label "Trust-Me-Bro Purist"
                   :desc "No validation of worker inputs"}
                1 {:label ":pre/:post Microdoser"
                   :desc "Function preconditions and postconditions"}
                2 {:label "Schema Respecter"
                   :desc "Recursive validation of nested maps and vectors"}
                3 {:label "Spec Zealot"
                   :desc "Schema-driven coercion and structured error trees with paths"}}}})

(def baseline-code {:M 1 :D 1 :B 1 :P 1 :U 1 :G 1 :R 1 :J 0})

(def presets
  {"calibrated"          {:code "M1D1B1P1U1G1R1J0" :desc "Empirical ecosystem median across 100+ Clojure/CLJS libraries"}
   "macro-hater"         {:code "M0D1B2P0U0G1R1J0" :desc "Zero custom macros, zero protocols/defmethods, idiomatic map/fn code (reitit-core, bb-cli, honeysql)"}
   "macro-maxxer"        {:code "M3D1B1P2U1G2R2J0" :desc "Heavy codegen, recursive & arity-unrolling macros + macro hub (SCI, persistent-sorted-set, encore)"}
   "data-vegan"          {:code "M1D0B0P2U0G1R0J0" :desc "Near-zero data literals; scalar, mutable deftype & numeric focus, 0 defmethods"}
   "data-maxxer"         {:code "M1D3B2P1U1G1R1J0" :desc "Dense array-maps, deep Hiccup/schema trees, dynamic hash-maps & giant 160-key ^:const tables (Portal, Malli, zprint)"}
   "compute-maxxer"      {:code "M1D0B0P3U0G3R0J0" :desc "Tight loop/recur, bitops, transients, mega-protocols/mutable deftypes, 0 defmethods"}
   "biz-maxxer"          {:code "M0D2B3P0U0G1R2J0" :desc "Zero macros/protocols/defmethods; chained map pipelines, assoc-in tries, (:k m) & :keys destructuring"}
   "proto-maxxer"        {:code "M1D1B1P3U0G2R1J0" :desc "Mega-protocol records, 2 mutable deftypes/worker, reify/delay & extend-protocol with 0 defmethods"}
   "defmethod-maxxer"    {:code "M1D2B2P0U3G2R1J0" :desc "Mega-fanout hub defmulti/defmethod visitors (30-150+ arms) & derive hierarchies with 0 protocols/records"}
   "spa-penpot"          {:code "M2D2B2P2U3G2R3J0" :desc "Penpot-calibrated: macro respecter, Hiccup/array-maps, business logic, reify + dense defmethods, hub DAG, extensive reloads"}
   "spa-reframe"         {:code "M0D2B3P0U0G0R3J0" :desc "re-frame app-calibrated: 0 macros/protocols/defmethods, Hiccup + small maps, pure business logic + closures, flat graph"}
   "dsl-malli"           {:code "M2D3B2P2U3G2R1J0" :desc "Malli/Reitit/SCI DSL-calibrated: deep nested schemas + giant tables, reify/delay + mega-defmethod visitors, central hub"}
   "engine-datascript"   {:code "M2D0B0P3U0G2R1J0" :desc "DataScript-calibrated DB engine: perf macros, data vegan, loop/recur + transients, dense records/deftypes, 0 defmethods"}
   "reload-storm"        {:code "M2D1B2P1U1G2R3J0" :desc "AOT-cache & :reload torture: macro + hub-and-spoke DAG + 20-step multi-tier edit storm"}
   "watch-chaos"         {:code "M2D2B2P2U2G2R3J0" :watch-steps 20 :watch-errors true
                          :desc "Semantic mutation stream: balanced macros/data/protocols/defmethods + 20 semantic, burst, revert & error-recovery edits"}
   "jolt-fibers"         {:code "M1D1B1P1U1G1R1J2" :desc "Calibrated baseline + heavy Jolt fibers, channels, binding conveyance, one-shot escape & multi-shot call/cc"}
   "jolt-runtime-maxxer" {:code "M1D1B0P2U1G2R1J3" :desc "Compute + protocols + dense Jolt fibers, continuations, JVM shims (ByteBuffer/CRC32/ArrayDeque/Time) & bb.fs"}
   "jolt-full"           {:code "M2D2B2P2U2G2R2J1" :desc "Full-spectrum Jolt application mixing macros, data trees, business logic, protocols, multimethods, fibers & JVM shims"}
   "transducer-evangelist"  {:code "T3F2B1" :desc "Stateful transducers and higher-order calls"}
   "chunked-seq-apologist"  {:code "T2D2F1" :desc "Deep lazy pipelines over nested data"}
   "csp-sicko"              {:code "C3J2E2" :desc "Channel fan-in with fibers and exception boundaries"}
   "parser-prepper"         {:code "S3D3T2" :desc "EDN round trips, regex parsing and lazy sequences"}
   "point-free-apologist"   {:code "F3T3P0U0" :desc "Curried factories and transducers without protocols or multimethods"}
   "spec-zealot"            {:code "V3D3E2B2" :desc "Recursive input coercion, explanations and dynamic scope"}
   "happy-path-bare-metal"  {:code "M0D0B0P0U0G0R0J0T0C0S0F0E0V0" :desc "All axes at zero, eager numeric loops and direct calls"}
   "the-unspeakable"        {:code "M3D3B3P3U3G3R3J3T3C3S3F3E3V3" :desc "All fourteen axes at maximum intensity"}})

(defn format-code [segments]
  (let [extensions (filterv #(contains? segments %) extension-axes)
        axes (cond-> core-axes
               (or (seq extensions) (pos? (:J segments 0))) (conj :J)
               (seq extensions) (into extensions))]
    (apply str (for [k axes] (str (name k) (get segments k (baseline-code k)))))))

(defn parse-code
  "Parse a Colorado-style hunt code string (e.g. \"M2D3B2P2U3G2R3\",
  \"M2-D3-B2-P2-U3-G2-R3-J2\", or partial override \"M0D3P0U3\" / \"J2\")
  layered onto BASE (defaults to baseline-code)."
  ([s] (parse-code s baseline-code))
  ([s base]
   (when (or (nil? s) (str/blank? s))
     (throw (ex-info "Hunt code cannot be empty" {})))
   (let [cleaned (-> s str/trim str/upper-case (str/replace #"[-_\s]+" ""))]
     (when (or (odd? (count cleaned)) (empty? cleaned))
       (throw (ex-info (str "Invalid hunt code " (pr-str s)
                            ": expected pairs of [MDBPUGRJTCSFEV][0-3], e.g. M2D3B2P2U3G2R3 or M0D3J2")
                       {:code s})))
     (loop [pairs (partition 2 cleaned) seen #{} acc (merge baseline-code base)]
       (if-let [[ch dg] (first pairs)]
         (let [axis (keyword (str ch))
               lvl (- (int dg) (int \0))]
           (when-not (contains? axis-meta axis)
             (throw (ex-info (str "Unknown axis " ch " in hunt code " (pr-str s)
                                  "; valid axes are " (str/join ", " (map name axis-order)))
                             {:code s :axis ch})))
           (when-not (<= 0 lvl 3)
             (throw (ex-info (str "Invalid level " dg " for axis " (name axis) " in " (pr-str s)
                                  "; must be 0..3")
                             {:code s :axis axis :level dg})))
           (when (contains? seen axis)
             (throw (ex-info (str "Duplicate axis " (name axis) " in hunt code " (pr-str s))
                             {:code s :axis axis})))
           (recur (rest pairs) (conj seen axis) (assoc acc axis lvl)))
         acc)))))

(defn resolve-profile
  "Given optional :preset and :code strings, returns a compiled profile map
  (defaults to calibrated M1D1B1P1U1G1R1J0 when neither is supplied)."
  [{:keys [preset code]}]
  (let [preset-spec (when preset
                      (or (get presets (str/lower-case preset))
                          (throw (ex-info (str "Unknown --preset " (pr-str preset)
                                               ". Valid presets: " (str/join ", " (sort (keys presets))))
                                          {:preset preset}))))
        base (if preset-spec (parse-code (:code preset-spec)) baseline-code)
        segs (if code (parse-code code base) base)]
    (cond-> {:code (format-code segs)
             :preset (when preset (str/lower-case preset))
             :segments segs
             :extensions (select-keys segs extension-axes)
             :macro {:level (:M segs)
                     :enabled? (pos? (:M segs))
                     :hub? (= 3 (:M segs))
                     :ns-every (case (:M segs) 0 nil 1 16 2 6 3 4)
                     :op-weight (case (:M segs) 0 0 1 1 2 4 3 10)
                     :def-wrap-p (case (:M segs) 0 0.0 1 0.12 2 0.40 3 0.72)
                     :extra-macros? (>= (:M segs) 2)
                     :heavy-macros? (= 3 (:M segs))}
             :data {:level (:D segs)
                    :lit-mult (case (:D segs) 0 0.08 1 1.0 2 2.4 3 3.6)
                    :large-map-p (case (:D segs) 0 0.0 1 0.03 2 0.06 3 0.18)
                    :hiccup-w (case (:D segs) 0 0 1 1 2 8 3 14)
                    :hiccup-depth (case (:D segs) 0 0 1 2 2 4 3 5)
                    :const-table-size (case (:D segs) 0 0 1 0 2 20 3 64)
                    :giant-table-every (when (= 3 (:D segs)) 4)
                    :giant-table-keys (if (= 3 (:D segs)) 160 0)
                    :dyn-hashmap-w (case (:D segs) 0 0 1 0 2 2 3 8)}
             :behavior {:level (:B segs)
                        :compute-mult (case (:B segs) 0 4.5 1 1.0 2 0.35 3 0.12)
                        :biz-mult (case (:B segs) 0 0.15 1 1.0 2 2.8 3 4.5)
                        :bitops-w (case (:B segs) 0 12 1 2 2 0 3 0)
                        :map-pipe-w (case (:B segs) 0 0 1 2 2 10 3 18)
                        :assoc-in-trie-w (case (:B segs) 0 0 1 0 2 3 3 10)
                        :kw-as-fn-p (case (:B segs) 0 0.25 1 0.50 2 0.72 3 0.82)
                        :closure-mult (case (:B segs) 0 0.6 1 1.0 2 1.8 3 2.4)}
             :proto {:level (:P segs)
                     :enabled? (pos? (:P segs))
                     :protos-range (case (:P segs) 0 [0 0] 1 [1 2] 2 [1 3] 3 [2 4])
                     :records-range (case (:P segs) 0 [0 0] 1 [1 2] 2 [1 2] 3 [2 3])
                     :record-max-protos (case (:P segs) 0 0 1 2 2 3 3 5)
                     :deftype-p (case (:P segs) 0 0.0 1 0.45 2 0.75 3 1.0)
                     :deftype-count (case (:P segs) 3 2 1)
                     :reify-w (case (:P segs) 0 0 1 1 2 6 3 10)
                     :reify-delay-p (case (:P segs) 3 0.35 2 0.45 0.15)
                     :proto-call-mult (case (:P segs) 0 0.0 1 1.0 2 1.8 3 3.0)
                     :multi-arity-w (case (:P segs) 0 1 1 3 2 5 3 7)
                     :variadic-w (case (:P segs) 0 1 1 1 2 2 3 3)
                     :extend-p (case (:P segs) 0 0.0 1 0.30 2 0.50 3 0.75)}
             :multi {:level (:U segs)
                     :enabled? (pos? (:U segs))
                     :multi-p (case (:U segs) 0 0.0 1 0.55 2 0.90 3 0.75)
                     :extend-p (case (:U segs) 0 0.0 1 0.40 2 0.80 3 0.60)
                     :hub-multi? (= 3 (:U segs))
                     :hub-multi-arms (case (:U segs) 3 3 0)
                     :op-mult (case (:U segs) 0 0.0 1 1.0 2 2.2 3 4.0)
                     :waste-method? (pos? (:U segs))}
             :graph {:level (:G segs)
                     :max-deps (case (:G segs) 0 1 1 3 2 6 3 8)
                     :hub-count (case (:G segs) 0 0 1 1 2 3 3 2)
                     :hub-p (case (:G segs) 0 0.0 1 0.20 2 0.55 3 0.75)
                     :spine-p (case (:G segs) 0 0.0 1 0.35 2 0.75 3 0.80)
                     :size-mode (case (:G segs) 0 :uniform 1 :mild 2 :power-law 3 :monolith)
                     :facades? (= 3 (:G segs))}
             :reload {:level (:R segs)
                      :stateful? (>= (:R segs) 2)
                      :boot-guard? (= 3 (:R segs))
                      :plan-steps (case (:R segs) 0 0 1 5 2 10 3 20)
                      :state-mult (case (:R segs) 0 0.25 1 1.0 2 2.2 3 3.0)}
             :jolt {:level (:J segs)
                    :enabled? (pos? (:J segs))
                    :methods-per-worker (case (:J segs) 0 [0 0] 1 [2 3] 2 [3 5] 3 [4 6])
                    :op-weight (case (:J segs) 0 0 1 3 2 8 3 10)}}
      (:watch-steps preset-spec) (assoc :default-watch-steps (:watch-steps preset-spec))
      (:watch-errors preset-spec) (assoc :default-watch-errors (:watch-errors preset-spec)))))

(def expanded-presets
  (filterv #(seq (:extensions (resolve-profile {:preset %}))) (sort (keys presets))))

(defn describe-profile [profile]
  (let [segs (:segments profile)]
    (str (:code profile)
         (when (:preset profile) (str " (preset: " (:preset profile) ")"))
         " — "
         (str/join ", "
                   (for [k axis-order
                         :when (and (contains? segs k)
                                    (or (not= k :J) (pos? (:J segs)) (seq (:extensions profile))))]
                     (str (name k) (segs k) "=" (get-in axis-meta [k :levels (segs k) :label])))))))

(defn codes-help []
  (str/join
   "\n"
   (concat
    ["Colorado-style Workload Hunt Codes (--code / --preset)"
     "======================================================"
     "Each letter M D B P U G R J T C S F E V takes a level from 0 to 3. Hyphens are optional."
     "Omitting T, C, S, F, E or V keeps the legacy mix. Use an explicit 0 to restrict it."
     "Partial codes (e.g. --code M0D3P0U3 or --code T3C3) override those segments over"
     "baseline M1D1B1P1U1G1R1J0 (or over --preset NAME when both are supplied)."
     ""
     "Axes:"]
    (mapcat (fn [k]
              (let [{:keys [name levels]} (axis-meta k)]
                (cons (str "  " (clojure.core/name k) " — " name)
                      (for [lvl (range 4) :let [{:keys [label desc]} (levels lvl)]]
                        (format "      %s%d  %-26s %s" (clojure.core/name k) lvl label desc)))))
            axis-order)
    ["" "Named Presets (--preset NAME):"]
    (for [[nm {:keys [code desc]}] (sort-by key presets)]
      (format "  %-23s %-28s %s" nm code desc))
    ["" "Examples:"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset spa-penpot"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --code M0D3B3P0U0G1R2"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --code T3-C3"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset the-unspeakable"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset spa-penpot --code M0U0J2"])))
