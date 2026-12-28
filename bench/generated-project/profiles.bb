#!/usr/bin/env bb
(ns generated-project.profiles
  "Colorado-hunt-code-style composable workload profiles for Jolt (Blood vs. Chez).

  Adapted from light-cljs's 7-axis hunt codes with an optional 8th Jolt-runtime axis:
    M<0-3> D<0-3> B<0-3> P<0-3> U<0-3> G<0-3> R<0-3> [J<0-3>]
  Example: M2D2B2P2U3G2R3 (J defaults to 0 = pure Clojure) or M1D1B1P1U1G1R1J2.
  Partial codes like M0D3P0U3 or J3 override those segments over the calibrated
  baseline M1D1B1P1U1G1R1J0 (or over --preset NAME when both are supplied).

  Axes M..R are calibrated from AST scans of 6 real Clojure/CLJS codebases
  (Penpot 194k LOC, ClojureScript 41.6k LOC, SCI 13.9k LOC, Malli+Reitit 9.7k LOC,
  DataScript 6.1k LOC, re-frame+Reagent+TodoMVC 6.9k LOC) plus a 100-library
  ~/.m2 + ~/.gitlibs census (226.7k SLOC, 1,152 files)."
  (:require [clojure.string :as str]))

(def axis-order [:M :D :B :P :U :G :R :J])
(def core-axes [:M :D :B :P :U :G :R])

(def axis-meta
  {:M {:name "Macros"
       :levels {0 {:label "Macro Hater"
                   :desc "0 custom defmacros, 0 macro namespaces (reitit-core, bb-cli, honeysql)"}
                1 {:label "Macro Light"
                   :desc "1 macro ns / 16 workers, ~8 custom calls/1k LOC (ecosystem median)"}
                2 {:label "Macro Respecter"
                   :desc "1 macro ns / 6 workers, ~45 custom calls/1k + cond+/unroll macros (Penpot, DataScript)"}
                3 {:label "Macro Maxxer"
                   :desc "Shared macro hub + local macro ns / 4 workers, ~120 calls/1k + recursive/arity-unrolling macros (SCI, persistent-sorted-set, encore)"}}}
   :D {:name "Data Literals"
       :levels {0 {:label "Data Literal Vegan"
                   :desc "Minimal map/vec/set literals; scalars, locals & record fields (cljs-bean, persistent-sorted-set, promesa)"}
                1 {:label "Balanced Literals"
                   :desc "~40 maps/1k (97% <=8 keys array-maps), shallow depth 1-2 (ecosystem median)"}
                2 {:label "Data Respecter"
                   :desc "~90 maps/1k + ~125 vecs/1k incl. depth 3-5 Hiccup/schema trees & 20-key const tables (Penpot, Malli)"}
                3 {:label "Data Literal Maxxer"
                   :desc "~130 maps/1k, depth 4-6 nested trees, dynamic >8-key hash-maps & giant 160-key nested ^:const tables (Portal, SCI, zprint)"}}}
   :B {:name "Behavior (Compute vs. Business Logic)"
       :levels {0 {:label "Compute Maxxer"
                   :desc "Dense loop/recur, bitops, arithmetic, transients & mutable deftype accumulators (core.rrb-vector, cljs.core)"}
                1 {:label "Balanced Mix"
                   :desc "Calibrated blend of collection transforms, map ops, arithmetic & branching (DataScript, overall median)"}
                2 {:label "Business Logic"
                   :desc "Heavy assoc/update/cond-> map pipelines, keyword-as-fn (:k m), :keys destructuring & closures (Penpot, Malli)"}
                3 {:label "Business Logic Maxxer"
                   :desc "Extreme map-edit chains, sibling assoc-in prefix tries, (:k m) & :keys destructuring, near-zero compute (orchard, maestro, meander)"}}}
   :P {:name "Protocols & Types (defprotocol / defrecord / deftype / reify)"
       :levels {0 {:label "Protocol Hater"
                   :desc "0 protocols, 0 records, 0 deftypes, 0 reify, 0 extend-*; plain defns & anonymous closures (re-frame app, honeysql, zprint)"}
                1 {:label "Protocols Light"
                   :desc "1-2 protocols & records per worker, occasional mutable deftype & extend-protocol (ecosystem median)"}
                2 {:label "Protocol Respecter"
                   :desc "Dense protocols, multi-protocol records, mutable deftypes, reify/delay & ~20% multi-arity defns (Malli, Reitit, Penpot)"}
                3 {:label "Protocol & Type Maxxer"
                   :desc "Mega-protocol records (3-5 protos each), 2 mutable deftypes/worker, heavy reify, extend-protocol, satisfies? & multi-arity/variadic (core.logic, DataScript)"}}}
   :U {:name "Multimethods (defmulti / defmethod / derive)"
       :levels {0 {:label "Defmethod Hater"
                   :desc "0 defmulti, 0 defmethod, 0 derive/isa? (DataScript, cljs.core, Reagent, re-frame app)"}
                1 {:label "Multimethods Light"
                   :desc "Occasional per-worker defmulti (~55% of workers, 2-4 defmethod arms + light derive)"}
                2 {:label "Defmethod Respecter"
                   :desc "Every worker defines & extends defmultis with cross-ns defmethods and derive hierarchies (cljs.compiler)"}
                3 {:label "Defmethod Maxxer"
                   :desc "Mega-fanout shared hub defmulti visitors accumulating 30-150+ defmethod arms across workers + deep derive trees (Malli accept visitors, Penpot)"}}}
   :G {:name "Graph & File-Size Topology"
       :levels {0 {:label "Flat Leaf Grid"
                   :desc "Shallow depth <=2, 0-1 deps/worker, uniform file sizes"}
                1 {:label "Layered DAG"
                   :desc "Depth ~6-10, 2-4 deps/worker, mild 0.6x-1.6x file-size spread (Malli, Reitit, DataScript)"}
                2 {:label "Heavy-Tail Hub-and-Spoke"
                   :desc "Power-law file sizes (p50 small, p90 4x), central hubs (fan-in 50-60%), deep spine 15-25+ (Penpot, SCI)"}
                3 {:label "Monolith + Wide Facade"
                   :desc "Giant 3x-6x core monolith namespaces (fan-in 60-80%) + wide barrel facades (cljs.core, malli.core)"}}}
   :R {:name "Reload, AOT Cache & State Stress"
       :levels {0 {:label "Static Pure Batch"
                   :desc "Minimal state, pure batch load/run, no reload-plan.edn"}
                1 {:label "Standard Interactive"
                   :desc "Light defonce/atom state + 5-step reload-plan.edn (leaf, mid, hub)"}
                2 {:label "Stateful Reactive"
                   :desc "defonce registries, atom/watch/volatile + 10-step reload-plan.edn"}
                3 {:label "Extensive Reload Maxxer"
                   :desc "Full AOT-cache & :reload torture: defonce + boot guard + 20-step multi-tier reload-plan.edn"}}}
   :J {:name "Jolt Runtime & Host Shims (fibers / continuations / JVM / bb.fs)"
       :levels {0 {:label "Pure Portable Clojure"
                   :desc "0 Jolt-only fiber/continuation/JVM/bb.fs host calls (portable Clojure core only)"}
                1 {:label "Jolt + JVM Light"
                   :desc "Light mix of Jolt fibers, continuations, JVM shims & babashka.fs (2-3 calls/worker)"}
                2 {:label "Fiber & Continuation Focus"
                   :desc "Heavy jolt.fibers, channels, binding conveyance, one-shot escape & multi-shot call/cc"}
                3 {:label "Jolt Runtime Maxxer"
                   :desc "Dense mix of all 6 Jolt fiber/continuation ops + all JVM shims (ByteBuffer/CRC32/ArrayDeque/Time) & bb.fs"}}}})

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
   "jolt-full"           {:code "M2D2B2P2U2G2R2J1" :desc "Full-spectrum Jolt application mixing macros, data trees, business logic, protocols, multimethods, fibers & JVM shims"}})

(defn format-code [segments]
  (let [j (get segments :J 0)
        ks (if (pos? j) axis-order core-axes)]
    (apply str (for [k ks] (str (name k) (get segments k (if (= k :J) 0 1)))))))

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
                            ": expected pairs of [MDBPUGRJ][0-3], e.g. M2D3B2P2U3G2R3 or M0D3J2")
                       {:code s})))
     (loop [pairs (partition 2 cleaned) seen #{} acc (merge baseline-code base)]
       (if-let [[ch dg] (first pairs)]
         (let [axis (keyword (str ch))
               lvl (- (int dg) (int \0))]
           (when-not (contains? axis-meta axis)
             (throw (ex-info (str "Unknown axis " ch " in hunt code " (pr-str s)
                                  "; valid axes are M, D, B, P, U, G, R, J")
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

(defn describe-profile [profile]
  (let [segs (:segments profile)]
    (str (:code profile)
         (when (:preset profile) (str " (preset: " (:preset profile) ")"))
         " — "
         (str/join ", "
                   (for [k axis-order
                         :when (or (not= k :J) (pos? (segs :J 0)))]
                     (str (name k) (segs k) "=" (get-in axis-meta [k :levels (segs k) :label])))))))

(defn codes-help []
  (str/join
   "\n"
   (concat
    ["Colorado-style Workload Hunt Codes (--code / --preset)"
     "======================================================"
     "Format: M<0-3>D<0-3>B<0-3>P<0-3>U<0-3>G<0-3>R<0-3>[J<0-3>] (hyphens optional)."
     "Partial codes (e.g. --code M0D3P0U3 or --code J2) override those segments over"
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
      (format "  %-20s %-18s %s" nm code desc))
    ["" "Examples:"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset spa-penpot"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --code M0D3B3P0U0G1R2"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset jolt-fibers"
     "  bb bench/generated-project/generate.bb /tmp/w --lines 20k --preset spa-penpot --code M0U0J2"])))
