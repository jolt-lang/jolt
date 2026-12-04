;; Dependency-expansion integration tests: the fake in-memory coordinate type
;; and cases are taken from clojure.tools.deps (test_deps.clj + the faken
;; extension). They run through jolt.deps into Grenadine's shared portable
;; expander — exclusions, top-dep pinning, newest-version selection, orphan
;; cutting, override/default deps, and the Maven version comparator.
;; Run: bin/jolt run test/deps_expand_test.clj

(ns deps-expand-test
  (:require [clojure.string :as str]
            [clojurestar.deps :as portable-deps]
            [grenadine.version :as version]
            [jolt.deps :as deps]
            [jolt.deps.ext :as ext]))

;;;; faken: fake Maven-style extension over an in-memory repo {lib {coord [deps]}}

(def ^:dynamic repo {})

(defmethod ext/coord-type-keys :fkn [_type] #{:fkn/version})

(defmethod ext/dep-id :fkn [_lib coord] (select-keys coord [:fkn/version]))

(defmethod ext/compare-versions [:fkn :fkn]
  [_lib coord-x coord-y]
  (version/compare-versions (:fkn/version coord-x) (:fkn/version coord-y)))

(defmethod ext/coord-deps :fkn
  [lib coord]
  (remove
    (fn [[_lib {:keys [optional]}]] optional)
    (get-in repo [lib (ext/dep-id lib coord)])))

(defmethod ext/coord-info :fkn [_lib _coord] {:root nil :manifest :none})

(defn- libs
  "resolve-deps :libs for a deps map against the fake repo."
  ([deps-map] (libs deps-map nil))
  ([deps-map args] (:libs (deps/resolve-deps deps-map "." args))))

;;;; harness

(def failures (atom 0))
(def checks (atom 0))
(defn is= [label expected actual]
  (swap! checks inc)
  (when-not (= expected actual)
    (swap! failures inc)
    (println "  FAIL:" label)
    (println "    expected:" (pr-str expected))
    (println "    got:     " (pr-str actual))))

(is= "portable facade returns nil" nil (portable-deps/add-deps {}))

;;;; native path roots

(let [kind (var jolt.deps.path/native-path-kind-for)
      absolute (var jolt.deps.path/abspath-for)]
  ;; POSIX has one root spelling; a backslash and a Windows drive prefix are
  ;; ordinary filename characters there.
  (is= "POSIX slash path is absolute" :absolute (kind false "/project"))
  (is= "POSIX Windows drive path is relative" :relative (kind false "C:/project"))
  (is= "POSIX backslash path is relative" :relative (kind false "\\project"))
  (is= "POSIX absolute path keeps its spelling" "/project/../lib"
       (absolute false "/base" "/project/../lib"))

  ;; Windows accepts either separator in drive roots and UNC/device paths. Keep
  ;; the input bytes: joining roots must not normalize away dot segments or
  ;; rewrite separators behind a caller's back.
  (doseq [p ["C:/project" "d:\\project" "//server/share/project"
             "\\\\server\\share\\project" "\\\\?\\C:\\project"]]
    (is= (str "Windows absolute path kind " (pr-str p)) :absolute (kind true p))
    (is= (str "Windows absolute path spelling " (pr-str p)) p
         (absolute true "D:/base" p)))
  (is= "Windows relative path joins its declaring root" "D:/base/../lib"
       (absolute true "D:/base" "../lib"))

  ;; A leading separator is rooted on the declaring project's drive. Resolve
  ;; the drive explicitly so later raw filesystem checks cannot accidentally
  ;; use the runtime checkout's drive instead.
  (doseq [p ["/project" "\\project"]]
    (is= (str "Windows root-relative path kind " (pr-str p)) :root-relative (kind true p))
    (is= (str "Windows root-relative path drive " (pr-str p)) (str "D:" p)
         (absolute true "D:/base" p)))
  (is= "Windows root-relative path under UNC base"
       "\\\\server\\share\\base\\project"
       (absolute true "\\\\server\\share\\base" "\\project"))
  (is= "Windows root-relative path under trailing-separator UNC base"
       "\\\\server\\share\\project"
       (absolute true "\\\\server\\share\\" "\\project"))
  (is= "Windows root-relative path without a rooted base stays rooted"
       "\\project"
       (absolute true "." "\\project"))

  ;; C:path resolves against Windows' per-drive current directory, not the
  ;; declaring project's directory. The launcher changes cwd before resolution,
  ;; so fail with the form named instead of manufacturing D:/base/C:path.
  (doseq [p ["C:project" "d:"]]
    (is= (str "Windows drive-relative path kind " (pr-str p))
         :drive-relative (kind true p))
    (is= (str "Windows drive-relative path rejected " (pr-str p))
         {:path p :kind :drive-relative}
         (try (absolute true "D:/base" p)
              nil
              (catch Exception e (ex-data e))))))

;;;; the repo from tools.deps test_deps.clj

(def base-repo
  {'org.clojure/clojure {{:fkn/version "1.9.0"}
                         [['org.clojure/spec.alpha {:fkn/version "0.1.124"}]
                          ['org.clojure/core.specs.alpha {:fkn/version "0.1.10"}]]}
   'org.clojure/spec.alpha {{:fkn/version "0.1.124"} nil
                            {:fkn/version "0.1.1"} nil}
   'org.clojure/core.specs.alpha {{:fkn/version "0.1.10"} nil}

   'e1/a {{:fkn/version "1"} [['e1/b {:fkn/version "1"}]
                              ['e1/c {:fkn/version "2"}]]}
   'e1/b {{:fkn/version "1"} [['e1/c {:fkn/version "1"}]]}
   'e1/c {{:fkn/version "1"} nil
          {:fkn/version "2"} nil}
   'opt/a {{:fkn/version "1"} [['opt/b {:fkn/version "1" :optional true}]
                               ['opt/c {:fkn/version "1"}]]}
   'opt/b {{:fkn/version "1"} nil}
   'opt/c {{:fkn/version "1"} nil}})

;; NOTE: tools.deps uses org.clojure/clojure in its fake repo; jolt treats that
;; lib as intrinsic and drops it, so those cases use a renamed twin.
(def clj-repo
  {'fake/clojure {{:fkn/version "1.9.0"}
                  [['fake/spec.alpha {:fkn/version "0.1.124"}]
                   ['fake/core.specs.alpha {:fkn/version "0.1.10"}]]}
   'fake/spec.alpha {{:fkn/version "0.1.124"} nil
                     {:fkn/version "0.1.1"} nil}
   'fake/core.specs.alpha {{:fkn/version "0.1.10"} nil}})

(defn- lib-ver [libmap]
  (reduce-kv (fn [m lib coord] (assoc m (-> lib name keyword) (:fkn/version coord)))
             {} libmap))

(binding [repo (merge base-repo clj-repo)]

  ;; test-top-optional-included
  (is= "top optional included" #{'opt/b}
       (set (keys (libs {'opt/b {:fkn/version "1"}}))))

  ;; test-transitive-optional-not-included
  (is= "transitive optional not included" #{'opt/a 'opt/c}
       (set (keys (libs {'opt/a {:fkn/version "1"}}))))

  ;; test-basic-expand
  (is= "basic expand" #{'fake/clojure 'fake/spec.alpha 'fake/core.specs.alpha}
       (set (keys (libs {'fake/clojure {:fkn/version "1.9.0"}}))))

  ;; test-top-dominates: dependent dep decides version
  (is= "transitive version selected" "0.1.124"
       (-> (libs {'fake/clojure {:fkn/version "1.9.0"}})
           (get 'fake/spec.alpha) :fkn/version))
  ;; top dep wins
  (is= "top dep wins" "0.1.1"
       (-> (libs {'fake/clojure {:fkn/version "1.9.0"}
                  'fake/spec.alpha {:fkn/version "0.1.1"}})
           (get 'fake/spec.alpha) :fkn/version))

  ;; test-override-deps
  (is= "override dep wins" "0.1.1"
       (-> (libs {'fake/clojure {:fkn/version "1.9.0"}}
                 {:override-deps {'fake/spec.alpha {:fkn/version "0.1.1"}}})
           (get 'fake/spec.alpha) :fkn/version))

  ;; test-default-deps
  (is= "default dep fills nil" "1.9.0"
       (-> (libs {'fake/clojure nil}
                 {:default-deps {'fake/clojure {:fkn/version "1.9.0"}}})
           (get 'fake/clojure) :fkn/version))

  ;; test-dep-choice: +a1 -> +b1 -> -c1 / -> +c2 — newest c wins
  (is= "newer version selected across paths" {:a "1" :b "1" :c "2"}
       (lib-ver (libs {'e1/a {:fkn/version "1"}}))))

;; test-dep-parent-missing: +a1 -> +b1 -> -c1 -> -x2 (x2 addressed only via
;; omitted c1) / -> +c2
(binding [repo {'e2/a {{:fkn/version "1"} [['e2/b {:fkn/version "1"}]
                                           ['e2/c {:fkn/version "2"}]]}
                'e2/b {{:fkn/version "1"} [['e2/c {:fkn/version "1"}]]}
                'e2/c {{:fkn/version "1"} [['e2/x {:fkn/version "2"}]]
                       {:fkn/version "2"} nil}
                'e2/x {{:fkn/version "2"} nil}}]
  (is= "orphaned child of omitted parent is cut" {:a "1" :b "1" :c "2"}
       (lib-ver (libs {'e2/a {:fkn/version "1"}}))))

;; test-dep-choice2: +a1 -> +b1 -> -c1 / -> +c2 -> +d1
(binding [repo {'e3/a {{:fkn/version "1"} [['e3/b {:fkn/version "1"}]
                                           ['e3/c {:fkn/version "2"}]]}
                'e3/b {{:fkn/version "1"} [['e3/c {:fkn/version "1"}]]}
                'e3/c {{:fkn/version "1"} nil
                       {:fkn/version "2"} [['e3/d {:fkn/version "1"}]]}
                'e3/d {{:fkn/version "1"} nil}}]
  (is= "newer version's children included" {:a "1" :b "1" :c "2" :d "1"}
       (lib-ver (libs {'e3/a {:fkn/version "1"}}))))

;; test-circular-deps: a -> b -> a terminates with both included
(binding [repo {'c1/a {{:fkn/version "1"} [['c1/b {:fkn/version "1"}]]}
                'c1/b {{:fkn/version "1"} [['c1/a {:fkn/version "1"}]]}}]
  (is= "circular deps terminate" #{'c1/a 'c1/b}
       (set (keys (libs {'c1/a {:fkn/version "1"}})))))

;; test-cut-previously-selected-child:
;; +a -> +b1 -> +x2 -> +y1
;;    -> +c -> -b2 -> -x3 -> -z1   (b1 top-ish selected first, b2 loses)
(binding [repo {'cut/a {{:fkn/version "1"} [['cut/b {:fkn/version "1"}]
                                            ['cut/c {:fkn/version "1"}]]}
                'cut/b {{:fkn/version "1"} [['cut/x {:fkn/version "2"}]]
                        {:fkn/version "2"} [['cut/x {:fkn/version "3"}]]}
                'cut/c {{:fkn/version "1"} [['cut/b {:fkn/version "2"}]]}
                'cut/x {{:fkn/version "2"} [['cut/y {:fkn/version "1"}]]
                        {:fkn/version "3"} [['cut/z {:fkn/version "1"}]]}
                'cut/y {{:fkn/version "1"} nil}
                'cut/z {{:fkn/version "1"} nil}}]
  (let [lv (lib-ver (libs {'cut/a {:fkn/version "1"}}))]
    (is= "newer transitive b wins" "2" (:b lv))
    (is= "b2's x3 selected" "3" (:x lv))
    (is= "orphaned y cut" nil (:y lv))
    (is= "z included" "1" (:z lv))))

;; exclusions: same lib/version on two paths, one excluding — the exclusion
;; narrows to the intersection (tools.deps test-dep-same-version-different-exclusions)
(binding [repo {'ex/a {{:fkn/version "1"} [['ex/b {:fkn/version "1" :exclusions ['ex/c]}]
                                           ['ex/d {:fkn/version "1"}]]}
                'ex/b {{:fkn/version "1"} [['ex/c {:fkn/version "1"}]]}
                'ex/c {{:fkn/version "1"} nil}
                'ex/d {{:fkn/version "1"} [['ex/b {:fkn/version "1"}]]}}]
  (is= "exclusion narrows when same version seen without it"
       #{'ex/a 'ex/b 'ex/c 'ex/d}
       (set (keys (libs {'ex/a {:fkn/version "1"}})))))

(binding [repo {'ex2/a {{:fkn/version "1"} [['ex2/b {:fkn/version "1" :exclusions ['ex2/c]}]]}
                'ex2/b {{:fkn/version "1"} [['ex2/c {:fkn/version "1"}]
                                            ['ex2/d {:fkn/version "1"}]]}
                'ex2/c {{:fkn/version "1"} nil}
                'ex2/d {{:fkn/version "1"} nil}}]
  (is= "excluded transitive dep is cut" #{'ex2/a 'ex2/b 'ex2/d}
       (set (keys (libs {'ex2/a {:fkn/version "1"}})))))

;;;; Maven version comparator ordering

(defn- cmp
  "Through the :mvn method, so this pins the comparator the resolver really uses."
  [a b]
  (ext/compare-versions 'a/b {:mvn/version a} {:mvn/version b}))
(defn- lt [a b] (is= (str a " < " b) true (neg? (cmp a b))))
(defn- veq [a b] (is= (str a " = " b) 0 (cmp a b)))

(lt "1.2.3" "1.2.10")
(lt "1.9.0" "1.10.0")
(lt "1.0-alpha" "1.0-beta")
(lt "1.0-beta" "1.0-rc1")
(lt "1.0-rc1" "1.0")
(lt "1.0-SNAPSHOT" "1.0")
(lt "1.0-alpha1" "1.0-alpha2")
(lt "1.0" "1.0.1")
(lt "1.0" "1.0-sp1")
(lt "0.9" "1.0")
(veq "1.0" "1.0.0")
(veq "1.0" "1.0-final")
(veq "1.0-ga" "1.0.0-release")
(lt "1.0a1" "1.0")
;; a dash opens a sub-list, which sorts under an integer in the same position
(lt "1.0-1" "1.0.1")

;;;; unresolvable Maven deps abort resolution (jolt-ktiz.3, jolt-ktiz.7)
;;
;; The behaviour change worth pinning: a dep that could not be OBTAINED used to
;; leave procurement with no root, which the expansion treats exactly like a jar
;; that carries no jolt source — contributing nothing, silently. tools.deps
;; aborts ("Error building classpath. The following artifacts could not be
;; resolved:", exit 1) for a missing artifact and an unreachable repository
;; alike, verified against Clojure CLI 1.12.5.1654, and jolt already did it for
;; git deps. Offline: drives the registry directly rather than a real fetch.
(let [note (var jolt.deps/note-unresolvable!)
      fail (var jolt.deps/fail-unresolvable!)
      unres (var jolt.deps/*unresolvable*)]
  ;; nothing recorded: resolution proceeds
  (is= "no unresolvable deps does not throw" true
       (with-bindings {unres (atom [])} (fail) true))
  ;; one recorded: throws, and the message names the coordinate and the reason
  (let [msg (with-bindings {unres (atom [])}
              (note 'org.clojure/spec.alpha "0.5.238" "could not be fetched: reset")
              (try (fail) nil (catch :default e (ex-message e))))]
    (is= "an unresolvable dep aborts resolution" true (some? msg))
    (is= "the message names the coordinate" true
         (str/includes? (str msg) "org.clojure/spec.alpha 0.5.238"))
    (is= "the message keeps the reason, not a generic 'not found'" true
         (str/includes? (str msg) "could not be fetched: reset"))
    (is= "the message is the tools.deps one" true
         (str/includes? (str msg) "could not be resolved")))
  ;; every failure is reported together, not one build at a time
  (let [msg (with-bindings {unres (atom [])}
              (note 'a/one "1.0" "not found in any repository (tried r1)")
              (note 'b/two "2.0" "could not be fetched: 503")
              (try (fail) nil (catch :default e (ex-message e))))]
    (is= "both unresolvable deps are named at once" true
         (and (str/includes? (str msg) "a/one 1.0")
              (str/includes? (str msg) "b/two 2.0")))))

;;;; :jolt/native dedup identity

(let [native-key (var jolt.deps.declarations/native-key)
      dedup-by (var jolt.deps/dedup-by)]
  ;; The keys a spec's candidates are declared under are the ones
  ;; current-platform selects with. native-key read :win, which it never
  ;; produces, so two Windows-only specs with no :name both keyed on an empty
  ;; vector and dedup-by dropped the second (jolt-ajd).
  (let [a {:windows ["sqlite3.dll"]}
        b {:windows ["libcrypto-3-x64.dll"]}]
    (is= "Windows-only specs key distinctly" true
         (not= (native-key a) (native-key b)))
    (is= "Windows-only specs both survive dedup" [a b] (dedup-by native-key [a b])))
  (is= "a Windows candidate is part of the identity"
       (native-key {:windows ["sqlite3.dll"]})
       (native-key {:windows "sqlite3.dll"}))
  (is= "the same Windows lib from two deps reconciles to one"
       [{:windows ["sqlite3.dll"] :jolt.deps/root "/a"}]
       (dedup-by native-key [{:windows ["sqlite3.dll"] :jolt.deps/root "/a"}
                             {:windows ["sqlite3.dll"] :jolt.deps/root "/b"}]))

  ;; Every platform key contributes, and :name still overrides all of them.
  (is= "each platform key contributes to the identity" 3
       (count (dedup-by native-key [{:darwin ["libz.dylib"]}
                                    {:linux ["libz.so.1"]}
                                    {:windows ["zlib1.dll"]}])))
  (is= "a :name reconciles specs whose candidates differ" 1
       (count (dedup-by native-key [{:name "z" :linux ["libz.so.1"]}
                                    {:name "z" :windows ["zlib1.dll"]}])))
  (is= "a :process lib keys on the flag, not on candidates" 1
       (count (dedup-by native-key [{:process true :name "c"}
                                    {:process true :name "c" :linux ["libc.so.6"]}])))

  ;; A spec with no :name and no candidate under any platform key — a
  ;; :static-only lib, or a key no platform selects — falls back to its own
  ;; shape rather than to one shared empty identity.
  (is= "static-only specs stay distinct" 2
       (count (dedup-by native-key [{:static {:archive "native/libfoo.a"}}
                                    {:static {:archive "native/libbar.a"}}])))
  (is= "an identical static-only spec from two roots reconciles" 1
       (count (dedup-by native-key
                        [{:static {:archive "native/libfoo.a"} :jolt.deps/root "/a"}
                         {:static {:archive "native/libfoo.a"} :jolt.deps/root "/b"}]))))

;;;; :jolt/native reconciliation — a second spec fills in the keys the first omits

;; dedup-by is winner-takes-all and the project's own specs run first, so an app
;; that only wanted to ADD the :windows candidates a dependency never declared
;; had to restate that dependency's :darwin and :linux lists verbatim — and a
;; windows-only project entry deduped the dependency away and broke the other
;; two platforms instead (jolt-lang/jolt#989). reconcile-natives overlays.
(let [reconcile (var jolt.deps.declarations/reconcile-natives)
      project {:name "z" :windows ["zlib1.dll"] :jolt.deps/root "/app"}
      dep     {:name "z" :linux ["libz.so.1"] :darwin ["libz.dylib"]
               :jolt.deps/root "/dep"}]
  (is= "the project adds a platform without restating the others"
       [{:name "z" :windows ["zlib1.dll"] :jolt.deps/root "/app"
         :linux ["libz.so.1"] :darwin ["libz.dylib"]
         :jolt.deps/roots {:linux "/dep" :darwin "/dep"}}]
       (reconcile [project dep]))
  ;; the winner still wins every key it declares — an app override is an
  ;; override, not a merge of candidate lists
  (is= "a key the winner declares is not overlaid"
       ["zlib1.dll"]
       (:windows (first (reconcile [project (assoc dep :windows ["other.dll"])])))))

;; The root travels with the candidates it belongs to. Without it a dependency's
;; relative "native/libfoo.so" would resolve against whichever deps.edn won the
;; identity, which is exactly the directory it is not in.
(let [reconcile (var jolt.deps.declarations/reconcile-natives)]
  (is= "an overlaid key carries the declaring root"
       {:linux "/dep"}
       (:jolt.deps/roots
        (first (reconcile [{:name "foo" :windows ["foo.dll"] :jolt.deps/root "/app"}
                           {:name "foo" :linux ["native/libfoo.so"] :jolt.deps/root "/dep"}]))))
  ;; a rootless spec (an older cpcache entry, or a caller that built the map)
  ;; contributes its candidates and no root, rather than a nil one
  (is= "a rootless overlay records no root"
       nil
       (:jolt.deps/roots
        (first (reconcile [{:name "foo" :windows ["foo.dll"]}
                           {:name "foo" :linux ["libfoo.so"]}]))))
  ;; first-inclusion order is what the loader loads in, so it is preserved
  (is= "first-inclusion order is preserved"
       ["a" "b"]
       (mapv :name (reconcile [{:name "a" :linux ["liba.so"]}
                               {:name "b" :linux ["libb.so"]}
                               {:name "a" :windows ["a.dll"]}])))
  ;; specs that are not the same library are untouched by any of this
  (is= "distinct libraries do not merge" 2
       (count (reconcile [{:name "a" :linux ["liba.so"]}
                          {:name "b" :windows ["b.dll"]}]))))

;; A dependency's spec carries its source roots, and loads on the first require
;; of a namespace from them (jolt.main.natives load-project-natives!). One library two
;; dependencies declare loads with whichever is required first; one the project
;; declares itself, or a dependency marks :eager, loads at startup.
(let [reconcile (var jolt.deps.declarations/reconcile-natives)
      native-key (var jolt.deps.declarations/native-key)
      a {:name "ssl" :linux ["libssl.so.3"] :jolt.deps/root "/a"
         :jolt.deps/lib "x/a" :jolt.deps/paths ["/a/src"]}
      b {:name "ssl" :linux ["libssl.so.3"] :jolt.deps/root "/b"
         :jolt.deps/lib "x/b" :jolt.deps/paths ["/b/src" "/b/resources"]}]
  (is= "a library two dependencies declare loads from either's roots"
       ["/a/src" "/b/src" "/b/resources"]
       (:jolt.deps/paths (first (reconcile [a b]))))
  (is= "...and is one load" 1 (count (reconcile [a b])))
  (is= "the project declaring it keeps it eager"
       nil
       (:jolt.deps/paths (first (reconcile [{:name "ssl" :linux ["libssl.so.3"]
                                             :jolt.deps/root "/app"}
                                            a]))))
  (is= "a dependency marking it :eager makes it eager"
       nil
       (:jolt.deps/paths (first (reconcile [a (assoc b :eager true)]))))
  (is= "the dependency's roots and coordinate are not part of the identity" 1
       (count (distinct (map native-key [(dissoc a :name :linux) (dissoc b :name :linux)])))))

;;;; :jolt/tree-shake {:allow-dynamic […]} → "ns/name" strings

(let [allow-dynamic-entries (var jolt.deps.declarations/allow-dynamic-entries)]
  ;; The list travels to the Scheme build driver as strings — the shape
  ;; dce-bail-scan keys its allow set on — so a symbol is rendered as written.
  (is= "symbols render as ns/name strings"
       ["clojure.spec.alpha/res" "clojure.spec.gen.alpha/dynaload"]
       (allow-dynamic-entries {:jolt/tree-shake {:allow-dynamic '[clojure.spec.alpha/res
                                                                  clojure.spec.gen.alpha/dynaload]}}))
  (is= "a string entry is taken as written"
       ["a.b/c"]
       (allow-dynamic-entries {:jolt/tree-shake {:allow-dynamic ["a.b/c"]}}))
  (is= "no key is the empty list, not nil" [] (allow-dynamic-entries {}))
  (is= "the key without :allow-dynamic is the empty list" []
       (allow-dynamic-entries {:jolt/tree-shake {}})))

;; Two deps.edn sources in the chain both declaring :jolt/tree-shake: the vouch
;; lists union, in chain order and without duplicates. tools.deps' generic merge
;; is one level deep, so the later source's {:allow-dynamic [...]} used to
;; REPLACE the earlier one's and a user-file vouch silently dropped the project's.
(let [merge-edns (var jolt.deps.edn/merge-edns)]
  (is= "merge-edns unions :allow-dynamic across sources, in order, deduplicated"
       {:paths ["src"] :jolt/tree-shake {:allow-dynamic '[a.b/c d.e/f g.h/i]}}
       (merge-edns [{:jolt/tree-shake {:allow-dynamic '[a.b/c d.e/f]}}
                    {:paths ["src"] :jolt/tree-shake {:allow-dynamic '[d.e/f g.h/i]}}]))
  (is= "a source without the key leaves the other's list alone"
       {:jolt/tree-shake {:allow-dynamic '[a.b/c]}}
       (merge-edns [{:jolt/tree-shake {:allow-dynamic '[a.b/c]}} {} nil]))
  (is= "no source with the key means no key"
       {:paths ["src"]}
       (merge-edns [{:paths ["src"]} {}])))

;; The union itself, against the committed shake fixture: the app's own entry
;; comes first, the :local/root library's after it, and both arrive — the
;; build-level gate (make shakelocal) can only show that the shake ran, not
;; which declaration got it there. Relative to the repo root, like the "."
;; base-dir the resolve-deps cases above use.
(is= "resolve-project unions the project's list with its :local/root dep's, project first"
     ["app.core/res" "allowlib.core/dynaload"]
     (:allow-dynamic (deps/resolve-project "test/chez/allow-dynamic-app")))

;; A failed git clone is scrubbed with delete-tree! before the next attempt.
;; Git writes its objects read-only, and Windows refuses to delete a read-only
;; file, so the scrub used to leave the partial clone behind and every retry
;; failed with "destination path already exists".
(let [root (str (System/getProperty "java.io.tmpdir") "/delete-tree-" (System/currentTimeMillis))
      obj (str root "/.git/objects/pack/pack-1.pack")]
  (jolt.host/mkdirs! (str root "/.git/objects/pack"))
  (spit obj "pack")
  (.setReadOnly (java.io.File. obj))
  (is= "delete-tree! removes a tree holding a read-only file" true (jolt.host/delete-tree! root))
  (is= "and nothing of it is left" false (jolt.host/file-exists? root)))

;; A :local/root names a directory, not a spelling of one. In a multi-module
;; project agent reaches libs as "../libs" and again through tui as
;; "../tui/../libs"; both are the same directory, so they are the same
;; coordinate (tools.deps canonicalizes the root) and there is no version
;; conflict to warn about (jolt-lang/jolt#1394).
(let [root (str (System/getProperty "java.io.tmpdir") "/local-diamond-" (System/currentTimeMillis))
      mod (fn [m deps] (jolt.host/mkdirs! (str root "/modules/" m "/src"))
            (spit (str root "/modules/" m "/deps.edn") (pr-str {:paths ["src"] :deps deps})))
      _ (do (mod "libs" {})
            (mod "tui" {'k/libs {:local/root "../libs"}})
            (mod "agent" {'k/libs {:local/root "../libs"} 'k/tui {:local/root "../tui"}}))
      err (java.io.StringWriter.)
      result (binding [*err* err]
               (deps/resolve-deps {'k/agent {:local/root "modules/agent"}} root nil))]
  (is= "the same local dir reached by two spellings is one coordinate, not a conflict"
       "" (str err))
  (is= "and every local lib resolves once"
       '#{k/agent k/tui k/libs} (set (keys (:libs result))))
  (jolt.host/delete-tree! root))

;; The cache key's walk over local deps is bounded by the dirs it has seen. Seen
;; as spellings, a "../" cycle (a -> ../b -> ../a) never repeats one — every hop
;; grows the path — so the walk never ended.
(let [root (str (System/getProperty "java.io.tmpdir") "/local-cycle-" (System/currentTimeMillis))
      mod (fn [m deps] (jolt.host/mkdirs! (str root "/" m))
            (spit (str root "/" m "/deps.edn") (pr-str {:deps deps})))
      _ (do (mod "a" {'k/b {:local/root "../b"}})
            (mod "b" {'k/a {:local/root "../a"}}))
      walk (var jolt.deps/local-deps-edn-paths)
      paths (deref (future (walk {'k/a {:local/root "a"}} root)) 10000 :timed-out)]
  (is= "a ../ local cycle visits each deps.edn once"
       2 (if (= :timed-out paths) paths (count paths)))
  (jolt.host/delete-tree! root))

;;;; precedence: the closer declaration wins, key by key
;; The project merges over library A, and A over the library B it depends on —
;; even when the project names B itself ahead of A, which the breadth-first
;; inclusion order used to put first. deps.local.edn is closer than the project.
(let [root (str (System/getProperty "java.io.tmpdir") "/precedence-" (System/currentTimeMillis))
      mod (fn [m edn] (jolt.host/mkdirs! (str root "/" m "/src"))
            (spit (str root "/" m "/deps.edn") (pr-str edn)))
      _ (do (mod "b" {:jolt/native [{:name "foo" :linux ["b/libfoo.so"] :darwin ["b/libfoo.dylib"]
                                      :windows ["b/foo.dll"] :static {:archive "b/libfoo.a"}
                                      :build "bnative"}
                                     {:name "qux" :linux ["b/libqux.so"]}]
                       :jolt/provides {'b.shim ['java.foo.Baz 'java.foo.Quux]}})
            (mod "a" {:deps {'p/b {:local/root "../b"}}
                      :jolt/native [{:name "foo" :linux ["a/libfoo.so"] :darwin ["a/libfoo.dylib"]
                                     :build "native"}]
                      :jolt/provides {'a.shim ['java.foo.Bar 'java.foo.Baz]}})
            (mod "c" {:jolt/provides {'c.shim ['java.foo.Quux]}})
            (mod "app" {:deps {'p/b {:local/root "../b"} 'p/a {:local/root "../a"}}
                        :jolt/native [{:name "foo" :linux ["app/libfoo.so"] :optional true}]
                        :jolt/provides {'app.shim ['java.foo.Bar]}})
            (spit (str root "/app/deps.local.edn")
                  (pr-str {:jolt/native [{:name "qux" :linux ["/opt/qux/libqux.so.2"]}]
                           :aliases {:dev {:extra-paths ["dev"]}}})))
      app (str root "/app")
      r (deps/resolve-project app [:dev])
      by-name (into {} (map (juxt :name identity)) (:natives r))
      foo (by-name "foo")
      qux (by-name "qux")
      rel (fn [p] (when p (str/replace p (str root "/app/../") "")))]
  (is= "source roots keep tools.deps' classpath order: top-level deps as declared"
       ["dev" "src" "b/src" "a/src"]
       (mapv #(-> % rel (str/replace (str app "/") "")) (:roots r)))
  (is= "the project wins the keys it declares"
       [["app/libfoo.so"] true] [(:linux foo) (:optional foo)])
  (is= "A fills what the project left out, ahead of B"
       ["a/libfoo.dylib" "a"] [(first (:darwin foo)) (rel (get-in foo [:jolt.deps/roots :darwin]))])
  (is= "B fills what A left out too, :static included, with its own root"
       [["b/foo.dll"] {:archive "b/libfoo.a"} "b"]
       [(:windows foo) (:static foo) (rel (get-in foo [:jolt.deps/roots :static]))])
  (is= "each :build stays with the deps.edn that declared it"
       {"a" "native" "b" "bnative"}
       (into {} (map (fn [[k v]] [(rel k) v])) (:jolt.deps/builds foo)))
  (is= "deps.local.edn overrides a dependency's library path"
       ["/opt/qux/libqux.so.2"] (:linux qux))
  (is= "and the library still loads on the dependency's first require"
       true (boolean (seq (:jolt.deps/paths qux))))
  (is= "deps.local.edn merges its other keys over the project's"
       true (boolean (some #(str/ends-with? % "/app/dev") (:roots r))))
  (is= "-Srepro leaves deps.local.edn out"
       ["b/libqux.so"] (:linux (some #(when (= "qux" (:name %)) %)
                                     (:natives (deps/resolve-project app [] nil {:repro? true})))))
  (is= "a closer :jolt/provides claim takes the class from a farther one"
       [["app.shim" nil "java.foo.Bar"] ["a.shim" "p/a" "java.foo.Baz"] ["b.shim" "p/b" "java.foo.Quux"]]
       (:provides r))
  (mod "app2" {:deps {'p/b {:local/root "../b"} 'p/c {:local/root "../c"}}})
  (is= "two unrelated libraries claiming one class are still refused"
       "java.foo.Quux"
       (try (deps/resolve-project (str root "/app2")) nil
            (catch Exception e (:jolt/class (ex-data e)))))
  (is= "-Sdescribe names the local file"
       (str app "/deps.local.edn") (:config-local (deps/env-info app)))
  (jolt.host/delete-tree! root))

;;;; -Scp: nothing resolves, but each library's deps.edn still declares
;; The deps.edn nearest above a given root owns it when its :paths (else src)
;; name that root, and it contributes what a resolved run reads from it.
(let [root (.getCanonicalPath (java.io.File. (str (System/getProperty "java.io.tmpdir")
                                                  "/scp-" (System/currentTimeMillis))))
      mod (fn [m edn & dirs]
            (doseq [d dirs] (jolt.host/mkdirs! (str root "/" m "/" d)))
            (spit (str root "/" m "/deps.edn") (pr-str edn)))
      _ (do (mod "lib" {:paths ["src" "resources"]
                        :jolt/native [{:name "foo" :linux ["native/libfoo.so"]}]
                        :jolt/provides {'lib.shim ['java.foo.Bar]}
                        :jolt/tree-shake {:allow-dynamic ['lib.core/res]}
                        :deps/prep-lib {:alias :build :fn 'compile :ensure "target"}}
                 "src" "resources")
            (mod "deep" {:paths ["src/main/clojure"] :jolt/provides {'deep.shim ['java.foo.Deep]}}
                 "src/main/clojure")
            (mod "old" {:jolt/min-version "999.0.0"} "src")
            ;; an umbrella deps.edn above the project, naming a directory the
            ;; project itself lists as a path: that root is the project's
            (mod "" {:paths ["shared"] :jolt/provides {'umbrella.shim ['java.foo.Umbrella]}} "shared")
            (mod "app" {:paths ["src" "../shared"]} "src")
            (spit (str root "/lib.jar") ""))
      app (str root "/app")
      cp [(str app "/src") (str root "/shared") (str root "/lib/src") (str root "/lib/resources/")
          (str root "/lib/src") (str root "/deep/src/main/clojure") (str root "/lib.jar")]
      err (fn [f] (let [w (java.io.StringWriter.)] [(binding [*err* w] (f)) (str w)]))
      [r out] (err #(deps/resolve-project app [] nil {:cp cp}))
      foo (some #(when (= "foo" (:name %)) %) (:natives r))
      ;; a library is named by its canonical directory, which Windows spells
      ;; with backslashes
      dir #(.getCanonicalPath (java.io.File. (str root "/" %)))]
  (is= "the given roots are the classpath, as given"
       (vec (distinct cp)) (:roots r))
  (is= "a library's natives are deferred on the entries that named it, once each"
       [(str root "/lib/src") (str root "/lib/resources/")] (:jolt.deps/paths foo))
  (is= "and resolve against the library's own directory"
       (dir "lib") (:jolt.deps/root foo))
  (is= ":jolt/provides comes from the library and from a deeper :paths entry, not the umbrella"
       [["lib.shim" (dir "lib") "java.foo.Bar"]
        ["deep.shim" (dir "deep") "java.foo.Deep"]]
       (:provides r))
  (is= ":jolt/tree-shake :allow-dynamic is read"
       ["lib.core/res"] (:allow-dynamic r))
  (is= ":deps/prep-lib is warned about"
       true (str/includes? out (dir "lib")))
  ;; read here rather than through resolve-project, which never refuses a
  ;; source build: its "dev" version has no floor to fall below
  (is= ":jolt/min-version is collected for the floor check"
       [[(dir "old") "999.0.0"]]
       (:min-versions (jolt.deps.cp/cp-declarations app [] {} [(str root "/old/src")])))
  (is= "a root that does not exist declares nothing"
       [] (:provides (deps/resolve-project app [] nil {:cp [(str root "/nope/src")]})))
  (jolt.host/delete-tree! root))

;;;; -Scp precedence: a library over the libraries it depends on
;; Nothing is resolved under -Scp, but each found library's own :deps still say
;; which found libraries it depends on: a :local/root by directory, a git or
;; Maven coordinate by the lib name and version its checkout path carries. A
;; closer :jolt/provides claim then wins as it does in a resolved run, and the
;; rows name each library by the coordinate its dependent wrote.
(let [root (.getCanonicalPath (java.io.File. (str (System/getProperty "java.io.tmpdir")
                                                  "/scp-prec-" (System/currentTimeMillis))))
      sha "0123456789abcdef0123456789abcdef01234567"
      mod (fn [m edn]
            (jolt.host/mkdirs! (str root "/" m "/src"))
            (spit (str root "/" m "/deps.edn") (pr-str edn)))
      src #(str root "/" % "/src")
      _ (do (mod "b" {:jolt/provides {'b.shim ['java.foo.Baz 'java.foo.Quux]}})
            (mod "a" {:deps {'p/b {:local/root "../b"}}
                      :jolt/provides {'a.shim ['java.foo.Baz]}})
            ;; a tools.gitlibs checkout, jolt's own clone cache, a Maven layout
            (mod (str "gitlibs/libs/io.github.x/gshim/" sha) {:jolt/provides {'g.shim ['java.foo.G]}})
            (mod (str "jgit/https___github.com_x_jshim.git/" sha) {:jolt/provides {'j.shim ['java.foo.J]}})
            (mod "m2/org/example/mshim/1.2.0" {:jolt/provides {'m.shim ['java.foo.M]}})
            (mod "c" {:deps {'io.github.x/gshim {:git/sha sha}
                             'x/jshim {:git/url "https://github.com/x/jshim.git" :git/sha sha}
                             'org.example/mshim {:mvn/version "1.2.0"}}
                      :jolt/provides {'c.shim ['java.foo.G 'java.foo.J 'java.foo.M]}})
            (mod "u1" {:jolt/provides {'u1.shim ['java.foo.U]}})
            (mod "u2" {:jolt/provides {'u2.shim ['java.foo.U]}})
            (mod "app" {:deps {'p/a {:local/root "../a"} 'p/c {:local/root "../c"}}})
            (mod "app2" {:deps {'p/u1 {:local/root "../u1"} 'p/u2 {:local/root "../u2"}}}))
      scp (fn [app cp] (deps/resolve-project (str root "/" app) [] nil {:cp (mapv src cp)}))]
  (is= "-Scp: a library's claim takes the class from the :local/root it depends on"
       [["a.shim" "p/a" "java.foo.Baz"] ["b.shim" "p/b" "java.foo.Quux"]]
       (:provides (scp "app" ["b" "a"])))
  (is= "-Scp: and from git and Maven dependencies found by their checkout paths"
       [["c.shim" "p/c" "java.foo.G" "java.foo.J" "java.foo.M"]]
       (:provides (scp "app" [(str "gitlibs/libs/io.github.x/gshim/" sha)
                              (str "jgit/https___github.com_x_jshim.git/" sha)
                              "m2/org/example/mshim/1.2.0" "c"])))
  (is= "-Scp: a path whose version is not the one depended on is no edge"
       "java.foo.M"
       (try (mod "m2/org/example/mshim/9.9.9" {:jolt/provides {'m.shim ['java.foo.M]}})
            (scp "app" ["m2/org/example/mshim/9.9.9" "c"]) nil
            (catch Exception e (:jolt/class (ex-data e)))))
  (is= "-Scp: two unrelated libraries claiming one class are still refused"
       "java.foo.U"
       (try (scp "app2" ["u1" "u2"]) nil
            (catch Exception e (:jolt/class (ex-data e)))))
  (jolt.host/delete-tree! root))

;;;; jolt.configure: discovery without a pkg-config, ldconfig or brew process
(require 'jolt.configure)
(let [pc (jolt.configure/parse-pc
          "prefix=/opt/foo\nlibdir=${prefix}/lib\n# c\nName: foo\nVersion: 1.2\nLibs: -L${libdir} -lfoo\n")]
  (is= ".pc variables expand" "/opt/foo/lib" (get-in pc [:vars "libdir"]))
  (is= ".pc fields expand" "-L/opt/foo/lib -lfoo" (get-in pc [:fields "Libs"])))
(is= "the soname ranks ahead of the file it links to, the newest soname first"
     ["libz.so" "libz.so.2" "libz.so.1" "libz.so.1.2.11"]
     (vec ((var jolt.configure/rank) ["libz.so.1.2.11" "libz.so.1" "libz.so" "libz.so.2"] [])))
(is= "a candidate the spec names ranks first"
     "libz.so.1" (first ((var jolt.configure/rank) ["libz.so.1" "libz.so"] ["libz.so.1"])))
(is= "a found path is recorded for this platform, other keys kept"
     {:aliases {:x {}}
      :jolt/native [{:name "foo" :darwin ["/d/libfoo.dylib"] :linux ["/l/libfoo.so.1"]}
                    {:name "bar" :linux ["/l/libbar.so"]}]}
     (jolt.configure/merge-found
      {:aliases {:x {}} :jolt/native [{:name "foo" :darwin ["/d/libfoo.dylib"]}]}
      [{:name "foo" :status :found :path "/l/libfoo.so.1"}
       {:name "bar" :status :found :path "/l/libbar.so"}
       {:name "baz" :status :missing}]
      :linux))
(let [root (str (System/getProperty "java.io.tmpdir") "/configure-" (System/currentTimeMillis))
      lib (str root "/lib")]
  (jolt.host/mkdirs! lib)
  ;; named the way the running platform names a shared library: the soname
  ;; is preferred over the fuller version it links to
  (let [[want other] (case (jolt.configure/platform)
                       :darwin  ["libjoltfake.3.dylib" "libjoltfake.3.1.0.dylib"]
                       :windows ["libjoltfake-3.dll" nil]
                       ["libjoltfake.so.3" "libjoltfake.so.3.1.0"])]
    (spit (str lib "/" want) "")
    (when other (spit (str lib "/" other) ""))
    (is= "a :search directory is looked in, relative to the declaring deps.edn"
       {:path (str lib "/" want) :via :search}
       (jolt.configure/find-library {:name "joltfake" :search ["lib"] :jolt.deps/root root}
                                    {:verify? false})))
  ;; locate opens what it returns, so it needs a real library under the name:
  ;; a copy of the zlib the runtime already links, where one is on disk.
  (when-let [z (first (filter #(.isFile (java.io.File. ^String %))
                              ["/lib/x86_64-linux-gnu/libz.so.1" "/usr/lib/x86_64-linux-gnu/libz.so.1"
                               "/usr/lib/libz.so.1" "/usr/lib64/libz.so.1" "/usr/lib/libz.dylib"]))]
    (let [named (str lib "/libjoltlocate.so.1")]
      (with-open [in (java.io.FileInputStream. ^String z)
                  out (java.io.FileOutputStream. ^String named)]
        (.transferTo in out))
      (is= "locate finds a bare filename under the declaring root's :search dirs"
           named (jolt.configure/locate {:name "joltlocate" :search ["lib"]} "libjoltlocate.so.1" root))
      (is= "and beside the declaring deps.edn first"
           named (jolt.configure/locate {:name "joltlocate"} "libjoltlocate.so.1" lib))
      (is= "a bare filename nowhere is nil"
           nil (jolt.configure/locate {:name "joltlocate"} "libjoltlocate.so.9" root))))
  (is= "a library found nowhere is nil"
       nil (jolt.configure/find-library {:name "joltfake-absent"} {:verify? false}))
  (jolt.host/delete-tree! root))

;; `jolt run configure --dry-run sqlite3`: a task's default parse would read
;; "sqlite3" as --dry-run's value and drop every positional, so configure!
;; carries its own babashka.cli spec.
(require 'babashka.cli)
(is= "configure!'s cli spec collects library names and boolean flags"
     {:dry-run true :all true :libs ["sqlite3" "z"]}
     (babashka.cli/parse-opts ["--dry-run" "sqlite3" "--all" "z"]
                              (:org.babashka/cli (meta (var jolt.configure/configure!)))))

;;;; jolt.configure: a versioned declaration names one file
(let [pc (jolt.configure/parse-pc "prefix=${pcfiledir}/../..\nlibdir=${prefix}/lib\n"
                                  "/x/lib/pkgconfig")]
  (is= ".pc ${pcfiledir} is the .pc file's directory"
       "/x/lib/pkgconfig/../../lib" (get-in pc [:vars "libdir"])))
(let [root (str (System/getProperty "java.io.tmpdir") "/configure-ver-" (System/currentTimeMillis))
      plat (jolt.configure/platform)]
  (when (#{:darwin :linux} plat)
    (let [[want newer plain] (case plat
                               :darwin ["libjoltver.3.dylib" "libjoltver.4.dylib" "libjoltver.dylib"]
                               ["libjoltver.so.3" "libjoltver.so.4" "libjoltver.so"])
          spec {:name "joltver" :search ["a" "b"] plat [want] :jolt.deps/root root}]
      (jolt.host/mkdirs! (str root "/a"))
      (jolt.host/mkdirs! (str root "/b"))
      (spit (str root "/a/" newer) "")
      (spit (str root "/a/" plain) "")
      (is= "a versioned declaration does not take another version of the library"
           nil (jolt.configure/find-library spec {:verify? false}))
      (spit (str root "/b/" want) "")
      (is= "it takes the file it names, wherever that is"
           {:path (str root "/b/" want) :via :search}
           (jolt.configure/find-library spec {:verify? false}))
      (is= "an unversioned declaration still matches by name"
           (str root "/a/" plain)
           (:path (jolt.configure/find-library (assoc spec plat [plain]) {:verify? false})))))
  ;; Homebrew's .pc files live in the Cellar, so their libdir is a versioned
  ;; path an upgrade deletes; the opt/ link names the same files stably
  (jolt.host/mkdirs! (str root "/Cellar/foo/1.2/lib"))
  (jolt.host/mkdirs! (str root "/opt/foo/lib"))
  (is= "a Cellar path is recorded through Homebrew's opt/ link"
       (str root "/opt/foo/lib")
       ((var jolt.configure/brew-stable-path) (str root "/Cellar/foo/1.2/lib")))
  (is= "a path with no opt/ link is kept"
       (str root "/Cellar/bar/1.0/lib")
       ((var jolt.configure/brew-stable-path) (str root "/Cellar/bar/1.0/lib")))
  (jolt.host/delete-tree! root))

;;;; deps.local.edn: what it may and may not do
(let [root (str (System/getProperty "java.io.tmpdir") "/local-edn-" (System/currentTimeMillis))
      app (str root "/app")
      other (str root "/other")
      err (fn [f] (let [w (java.io.StringWriter.)] [(binding [*err* w] (f)) (str w)]))]
  (jolt.host/mkdirs! (str app "/src"))
  (jolt.host/mkdirs! (str app "/xdep/src"))
  (jolt.host/mkdirs! other)
  (spit (str app "/deps.edn")
        (pr-str {:jolt/native [{:name "z" :linux ["libz.so.1"] :darwin ["libz.dylib"]}]
                 :tasks {'base 1}}))
  (spit (str app "/xdep/deps.edn") (pr-str {:paths ["src"]}))
  (spit (str app "/deps.local.edn")
        (pr-str {:jolt/native [{:name "nosuchlocal" :linux ["libnosuchlocal.so"]}]
                 :tasks {'localtask 1}}))
  (let [[r out] (err #(deps/resolve-project app))]
    (is= "a deps.local.edn spec that overrides nothing is not a project native"
         ["z"] (mapv :name (:natives r)))
    (is= "and is reported, naming the file and the spec"
         true (boolean (and (str/includes? out "deps.local.edn")
                            (str/includes? out "nosuchlocal")))))
  (is= "deps.local.edn :tasks are listed"
       true (contains? (deps/project-tasks app) 'localtask))
  (is= "-Srepro leaves deps.local.edn's :tasks out"
       false (contains? (deps/project-tasks app true) 'localtask))
  ;; $JOLT_DEPS_LOCAL naming a file elsewhere: its paths are the project's
  (spit (str other "/x.edn")
        (pr-str {:jolt/native [{:name "z" :linux ["native/libz.so"] :darwin ["native/libz.dylib"]}]
                 :deps {'x/dep {:local/root "xdep"}}}))
  (jolt.host/setenv! "JOLT_DEPS_LOCAL" (str other "/x.edn"))
  (try
    (let [r (deps/resolve-project app)
          z (some #(when (= "z" (:name %)) %) (:natives r))]
      (is= "a :jolt/native path in $JOLT_DEPS_LOCAL resolves against the project"
           app (or (get-in z [:jolt.deps/roots (jolt.configure/platform)]) (:jolt.deps/root z)))
      (is= "and so does a :local/root"
           true (boolean (some #(= (str app "/xdep/src") %) (:roots r)))))
    (jolt.host/setenv! "JOLT_DEPS_LOCAL" (str other "/missing.edn"))
    (let [[_ out] (err #(do (deps/resolve-project app) (deps/project-tasks app)))]
      (is= "a missing $JOLT_DEPS_LOCAL file is reported once"
           1 (count (re-seq #"JOLT_DEPS_LOCAL names" out))))
    (finally (jolt.host/setenv! "JOLT_DEPS_LOCAL" "")))
  (jolt.host/delete-tree! root))

;; `jolt -A:release build` reads the alias's :jolt/build: an alias is how a
;; project keeps a release profile, and reading only the top-level map built it
;; as a plain build without a word.
(let [dir (str (System/getProperty "java.io.tmpdir") "/jolt-alias-build-" (System/nanoTime))
      _ (.mkdirs (java.io.File. (str dir "/src")))
      _ (spit (str dir "/deps.edn")
              (pr-str {:paths ["src"]
                       :jolt/build {:embed ["resources"] :trace true}
                       :jolt/tree-shake {:allow-dynamic ['a/b]}
                       :aliases {:release {:jolt/build {:opt true :closed-world true
                                                        :embed ["extra"] :trace false}
                                           :jolt/tree-shake {:allow-dynamic ['c/d]}}
                                 :more {:jolt/build {:embed ["more"] :trace true}
                                        :jolt/tree-shake {:allow-dynamic ['e/f]}}}}))
      plain (deps/resolve-project dir)
      release (deps/resolve-project dir [:release])
      both (deps/resolve-project dir [:release :more])]
  (is= "without the alias, the project's :jolt/build"
       {:embed ["resources"] :trace true} (:build plain))
  (is= "an alias's :jolt/build merges over the project's, list keys appended"
       {:embed ["resources" "extra"] :trace false :opt true :closed-world true}
       (:build release))
  (is= "and its embed dirs are embedded"
       ["resources" "extra"]
       (mapv #(.getName (java.io.File. %)) (:embed-dirs release)))
  (is= "an alias's :jolt/tree-shake vouches beside the project's"
       ["a/b" "c/d"] (vec (:allow-dynamic release)))
  (is= "two aliases' list keys add up too, scalars last-wins"
       {:embed ["resources" "extra" "more"] :trace true :opt true :closed-world true}
       (:build both))
  (is= "and so do two aliases' :allow-dynamic lists"
       ["a/b" "c/d" "e/f"] (vec (:allow-dynamic both))))

(let [pom (java.io.File/createTempFile "jolt-local-pom" ".xml")]
  (try
    (spit pom "<project><dependencies>
      <dependency><groupId>lib</groupId><artifactId>one</artifactId><version>1</version>
        <exclusions>
          <exclusion><groupId>old</groupId><artifactId>runner</artifactId></exclusion>
          <exclusion><groupId>test</groupId><artifactId>tools</artifactId></exclusion>
        </exclusions></dependency>
      <dependency><groupId>lib</groupId><artifactId>two</artifactId><version>2</version></dependency>
      </dependencies></project>")
    (is= "fallback POM keeps exclusions scoped to the declaring dependency"
         '{lib/one {:mvn/version "1" :exclusions #{old/runner test/tools}}
           lib/two {:mvn/version "2"}}
         (#'jolt.deps/raw-pom-deps-from (.getPath pom)))
    (finally (.delete pom))))

(println (str "deps-expand: " (- @checks @failures) "/" @checks " passed"))
(when (pos? @failures)
  (System/exit 1))
