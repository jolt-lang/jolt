#!/bin/sh
# Regression tests for Phase 2 (#2590): lazy compiled units & seekable app_lazy.blob
# in `jolt build` (Tier 1 default, Tier 2 --lazy-ns, and --no-lazy-ns).

set -e

root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-target/release/jolt}"
if [ ! -x "$jolt" ]; then
  echo "FAIL: $jolt not built — run 'make testbin' first" >&2
  exit 1
fi

pass=0
fails=0
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

check() {
  name="$1"; want="$2"; got="$3"
  if [ "$got" = "$want" ]; then
    echo "PASS: $name"; pass=$((pass+1))
  else
    echo "FAIL: $name"
    echo "  want: $want"
    echo "  got:  $got"
    fails=$((fails+1))
  fi
}

mkdir -p "$tmp/src/lazyapp" "$tmp/res"

cat > "$tmp/deps.edn" <<'EDN'
{:paths ["src"]
 :jolt/provides {lazyapp.prov ["lazyapp.FakeService"]}
 :jolt/build {:embed ["res"]
              :include [lazyapp.inc]}}
EDN

printf 'hello-from-lazy-blob' > "$tmp/res/hello.txt"

cat > "$tmp/src/lazyapp/pure.clj" <<'CLJ'
(ns lazyapp.pure)

(def ^:dynamic *dyn* 10)
(def counter (atom 0))
(def root-val 5)

(defn ^{:doc "pure helper doc"} compute [x]
  (+ x *dyn* 32))

(defn read-dyn [] *dyn*)
CLJ

cat > "$tmp/src/lazyapp/rec.clj" <<'CLJ'
(ns lazyapp.rec)

(defprotocol Measurable
  (measure [this]))

(defrecord Box [v]
  Measurable
  (measure [_] (* v 6)))
CLJ

cat > "$tmp/src/lazyapp/dispatch.clj" <<'CLJ'
(ns lazyapp.dispatch)

(defmulti handle identity)
(defmethod handle :default [_] :missing)
CLJ

cat > "$tmp/src/lazyapp/effect.clj" <<'CLJ'
(ns lazyapp.effect
  (:require [lazyapp.dispatch :as d]))

(defmethod d/handle :eff [_] :effect-registered)
CLJ

cat > "$tmp/src/lazyapp/inc.clj" <<'CLJ'
(ns lazyapp.inc)

(defn included-fn [x] (str "inc:" x))
CLJ

cat > "$tmp/src/lazyapp/prov.clj" <<'CLJ'
(ns lazyapp.prov)

(__register-class-statics! "lazyapp.FakeService"
  {"ping" (fn [] "pong-from-provider")})
(__register-class-statics! "FakeService"
  {"ping" (fn [] "pong-from-provider")})
CLJ

cat > "$tmp/src/lazyapp/my_rec.clj" <<'CLJ'
(ns lazyapp.my-rec)

(defprotocol HyphenProto
  (hval [this]))

(defrecord HyphenBox [v]
  HyphenProto
  (hval [_] (* v 3)))

(defrecord Duration [x])
(defrecord Node [tag])
CLJ

cat > "$tmp/src/lazyapp/other_node.clj" <<'CLJ'
(ns lazyapp.other-node)

(defrecord Node [other])
CLJ

cat > "$tmp/src/lazyapp/ext_proto.clj" <<'CLJ'
(ns lazyapp.ext-proto)

(defprotocol ExtProto
  (ep-val [this]))
CLJ

cat > "$tmp/src/lazyapp/ext_impl.clj" <<'CLJ'
(ns lazyapp.ext-impl
  (:require [lazyapp.ext-proto :as ep]))

(defrecord ExtRec [v]
  ep/ExtProto
  (ep-val [_] v))
CLJ

cat > "$tmp/src/lazyapp/core.clj" <<'CLJ'
(ns lazyapp.core
  (:require [clojure.java.io :as io]
            [lazyapp.pure :as pure]
            [lazyapp.rec :as rec]
            [lazyapp.my-rec :as hrec]
            [lazyapp.other-node :as onode]
            [lazyapp.ext-proto :as ep]
            [lazyapp.ext-impl]
            [lazyapp.dispatch :as d]
            [lazyapp.effect])
  (:import [lazyapp.my_rec HyphenBox HyphenProto]
           [java.time Duration]))

(defn -main [& args]
  (case (first args)
    "--version"
    (println "lazyapp 1.0.0")

    "--effect"
    (println (d/handle :eff))

    "--lazy-fn"
    (println (pure/compute 0))

    "--var-identity"
    (let [v1 #'lazyapp.pure/compute
          v2 (resolve 'lazyapp.pure/compute)
          doc (:doc (meta v1))
          b1 (bound? #'lazyapp.pure/*dyn*)
          d1 (binding [lazyapp.pure/*dyn* 99] (pure/read-dyn))
          r1 (alter-var-root #'lazyapp.pure/root-val + 7)]
      (println (pr-str [(identical? v1 v2) doc b1 d1 r1 pure/root-val])))

    "--ns-publics"
    (println (contains? (ns-publics 'lazyapp.pure) 'compute))

    "--record"
    (let [b1 (lazyapp.rec.Box. 7)
          b2 (rec/->Box 3)]
      (println (pr-str [(rec/measure b1) (rec/measure b2) (:v b1)])))

    "--hyphen-record"
    (let [b1 (HyphenBox. 7)
          b2 (lazyapp.my_rec.HyphenBox. 4)]
      (println (pr-str [(hrec/hval b1) (hrec/hval b2) (vec (HyphenBox/getBasis))
                        (.getName (Class/forName "lazyapp.my_rec.HyphenBox"))
                        (= HyphenBox (class b1)) (instance? HyphenBox b1)])))

    "--resolve-lazy-class"
    (println (pr-str [(some? (resolve 'lazyapp.rec.Box))
                      (= HyphenBox (resolve 'lazyapp.my_rec.HyphenBox))]))

    "--duration-and-nodes"
    (let [d (Duration/ofSeconds 5)
          n1 (lazyapp.my_rec.Node. :a)
          n2 (lazyapp.other_node.Node. :b)]
      (println (pr-str [(.getSeconds d) (:tag n1) (:other n2)])))

    "--remove-ns"
    (do (remove-ns 'lazyapp.pure)
        (println (pr-str [(some #(= 'lazyapp.pure (ns-name %)) (all-ns))
                          (nil? (find-ns 'lazyapp.pure))])))

    "--ns-ops"
    (let [r1 (binding [*ns* (find-ns 'lazyapp.pure)] (resolve 'compute))
          v1 (intern 'lazyapp.pure 'added-var 77)]
      (println (pr-str [(some? r1) @v1])))

    "--ext-proto"
    (println (pr-str [(extends? ep/ExtProto lazyapp.ext-impl.ExtRec)
                      (ep/ep-val (lazyapp.ext-impl.ExtRec. 9))]))

    "--lazy-proto"
    (let [cn (.getName (Class/forName "lazyapp.my_rec.HyphenProto"))
          r1 (reify HyphenProto (hval [_] 55))]
      (println (pr-str [cn (instance? HyphenProto r1) (satisfies? hrec/HyphenProto r1) (hrec/hval r1)])))

    "--include"
    (let [f (requiring-resolve 'lazyapp.inc/included-fn)]
      (println (f 42)))

    "--provider"
    (println (lazyapp.FakeService/ping))

    "--embed"
    (println (slurp (io/resource "hello.txt")))

    "--meta-watch"
    (let [fired (atom 0)
          _ (add-watch #'lazyapp.pure/*dyn* :k (fn [_ _ _ _] (swap! fired inc)))
          _ (alter-meta! #'lazyapp.pure/compute assoc :checked true)]
      (println (pr-str [@fired (:checked (meta #'lazyapp.pure/compute)) (:doc (meta #'lazyapp.pure/compute))])))

    "--concurrent"
    (let [futs (doall (for [_ (range 8)] (future (pure/compute 0))))]
      (println (pr-str (mapv deref futs))))

    (println "unknown")))
CLJ

echo "--- building default (lazy pure-def + :include + providers + :embed) ---"
(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build -m lazyapp.core -o "$tmp/bin-lazy" >/dev/null)

check "Default: --version works" "lazyapp 1.0.0" "$("$tmp/bin-lazy" --version)"
t2_ver_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --version 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"
check "Default: --version loads 0 lazy units" "0" "$t2_ver_loads"
check "Default: side-effecting defmethod ns stays eager" ":effect-registered" "$("$tmp/bin-lazy" --effect)"
t2_eff_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --effect 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"
check "Default: --effect needs 0 lazy loads" "0" "$t2_eff_loads"
check "Default: --lazy-fn loads pure ns on first call" "42" "$("$tmp/bin-lazy" --lazy-fn)"
t2_pure_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --lazy-fn 2>&1 >/dev/null | grep -c 'loading lazy unit ns:lazyapp.pure' || true)"
check "Default: --lazy-fn triggers lazy load of lazyapp.pure" "1" "$t2_pure_loads"
check "Default: var identity, meta, bound?, binding, alter-var-root" \
  '[true "pure helper doc" true 99 12 12]' \
  "$("$tmp/bin-lazy" --var-identity)"
check "Default: ns-publics forces lazy ns" "true" "$("$tmp/bin-lazy" --ns-publics)"
check "Default: defrecord ctor + protocol dispatch" "[42 18 7]" "$("$tmp/bin-lazy" --record)"
check "Default: hyphenated ns defrecord ctor/getBasis/Class/forName autoloads lazy unit" \
  '[21 12 [v] "lazyapp.my_rec.HyphenBox" true true]' "$("$tmp/bin-lazy" --hyphen-record)"
check "Default: resolve finds unforced lazy defrecord classes" "[true true]" "$("$tmp/bin-lazy" --resolve-lazy-class)"
check "Default: lazy defrecord Duration does not hijack java.time.Duration and duplicate Node records autoload" "[5 :a :b]" "$("$tmp/bin-lazy" --duration-and-nodes)"
check "Default: remove-ns drops lazy unit from all-ns and find-ns" "[nil true]" "$("$tmp/bin-lazy" --remove-ns)"
check "Default: binding *ns* resolve and intern force lazy unit cleanly" "[true 77]" "$("$tmp/bin-lazy" --ns-ops)"
check "Default: inline impl of external protocol stays eager for extends?" "[true 9]" "$("$tmp/bin-lazy" --ext-proto)"
t2_ext_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --ext-proto 2>&1 >/dev/null | grep -c 'loading lazy unit ns:lazyapp.ext-impl' || true)"
check "Default: lazyapp.ext-impl stayed eager (0 lazy loads)" "0" "$t2_ext_loads"
check "Default: lazy defprotocol Class/forName + imported-iface reify works" \
  '["lazyapp.my_rec.HyphenProto" true true 55]' "$("$tmp/bin-lazy" --lazy-proto)"
check "Default: --include loads lazy :include unit" "inc:42" "$("$tmp/bin-lazy" --include)"
t1_inc_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --include 2>&1 >/dev/null | grep -c 'loading lazy unit ns:lazyapp.inc' || true)"
check "Default: --include triggers lazy unit load" "1" "$t1_inc_loads"
check "Default: --provider autoloads lazy provider unit" "pong-from-provider" "$("$tmp/bin-lazy" --provider)"
t1_prov_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-lazy" --provider 2>&1 >/dev/null | grep -c 'loading lazy unit ns:lazyapp.prov' || true)"
check "Default: --provider triggers lazy unit load" "1" "$t1_prov_loads"
check "Default: --embed reads resource from app_lazy.blob" "hello-from-lazy-blob" "$("$tmp/bin-lazy" --embed)"
check "Default: add-watch and alter-meta! force lazy unit cleanly" '[0 true "pure helper doc"]' "$("$tmp/bin-lazy" --meta-watch)"
check "Default: concurrent futures force lazy unit cleanly" "[42 42 42 42 42 42 42 42]" "$("$tmp/bin-lazy" --concurrent)"

echo "--- building closed-world host-shaken binary with lazy unit ---"
mkdir -p "$tmp/cw/src/cw"
cat > "$tmp/cw/deps.edn" <<'EDN'
{:paths ["src"]}
EDN
cat > "$tmp/cw/src/cw/lazy_re.clj" <<'CLJ'
(ns cw.lazy-re)

(defn extract-nums [s]
  (vec (re-seq #"\d+" s)))
CLJ
cat > "$tmp/cw/src/cw/main.clj" <<'CLJ'
(ns cw.main
  (:require [cw.lazy-re :as lr]))

(defn -main [& args]
  (if (= (first args) "--re")
    (println (pr-str (lr/extract-nums "a12b345c6")))
    (println "cw-ok")))
CLJ
(cd "$tmp/cw" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build -m cw.main -o "$tmp/bin-cw" >/dev/null)
check "Closed-world host-shake: eager path loads 0 lazy units" "0" "$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-cw" 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"
check "Closed-world host-shake: lazy unit keeps host helpers (re-seq)" '["12" "345" "6"]' "$("$tmp/bin-cw" --re)"

echo "--- building signable (cc-linked jolt_app_blob) ---"
(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build --signable -m lazyapp.core -o "$tmp/bin-signable" >/dev/null)
check "Signable: --version loads 0 lazy units" "0" "$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-signable" --version 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"
check "Signable: --lazy-fn works" "42" "$("$tmp/bin-signable" --lazy-fn)"
check "Signable: --record works" "[42 18 7]" "$("$tmp/bin-signable" --record)"
check "Signable: --embed works" "hello-from-lazy-blob" "$("$tmp/bin-signable" --embed)"

echo "--- building eager (--no-lazy-ns) ---"
(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build --no-lazy-ns -m lazyapp.core -o "$tmp/bin-eager" >/dev/null)

check "Eager (--no-lazy-ns): --include works" "inc:42" "$("$tmp/bin-eager" --include)"
eager_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-eager" --include 2>&1 >/dev/null | grep -c 'loading lazy unit' || true)"
check "Eager (--no-lazy-ns): 0 lazy units loaded" "0" "$eager_loads"
check "Eager (--no-lazy-ns): --embed works" "hello-from-lazy-blob" "$("$tmp/bin-eager" --embed)"

echo "lazy-build-smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]
