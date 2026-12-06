#!/bin/sh
# The per-form compile cache's stores go to the AOT worker (loader.ss
# jolt-form-cache-run, formc-run-job!). A built jolt hands a form it compiles for
# the second time to a copy of itself, which rebuilds the form's datum from the
# job line, compiles it under the parent's settings and stores the entry.
#
# Only a form that holds a closure or a loop is cached (a defn is deferred and
# interpreted), and in a traced run no defn carries an inline mark, so scale is
# the form both modes cache. For traced and untraced runs alike:
#   1. a run loading a file twice queues its forms and stores none itself
#   2. once that worker is done, a new run loading the file once misses
#      nothing, gets the right values, and a throw from cached traced code
#      still names the line it came from
#
# JOLT_BIN is the jolt under test (a built binary: source mode has no worker).
jolt="${JOLT_BIN:-target/release/jolt}"
case "$(uname -s)" in MINGW*|MSYS*|CYGWIN*) windows=1 ;; *) windows= ;; esac
native() { if [ -n "$windows" ]; then cygpath -m "$1"; else printf '%s' "$1"; fi; }

tier0_on=0
case "$(printf '%s' "${JOLT_TIER0:-}" | tr '[:upper:]' '[:lower:]')" in
  1|true|yes|on) tier0_on=1 ;;
esac

fails=0
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
src="$tmp/fcw.clj"
cat > "$src" <<'EOF'
(ns fcw.core)
(defn sq [x] (* x x))
(def table (mapv sq (range 5)))
(defn total [] (reduce + table))
(defrecord Pt [x y])
(defn pt-sum [] (let [p (->Pt 3 4)] (+ (:x p) (:y p))))
(defn boom []
  (throw (ex-info "boom" {})))
(def scale (let [k 2] (fn [x] (* k x))))
EOF
f="$(native "$src")"

# the counts the loads add: the -e text's own forms go through the cache too
load_stats() {   # $1 load-file forms -> one Clojure form printing STATS
  printf '(let [a (jolt.host/form-cache-stats)] %s (let [b (jolt.host/form-cache-stats) d (fn [k] (- (k b) (k a)))] (println "STATS" (d :hits) (d :misses) (d :stores) (d :queued))))' "$1"
}
await_clean() {
  i=0
  while [ -n "$(find "$1" -name 'aot-jobs-*.edn' 2>/dev/null)" ] && [ $i -lt 240 ]; do
    sleep 0.5; i=$((i+1))
  done
}
check() {   # $1 label, $2 condition result (0 = pass), $3 detail
  if [ "$2" -eq 0 ]; then echo "PASS: $1"; else echo "FAIL: $1 ($3)"; fails=$((fails+1)); fi
}

for mode in traced untraced; do
  c="$tmp/cache-$mode"; mkdir -p "$c"
  flag=; [ "$mode" = untraced ] && flag=--no-trace
  if [ "$tier0_on" = 1 ]; then
    # Under JOLT_TIER0=1, Tier-0 compiles IR directly to closures without emitting
    # Scheme text, so ordinary forms bypass the text-keyed per-form compile cache
    # (0 hits, 0 misses, 0 stores, 0 queued). Punted forms (e.g. direct-linking)
    # and future Tier-1 tier-up compiles still flow through the form cache.
    # Pin both the bypass contract and cross-mode interoperability on one cache dir:
    #   (a) Tier-0 first: bypasses form cache, computes exact values & traced line
    #   (b) Compiled (JOLT_TIER0=0) on the same cache dir: queues & then hits cleanly
    #   (c) Tier-0 again over the populated form cache: bypasses cleanly, exact values/line
    #   (d) Compiled again: still hits existing entries with 0 misses
    #   (e) Punted form under JOLT_TIER0=1 (direct-linking): still flows through form cache
    out_t0a="$(JOLT_TIER0=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\") (load-file \"$f\")")
      (println \"VALUES\" (fcw.core/total) (fcw.core/pt-sum) (fcw.core/scale 5))
      (println \"LINE\" (try (fcw.core/boom)
                           (catch Exception e
                             (some (fn [el] (when (= \"fcw.core\$boom\" (.getClassName el)) (.getLineNumber el)))
                                   (.getStackTrace e)))))" 2>&1)"
    set -- $(printf '%s\n' "$out_t0a" | grep '^STATS')
    check "$mode (t0) 1. Tier-0 bypasses text-keyed form cache" \
      "$( [ "${2:-x}" = 0 ] && [ "${3:-x}" = 0 ] && [ "${4:-x}" = 0 ] && [ "${5:-x}" = 0 ]; echo $?)" "$out_t0a"
    check "$mode (t0) 1. Tier-0 computes exact values" \
      "$(printf '%s\n' "$out_t0a" | grep -qx 'VALUES 30 7 10'; echo $?)" "$out_t0a"
    if [ "$mode" = traced ]; then
      check "$mode (t0) 1. Tier-0 traced throw names its line" \
        "$(printf '%s\n' "$out_t0a" | grep -qx 'LINE 8'; echo $?)" "$out_t0a"
    fi

    # Cross-mode: compiled populates form cache on the same cache dir after Tier-0
    out_c1="$(JOLT_TIER0=0 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\") (load-file \"$f\")")" 2>&1)"
    set -- $(printf '%s\n' "$out_c1" | grep '^STATS')
    check "$mode (t0->c0) 2. compiled loads queue forms on same cache" "$( [ "${5:-0}" -gt 0 ]; echo $?)" "$out_c1"
    check "$mode (t0->c0) 2. and store none in process" "$( [ "${4:-x}" = 0 ]; echo $?)" "$out_c1"
    await_clean "$c"

    # Cross-mode: Tier-0 over a populated form cache still bypasses cleanly
    out_t0b="$(JOLT_TIER0=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\")")
      (println \"VALUES\" (fcw.core/total) (fcw.core/pt-sum) (fcw.core/scale 5))" 2>&1)"
    set -- $(printf '%s\n' "$out_t0b" | grep '^STATS')
    check "$mode (c0->t0) 3. Tier-0 over populated form cache bypasses cleanly" \
      "$( [ "${2:-x}" = 0 ] && [ "${3:-x}" = 0 ]; echo $?)" "$out_t0b"
    check "$mode (c0->t0) 3. and computes exact values" \
      "$(printf '%s\n' "$out_t0b" | grep -qx 'VALUES 30 7 10'; echo $?)" "$out_t0b"

    # Cross-mode: compiled still hits cleanly after Tier-0 ran
    out_c2="$(JOLT_TIER0=0 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\")")
      (println \"VALUES\" (fcw.core/total) (fcw.core/pt-sum) (fcw.core/scale 5))" 2>&1)"
    set -- $(printf '%s\n' "$out_c2" | grep '^STATS')
    check "$mode (c0) 4. compiled run hits existing form cache entries" "$( [ "${2:-0}" -gt 0 ]; echo $?)" "$out_c2"
    check "$mode (c0) 4. and misses nothing" "$( [ "${3:-x}" = 0 ]; echo $?)" "$out_c2"

    # Punted form under JOLT_TIER0=1 still flows through jolt-form-cache-run
    dlsrc="$tmp/fcw-dl-$mode.clj"
    cat > "$dlsrc" <<'DLEOF'
(ns fcw.dl)
(def scale (let [k 3] (fn [x] (* k x))))
DLEOF
    dlf="$(native "$dlsrc")"
    out_p1="$(JOLT_TIER0=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      (binding [*compiler-options* {:direct-linking true}]
        $(load_stats "(load-file \"$dlf\") (load-file \"$dlf\")"))" 2>&1)"
    set -- $(printf '%s\n' "$out_p1" | grep '^STATS')
    check "$mode (t0 punt) 5. punted form under Tier-0 queues to form cache" "$( [ "${5:-0}" -gt 0 ]; echo $?)" "$out_p1"
    await_clean "$c"
    out_p2="$(JOLT_TIER0=1 JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      (binding [*compiler-options* {:direct-linking true}]
        $(load_stats "(load-file \"$dlf\")"))
      (println \"DLVAL\" ((resolve 'fcw.dl/scale) 7))" 2>&1)"
    set -- $(printf '%s\n' "$out_p2" | grep '^STATS')
    check "$mode (t0 punt) 5. next run hits punted form cache entry" "$( [ "${2:-0}" -gt 0 ] && [ "${3:-x}" = 0 ]; echo $?)" "$out_p2"
    check "$mode (t0 punt) 5. punted form computes exact value" "$(printf '%s\n' "$out_p2" | grep -qx 'DLVAL 21'; echo $?)" "$out_p2"
  else
    out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\") (load-file \"$f\")")" 2>&1)"
    set -- $(printf '%s\n' "$out" | grep '^STATS')
    check "$mode 1. two loads queue their forms" "$( [ "${5:-0}" -gt 0 ]; echo $?)" "$out"
    check "$mode 1. and store none in process" "$( [ "${4:-x}" = 0 ]; echo $?)" "$out"

    await_clean "$c"
    out="$(JOLT_AOT_CACHE=1 JOLT_CACHE_DIR="$(native "$c")" "$jolt" $flag -e "
      $(load_stats "(load-file \"$f\")")
      (println \"VALUES\" (fcw.core/total) (fcw.core/pt-sum) (fcw.core/scale 5))
      (println \"LINE\" (try (fcw.core/boom)
                           (catch Exception e
                             (some (fn [el] (when (= \"fcw.core\$boom\" (.getClassName el)) (.getLineNumber el)))
                                   (.getStackTrace e)))))" 2>&1)"
    set -- $(printf '%s\n' "$out" | grep '^STATS')
    check "$mode 2. a new run hits" "$( [ "${2:-0}" -gt 0 ]; echo $?)" "$out"
    check "$mode 2. and misses nothing" "$( [ "${3:-x}" = 0 ]; echo $?)" "$out"
    check "$mode 2. cached code computes the same values" \
      "$(printf '%s\n' "$out" | grep -qx 'VALUES 30 7 10'; echo $?)" "$out"
    if [ "$mode" = traced ]; then
      check "$mode 2. a throw from cached code names its line" \
        "$(printf '%s\n' "$out" | grep -qx 'LINE 8'; echo $?)" "$out"
    fi
  fi
done

[ "$fails" -eq 0 ] && echo "form-cache worker smoke: passed" || { echo "form-cache worker smoke: $fails failure(s)"; exit 1; }
