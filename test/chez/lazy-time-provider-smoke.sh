#!/bin/sh
# Regression tests for Phase 4 (#2590): per-class java.time core provider
# autoloading and lazy jolt.time.temporal / jolt.time.instant member claims.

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

# 1. Month/JANUARY loads only jolt.time.enums (not local/amount/year/temporal/instant)
out_enum="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [m java.time.Month/JANUARY
        loaded (set (map name (loaded-libs)))]
    (println (pr-str [(str m)
                      (contains? loaded "jolt.time.enums")
                      (contains? loaded "jolt.time.local")
                      (contains? loaded "jolt.time.amount")
                      (contains? loaded "jolt.time.year")
                      (contains? loaded "jolt.time.temporal")
                      (contains? loaded "jolt.time.instant")])))')"
check "Month/JANUARY loads only jolt.time.enums" \
  '["JANUARY" true false false false false false]' "$out_enum"

# 2. LocalDate/of loads local without temporal/instant/amount/year; .plus autoloads temporal
out_local="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [d (java.time.LocalDate/of 2026 3 15)
        before (set (map name (loaded-libs)))
        d2 (.plus d 10 java.time.temporal.ChronoUnit/DAYS)
        after (set (map name (loaded-libs)))]
    (println (pr-str [(str d) (str d2)
                      (contains? before "jolt.time.local")
                      (contains? before "jolt.time.temporal")
                      (contains? before "jolt.time.instant")
                      (contains? after "jolt.time.temporal")
                      (contains? after "jolt.time.instant")])))')"
check "LocalDate/of skips temporal/instant until .plus autoloads temporal" \
  '["2026-03-15" "2026-03-25" true false false true false]' "$out_local"

# 3. Instant/ofEpochSecond loads ONLY instant (no local/enums/temporal/amount/year); .plus autoloads temporal
out_inst="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [i (java.time.Instant/ofEpochSecond 1000)
        before (set (map name (loaded-libs)))
        i2 (.plus i 5 java.time.temporal.ChronoUnit/SECONDS)
        after (set (map name (loaded-libs)))]
    (println (pr-str [(str i) (str i2)
                      (contains? before "jolt.time.instant")
                      (contains? before "jolt.time.local")
                      (contains? before "jolt.time.enums")
                      (contains? before "jolt.time.temporal")
                      (contains? before "jolt.time.amount")
                      (contains? before "jolt.time.year")
                      (contains? after "jolt.time.temporal")])))')"
check "Instant/ofEpochSecond skips local/enums/temporal/amount/year until .plus autoloads temporal" \
  '["1970-01-01T00:16:40Z" "1970-01-01T00:16:45Z" true false false false false false true]' "$out_inst"

# 3b. Duration/ofSeconds loads ONLY amount (no local/enums/temporal/instant/year)
out_dur="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [d (java.time.Duration/ofSeconds 90)
        loaded (set (map name (loaded-libs)))]
    (println (pr-str [(str d)
                      (contains? loaded "jolt.time.amount")
                      (contains? loaded "jolt.time.local")
                      (contains? loaded "jolt.time.enums")
                      (contains? loaded "jolt.time.temporal")
                      (contains? loaded "jolt.time.instant")
                      (contains? loaded "jolt.time.year")])))')"
check "Duration/ofSeconds skips local/enums/temporal/instant/year" \
  '["PT1M30S" true false false false false false]' "$out_dur"

# 4. Reverse order: temporal loads BEFORE instant, then Instant.plus still works
out_rev="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [_ (java.time.temporal.TemporalAdjusters/firstDayOfMonth)
        before (set (map name (loaded-libs)))
        i (java.time.Instant/ofEpochSecond 1000)
        i2 (.plus i 5 java.time.temporal.ChronoUnit/SECONDS)]
    (println (pr-str [(contains? before "jolt.time.temporal")
                      (contains? before "jolt.time.instant")
                      (str i2)])))')"
check "temporal before instant wires instant temporal hooks immediately" \
  '[true false "1970-01-01T00:16:45Z"]' "$out_rev"

# 5. Cross-namespace member claims: Month/from, Duration/between, LocalDateTime.toInstant, Date/from
out_claims="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (let [d (java.time.LocalDate/of 2026 5 1)
        m (java.time.Month/from d)
        y (java.time.Year/from d)
        t1 (java.time.LocalTime/of 10 0 0)
        t2 (java.time.LocalTime/of 10 1 30)
        dur (java.time.Duration/between t1 t2)
        ldt (java.time.LocalDateTime/of 2026 5 1 0 0 0)
        inst (.toInstant ldt)
        jdate (java.util.Date/from inst)]
    (println (pr-str [(str m) (str y) (.getSeconds dur) (str inst) (= (.getTime jdate) (.toEpochMilli inst))])))')"
check "cross-namespace member claims autoload cleanly" \
  '["MAY" "2026" 90 "2026-05-01T00:00:00Z" true]' "$out_claims"

# 6. Aggregator (require 'jolt.time.base) still loads all base types
out_base="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (require (quote jolt.time.base))
  (let [loaded (set (map name (loaded-libs)))]
    (println (every? loaded ["jolt.time.enums" "jolt.time.local" "jolt.time.amount"
                             "jolt.time.year" "jolt.time.temporal" "jolt.time.instant"])))')"
check "jolt.time.base aggregator still loads all base namespaces" "true" "$out_base"

# 6b. LocalDate.atStartOfDay(nil) throws NullPointerException (JVM parity)
out_npe="$(JOLT_NO_USER_DEPS=1 "$jolt" -e '
  (try
    (.atStartOfDay (java.time.LocalDate/of 2026 3 15) nil)
    (println "no-throw")
    (catch NullPointerException _ (println "npe")))')"
check "LocalDate.atStartOfDay(nil) throws NullPointerException" "npe" "$out_npe"

# 6c. LocalDate.atStartOfDay(zone) delegates through LocalDateTime.atZone,
#     autoloading a provider that claims java.time.LocalDateTime#atZone
mkdir -p "$tmp/fake-zoned/src/fake"
cat > "$tmp/fake-zoned/deps.edn" <<'EDN'
{:paths ["src"]
 :jolt/provides {fake.zoned ["java.time.LocalDateTime#atZone"]}}
EDN
cat > "$tmp/fake-zoned/src/fake/zoned.clj" <<'CLJ'
(ns fake.zoned)
(__register-class-methods! :jolt.time/local-date-time
  {"atZone" (fn [ldt z] (str ldt "[" z "]"))})
CLJ
cat > "$tmp/zoned-app.edn" <<EDN
{:deps {local/fake-zoned {:local/root "$tmp/fake-zoned"}}}
EDN
out_asd="$(JOLT_NO_USER_DEPS=1 "$jolt" -Sdeps "$(cat "$tmp/zoned-app.edn")" -e '
  (let [d (java.time.LocalDate/of 2026 3 15)
        r (.atStartOfDay d "UTC")
        loaded (set (map name (loaded-libs)))]
    (println (pr-str [r (contains? loaded "fake.zoned")])))')"
check "LocalDate.atStartOfDay(zone) autoloads LocalDateTime#atZone provider" \
  '["2026-03-15T00:00[UTC]" true]' "$out_asd"

# 7. Built binary: LocalDate + .plus works (autoloading lazy jolt.time.temporal),
#    and a date-free binary calling .get does NOT pull jolt.time.*
mkdir -p "$tmp/src/tapp"
cat > "$tmp/deps.edn" <<'EDN'
{:paths ["src"]}
EDN
cat > "$tmp/src/tapp/date.clj" <<'CLJ'
(ns tapp.date)
(defn -main [& args]
  (let [d (java.time.LocalDate/of 2026 3 15)]
    (if (= (first args) "--plus")
      (println (str (.plus d 10 java.time.temporal.ChronoUnit/DAYS)))
      (println (str d)))))
CLJ
cat > "$tmp/src/tapp/nodate.clj" <<'CLJ'
(ns tapp.nodate)
(defn -main [& _]
  (let [m (java.util.HashMap.)]
    (.put m "k" "ok")
    (println (.get m "k"))))
CLJ

(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build -m tapp.date -o "$tmp/bin-date" >/dev/null)
check "built binary: LocalDate/of works" "2026-03-15" "$("$tmp/bin-date")"
check "built binary: LocalDate.plus autoloads lazy jolt.time.temporal" "2026-03-25" "$("$tmp/bin-date" --plus)"
date_plain_loads="$(JOLT_DEBUG_LAZY_UNITS=1 "$tmp/bin-date" 2>&1 >/dev/null | grep -c 'jolt.time.temporal' || true)"
check "built binary: plain LocalDate does not load jolt.time.temporal" "0" "$date_plain_loads"

(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build -m tapp.nodate -o "$tmp/bin-nodate" >/dev/null)
check "built binary: date-free .get works" "ok" "$("$tmp/bin-nodate")"

# 7b. Built binary calling java.sql.Time.toLocalTime and Timestamp.toLocalDateTime
#     without naming java.time.* directly pulls jolt.time.local via core-provider-methods
cat > "$tmp/src/tapp/sqltime.clj" <<'CLJ'
(ns tapp.sqltime)
(defn -main [& _]
  (let [t (.toLocalTime (java.sql.Time/valueOf "13:45:30"))
        dt (.toLocalDateTime (java.sql.Timestamp/valueOf "2026-03-15 13:45:30"))]
    (println (pr-str [(str t) (str dt)]))))
CLJ
(cd "$tmp" && JOLT_NO_USER_DEPS=1 "$root/$jolt" build -m tapp.sqltime -o "$tmp/bin-sqltime" >/dev/null)
check "built binary: java.sql.Time.toLocalTime + Timestamp.toLocalDateTime pull jolt.time.local" \
  '["13:45:30" "2026-03-15T13:45:30"]' "$("$tmp/bin-sqltime")"

# 8. 0-arg LocalDate/now and Instant/now must NOT autoload java.time.Clock's provider
#    (own-clock? used to call Class/forName "java.time.Clock" on nil, pulling jolt.time.zoned
#    and 10+ namespaces into every program calling LocalDate/now or Instant/now).
mkdir -p "$tmp/fake-clock/src/fake"
cat > "$tmp/fake-clock/deps.edn" <<'EDN'
{:paths ["src"]
 :jolt/provides {fake.clock ["java.time.Clock"]}}
EDN
cat > "$tmp/fake-clock/src/fake/clock.clj" <<'CLJ'
(ns fake.clock)
(def loaded true)
CLJ
cat > "$tmp/clock-app.edn" <<EDN
{:deps {local/fake-clock {:local/root "$tmp/fake-clock"}}}
EDN

out_ld_now="$(JOLT_NO_USER_DEPS=1 "$jolt" -Sdeps "$(cat "$tmp/clock-app.edn")" -e '
  (let [d (java.time.LocalDate/now)
        loaded (set (map name (loaded-libs)))]
    (println (pr-str [(some? d)
                      (contains? loaded "jolt.time.local")
                      (contains? loaded "fake.clock")
                      (contains? loaded "jolt.time.temporal")
                      (contains? loaded "jolt.time.instant")])))')"
check "LocalDate/now does not autoload java.time.Clock provider or temporal/instant" \
  '[true true false false false]' "$out_ld_now"

out_inst_now="$(JOLT_NO_USER_DEPS=1 "$jolt" -Sdeps "$(cat "$tmp/clock-app.edn")" -e '
  (let [i (java.time.Instant/now)
        loaded (set (map name (loaded-libs)))]
    (println (pr-str [(some? i)
                      (contains? loaded "jolt.time.instant")
                      (contains? loaded "fake.clock")
                      (contains? loaded "jolt.time.local")
                      (contains? loaded "jolt.time.enums")
                      (contains? loaded "jolt.time.temporal")])))')"
check "Instant/now does not autoload java.time.Clock provider or local/enums/temporal" \
  '[true true false false false false]' "$out_inst_now"

echo "lazy-time-provider-smoke: $pass passed, $fails failed"
[ "$fails" -eq 0 ]
