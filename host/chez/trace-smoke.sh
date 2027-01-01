#!/bin/sh
# Runtime error reporting: a throw that escapes names the Clojure fn it came from,
# with file and line, and java.lang.Throwable's surface is inherited by every
# exception class rather than restated per shim.
#
# Both regressions this gates were reported from the same three-line program:
#
#   (defn -main [& args] (println "Hello") (try (/ 1 0) (catch Exception e (.printStackTrace e))))
#
# 1. THE TRACE WAS EMPTY FOR A TAIL CALL. The reporter walks Chez's live
#    continuation, but TCO erases a tail-called frame from it — and (-main tail-calls
#    a fn that throws) is the ordinary shape, so the whole trace came back empty and
#    the error printed with NO location at all. The tail-frame history that survives
#    TCO existed but was opt-in behind JOLT_TRACE, so nobody saw it. It is on by
#    default on the source-run path now. A NON-tail call kept working throughout,
#    which is why this looked fixed each time it was checked with a nested call.
#    A frame also reported the line its function was DEFINED on rather than the
#    line reached inside it, so even a working trace pointed at a defn dozens of
#    lines above the fault.
#
# 2. .printStackTrace DID NOT EXIST on the value a catch binds. The Throwable
#    methods were duplicated between the raw-condition arm (records.ss) and
#    dot-object-method (dot-forms.ss); printStackTrace was in the first only, so
#    every ex-info and typed host throwable — which is what a catch actually binds —
#    answered "No matching method printStackTrace found for java.lang.ArithmeticException".
#
# Kept out of smoke.sh deliberately: these cases assert on STDERR and on a project
# run (-m), not on `-e` stdout, which is the shape every check there is built around.
root="$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
cd "$root"

jolt="${JOLT_BIN:-bin/jolt}"
case "$jolt" in /*) joltabs="$jolt" ;; *) joltabs="$root/$jolt" ;; esac

fails=0
pass=0

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT INT TERM
mkdir -p "$work/src/app"
printf '{}\n' > "$work/deps.edn"

# -main tail-calls boom, and boom's body is itself a tail call into `/`. Both
# frames are gone from the live continuation; only the history has them.
cat > "$work/src/app/tail.clj" <<'EOF'
(ns app.tail)

(defn boom [x]
  (/ x 0))

(defn -main [& _]
  (println "before")
  (boom 1))
EOF

# Same shape, but the callee is ^:redef so it stays var-routed and is never
# spliced. A built binary must still name ITS frame -- that is what keeps the
# baked tail-site instrumentation under test now that an ordinary callee is
# inlined away (see the built-binary block below).
mkdir -p "$work/src/app"
cat > "$work/src/app/tailredef.clj" <<'EOF'
(ns app.tailredef)

(defn ^:redef boom [x]
  (/ x 0))

(defn -main [& _]
  (println "before")
  (boom 1))
EOF

# A tail call into host code that calls back, then a throw that is not in tail
# position. The slot still holds the caller's pair at the throw, and it is neither
# the innermost frame nor a reason to invent the caller's only tail caller.
cat > "$work/src/app/hostcb.clj" <<'EOF'
(ns app.hostcb)

(defn boom []
  (let [e (ex-info "from boom" {})]
    (+ 1 (throw e))))

(defn via-host [f]
  (with-bindings* {} f))

(defn only-tail-caller [f]
  (via-host f))

(defn -main [& _]
  (println "before")
  (via-host boom)
  (println "after"))
EOF

# A throw that was caught is over: the host fault after it is fault's, and neither
# thrower is on the stack by then. Both a tail and a non-tail throw stored a site.
cat > "$work/src/app/caught.clj" <<'EOF'
(ns app.caught)

(defn tail-thrower []
  (let [e (ex-info "x" {}) y 1]
    (throw e)))

(defn nontail-thrower []
  (let [e (ex-info "x" {})]
    (+ 1 (throw e))))

(defn fault [thrower]
  (try (thrower) (catch Exception _ nil))
  (let [z (count (str "a"))]
    (+ 1 (/ 1 (dec z)))))

(defn -main [which & _]
  (println "before")
  (println (fault (if (= which "tail") tail-thrower nontail-thrower)))
  (println "after"))
EOF

run_app() {   # run_app <ns> [env-assignment]; prints combined output
  ( cd "$work" && env $2 "$joltabs" run -m "$1" 2>&1 )
}

expect_match() {   # expect_match <label> <output> <grep-pattern>
  if printf '%s' "$2" | grep -q "$3"; then
    pass=$((pass + 1))
  else
    echo "  FAIL: $1"
    echo "    no line matching: $3"
    echo "--- got ---"; printf '%s\n' "$2"
    fails=$((fails + 1))
  fi
}

expect_no_match() {
  if printf '%s' "$2" | grep -q "$3"; then
    echo "  FAIL: $1"
    echo "    unexpected line matching: $3"
    echo "--- got ---"; printf '%s\n' "$2"
    fails=$((fails + 1))
  else
    pass=$((pass + 1))
  fi
}

echo "trace smoke: an uncaught tail-call throw names fn, file and exact line"
out="$(run_app app.tail)"
expect_match "uncaught throw reports the message" "$out" 'Unhandled exception (ArithmeticException): Divide by zero'
# The erroring fn is a tail call from a tail call: the whole point of the case.
# EXACT lines, not the line each fn was DEFINED on: boom opens on line 3 and
# divides on line 4; -main opens on line 6 and calls boom on line 8. A frame that
# reported its defn line would match 3 and 6 here, so these two assertions are
# what tell the difference.
expect_match "innermost frame is boom, at the dividing line" "$out" 'app\.tail/boom (.*src/app/tail\.clj:4)'
expect_match "caller frame -main, at the call site" "$out" 'app\.tail/-main (.*src/app/tail\.clj:8)'
expect_no_match "no frame reports a defn line" "$out" 'tail\.clj:[36])'

# 90-deep NON-TAIL recursion must report the TRUE depth and the outermost caller.
# The ring's outer capacity is 64 ribs: if the reporter ever read the spine off
# the ring, this would print ~64 `down` frames (the head wraps, and the wrap
# overwrites -main's own rib) and lose -main entirely — the R3 regression this
# round must not reintroduce. The live continuation holds all 90 frames, and
# -main must survive in it too, so its call into `down` is NON-TAIL (a tail
# call would TCO-erase -main's frame, and the wrapped ring no longer has it).
cat > "$work/src/app/deep.clj" <<'EOF'
(ns app.deep)
(defn down [n]
  (if (zero? n)
    (throw (ex-info "deep" {:n n}))
    (+ 1 (down (dec n)))))
(defn -main [& _]
  (let [r (down 90)]
    (println "sum" r)))
EOF
# A try with no catch and no finally emits as its body verbatim (emit-try), so a
# tail call inside one is still a real tail call and still needs its site stored
# or TCO erases the frame unnamed. :try was not tail-transparent, so `wrapped`
# vanished from the trace while the identical fn without the try was named.
cat > "$work/src/app/baretry.clj" <<'EOF'
(ns app.baretry)

(defn boom [x]
  (/ x 0))

(defn wrapped [x]
  (try (boom x)))

(defn -main [& _]
  (println "before")
  (wrapped 1))
EOF

echo "trace smoke: a tail call inside a bare try keeps its frame"
out_bt="$(run_app app.baretry)"
expect_match "bare try: innermost frame is boom at the dividing line" "$out_bt" 'app\.baretry/boom (.*src/app/baretry\.clj:4)'
expect_match "bare try: the wrapping fn is named at its call site" "$out_bt" 'app\.baretry/wrapped (.*src/app/baretry\.clj:7)'
expect_match "bare try: and its caller" "$out_bt" 'app\.baretry/-main (.*src/app/baretry\.clj:11)'

echo "trace smoke: 90-deep non-tail recursion reports the true depth"
out_deep="$(run_app app.deep)"
expect_match "deep: outermost caller -main present" "$out_deep" 'app\.deep/-main (.*src/app/deep\.clj:7)'
expect_match "deep: all 90 down frames reported (true depth)" "$out_deep" 'app\.deep/down.*(x90)'

# A call that RETURNED must leave nothing behind. The ring's outer head only
# advances on entry, so without the save/restore the emitter pairs around every
# non-tail call, the ribs of a completed (noisy) call were still there at the next
# throw and printed UNDER the frames that actually threw — and pushed the real
# caller out of the ring entirely. `noise` here recurses 40 deep and returns long
# before `boom` divides, so any noise/* frame in this trace is stale history.
cat > "$work/src/app/stale.clj" <<'EOF'
(ns app.stale)
(defn noise [n] (if (zero? n) 0 (+ 1 (noise (dec n)))))
(defn boom [x] (/ x 0))
(defn caller [x] (+ 1 (boom x)))
(defn -main [& _]
  (println "noise" (noise 40))
  (println (caller 1)))
EOF
echo "trace smoke: a returned call leaves no frames behind"
out_stale="$(run_app app.stale)"
expect_match "throwing frame is first" "$out_stale" 'app\.stale/boom (.*src/app/stale\.clj:3)'
expect_match "its caller is next" "$out_stale" 'app\.stale/caller (.*src/app/stale\.clj:4)'
expect_match "and -main survives the noisy call" "$out_stale" 'app\.stale/-main (.*src/app/stale\.clj:7)'
expect_no_match "no frames from the call that already returned" "$out_stale" 'app\.stale/noise'

# R1 (bead jolt-pfhc): the ring's rib-advance-on-entry invariant kept a returned
# call's rib behind the outer head, so NO fixture could gate a tail-recursive call
# that RETURNS before a later throw — app.stale's recursion is non-tail, it never
# enters a rib at all. Continuation marks die with their frame, so staleness is
# structural now: ping/pong mutually tail-recurse to completion (NOT self-calls —
# those are elided), then -main calls a thrower. The trace must NOT resurrect
# ping/pong and MUST name the thrower.
cat > "$work/src/app/tailstale.clj" <<'EOF'
(ns app.tailstale)
(declare pong)
(defn ping [n]
  (if (zero? n) :done (pong (dec n))))
(defn pong [n]
  (if (zero? n) :done (ping (dec n))))
(defn thrower [] (throw (ex-info "stalestale" {:a 1})))
(defn -main [& _]
  (println "ping" (ping 5))
  (thrower))
EOF
echo "trace smoke: a returned mutual-tail recursion leaves no frames behind"
out_ts="$(run_app app.tailstale)"
expect_match "mutual-tail: the thrower is named" "$out_ts" 'app\.tailstale/thrower'
expect_no_match "mutual-tail: ping left the trace" "$out_ts" 'app\.tailstale/ping'
expect_no_match "mutual-tail: pong left the trace" "$out_ts" 'app\.tailstale/pong'
# the positive dual: a NON-TAIL entry into a mutual tail chain that throws mid-
# chain — the hops between the entry and the throw must appear, with their lines.
cat > "$work/src/app/tailchain.clj" <<'EOF'
(ns app.tailchain)
(declare q)
(defn p [n]
  (if (zero? n) (throw (ex-info "chain" {:n n})) (q (dec n))))
(defn q [n]
  (if (zero? n) (throw (ex-info "chain" {:n n})) (p (dec n))))
(defn -main [& _]
  (println "chain" (p 3)))
EOF
echo "trace smoke: a live mutual tail chain reports its hops"
out_tc="$(run_app app.tailchain)"
expect_match "mutual-chain: p named" "$out_tc" 'app\.tailchain/p'
expect_match "mutual-chain: p at its own call line" "$out_tc" 'app\.tailchain/p (.*src/app/tailchain\.clj:4)'
expect_match "mutual-chain: q named" "$out_tc" 'app\.tailchain/q'
expect_match "mutual-chain: q at its own call line" "$out_tc" 'app\.tailchain/q (.*src/app/tailchain\.clj:6)'
expect_no_match "mutual-chain: no defn lines" "$out_tc" 'tailchain\.clj:[35])'

# R2 (bead jolt-knn8): only tail sites write the site vreg, so a pair can
# outlive its chain: g ends in a native-op tail call, returns normally, then a
# DIFFERENT fn throws from a non-tail position. Nothing refreshes the vreg in
# between, so the raise-time stash is g's stale pair — the callsite-table
# validator must reject it (the innermost context's static callee is h, not g).
# Without the validator this trace grows a phantom "g" frame.
cat > "$work/src/app/sitestale.clj" <<'EOF'
(ns app.sitestale)
(defn g [x]
  (+ x 1))
(defn h []
  (let [x (throw (ex-info "late" {:x 1}))]
    x))
(defn -main [& _]
  (println "g" (g 41))
  (h))
EOF
echo "trace smoke: a returned native tail site cannot haunt a later throw"
out_ss="$(run_app app.sitestale)"
expect_match "sitestale: the thrower is named at its line" "$out_ss" 'app\.sitestale/h (.*src/app/sitestale\.clj:5)'
expect_no_match "sitestale: the returned fn's site is rejected" "$out_ss" 'app\.sitestale/g'

# A top-level form is a root. The site vreg holds the LAST tail site executed,
# and only tail sites write it — so when a loaded file throws at its top level,
# which nothing tail-called, the raise-time stash is whatever the previous call
# left behind: helper's `str` tail here, long returned. The validator cannot
# reject it either, because the innermost live frame is the loader itself, a
# host fn that registers no callees. Each form-at-a-time entry — the loader,
# -e, load-string, the REPL — clears the slot when a form starts (jolt-site-reset!).
cat > "$work/src/app/topres.clj" <<'EOF'
(ns app.topres)
(defn helper [] (str "a" "b"))
(defn -main [& _]
  (helper)
  (require 'app.topboom)
  (println "unreachable"))
EOF
cat > "$work/src/app/topboom.clj" <<'EOF'
(ns app.topboom)
(throw (ex-info "top" {}))
EOF
echo "trace smoke: a returned tail site cannot haunt a throw at a loaded file's top level"
out_tr="$(run_app app.topres)"
expect_match "topres: the location is the throwing form" "$out_tr" 'at .*src/app/topboom\.clj:2:1'
expect_match "topres: the loading caller is named at its require line" "$out_tr" 'app\.topres/-main (.*src/app/topres\.clj:5)'
expect_no_match "topres: the returned helper is not resurrected" "$out_tr" 'app\.topres/helper'
# The form's COMPILE is a root too: macroexpansion runs user code, and mk's
# `apply` tail is what the slot held when the expanded throw ran — cleared again
# between the expansion and the run.
cat > "$work/src/app/macboom.clj" <<'EOF'
(ns app.macboom)
(defn mk [] (apply list ['throw (list 'ex-info "mac" {})]))
(defmacro m [] (mk))
(m)
EOF
cat > "$work/src/app/macmain.clj" <<'EOF'
(ns app.macmain)
(defn -main [& _]
  (require 'app.macboom)
  (println "unreachable"))
EOF
echo "trace smoke: macroexpansion's tail sites cannot haunt the expanded form's run"
out_mr="$(run_app app.macmain)"
expect_match "macres: the loading caller is named" "$out_mr" 'app\.macmain/-main (.*src/app/macmain\.clj:3)'
expect_no_match "macres: the expander's helper is not resurrected" "$out_mr" 'app\.macboom/mk'
# The same rule at the other form-at-a-time entries.
run_e() { ( cd "$work" && "$joltabs" -e "$1" 2>&1 ); }
out_e="$(run_e '(defn h [] (str 1)) (h) (throw (ex-info "x" {}))')"
expect_match "-e: the throw is reported" "$out_e" 'Unhandled exception: x'
expect_no_match "-e: a returned fn is not resurrected" "$out_e" '^ *[a-z.]*/h$'
out_ls="$(run_e '(load-string "(defn h2 [] (str 1)) (h2) (throw (ex-info \"y\" {}))")')"
expect_match "load-string: the throw is reported" "$out_ls" 'Unhandled exception: y'
expect_no_match "load-string: a returned fn is not resurrected" "$out_ls" '^ *[a-z.]*/h2$'
out_repl="$( ( cd "$work" && printf '(defn h3 [] (str 1))\n(h3)\n(throw (ex-info "z" {}))\n' | "$joltabs" repl 2>&1 ) )"
expect_match "repl: the throw is reported" "$out_repl" 'error: z'
expect_no_match "repl: a returned fn is not resurrected" "$out_repl" '^ *[a-z.]*/h3$'
# and the positive dual: a throw INSIDE an evaluated fn still names it
out_repl2="$( ( cd "$work" && printf '(defn t [] (throw (ex-info "q" {})))\n(t)\n' | "$joltabs" repl 2>&1 ) )"
expect_match "repl: a throw inside an evaluated fn names it" "$out_repl2" '^ *[a-z.]*/t$'

# R2: a HOST fault (no jolt-throw anywhere — a bad primitive-array index) is
# captured by the cli's with-exception-handler while the frames are live, so
# the trace still names the fn and its exact line.
cat > "$work/src/app/hostfault.clj" <<'EOF'
(ns app.hostfault)
(defn kaboom [n]
  (aget (double-array 3) n))
(defn -main [& _]
  (println "before")
  (println (kaboom 10)))
EOF
echo "trace smoke: a host fault still maps fn and line"
out_hf="$(run_app app.hostfault)"
expect_match "hostfault: the faulting fn is named at its line" "$out_hf" 'app\.hostfault/kaboom (.*src/app/hostfault\.clj:3)'
expect_match "hostfault: the caller is present" "$out_hf" 'app\.hostfault/-main'
# ...and the same fault through the boxed kinds' helper (jolt-vaget): an array
# a constructor made is typed, so its read is a helper call in tail position,
# which has to be sited like any other call or the fn's frame is gone.
cat > "$work/src/app/hostfault2.clj" <<'EOF'
(ns app.hostfault2)
(defn kaboom [n]
  (aget (long-array 3) n))
(defn -main [& _]
  (println "before")
  (println (kaboom 10)))
EOF
out_hf2="$(run_app app.hostfault2)"
expect_match "hostfault: a long-array read names the fn at its line" "$out_hf2" 'app\.hostfault2/kaboom (.*src/app/hostfault2\.clj:3)'

# R3 (bead jolt-230w): a chain at EVERY spine level, not just the innermost.
# dive tail-calls mid (rib on -main's callee frame), mid calls hop non-tail
# (new frame), hop tail-calls thrower (inner rib), thrower throws tail (site
# pair). Before R3 the outer rib was invisible: dive was simply missing.
cat > "$work/src/app/twolevel.clj" <<'EOF'
(ns app.twolevel)
(defn thrower [n] (throw (ex-info "deep" {:n n})))
(defn hop [n] (thrower n))
(defn mid [n] (+ 1 (hop n)))
(defn dive [n] (mid n))
(defn -main [& _] (println (dive 3)))
EOF
echo "trace smoke: chains recover at every spine level"
out_tl="$(run_app app.twolevel)"
expect_match "twolevel: thrower at its line" "$out_tl" 'app\.twolevel/thrower (.*src/app/twolevel\.clj:2)'
expect_match "twolevel: hop at its tail-call line" "$out_tl" 'app\.twolevel/hop (.*src/app/twolevel\.clj:3)'
expect_match "twolevel: mid at its call line" "$out_tl" 'app\.twolevel/mid (.*src/app/twolevel\.clj:4)'
expect_match "twolevel: dive recovered from the OUTER rib" "$out_tl" 'app\.twolevel/dive (.*src/app/twolevel\.clj:5)'
expect_match "twolevel: -main at its call line" "$out_tl" 'app\.twolevel/-main (.*src/app/twolevel\.clj:6)'
flat_tl="$(printf '%s' "$out_tl" | tr '\n' ' ')"
expect_match "twolevel: frames in stack order" "$flat_tl" 'thrower .*twolevel/hop .*twolevel/mid .*twolevel/dive .*twolevel/-main'

echo "trace smoke: JOLT_TRACE=0 opts out"
out_off="$(run_app app.tail JOLT_TRACE=0)"
expect_match "still reports the message" "$out_off" 'Unhandled exception (ArithmeticException): Divide by zero'
expect_no_match "no history frames when opted out" "$out_off" 'app\.tail/boom'

# --no-trace is the same switch as an option, taken by the launcher ahead of the
# command. Its own cache dir, so a fasl compiled traced by an earlier case
# cannot answer for the untraced run.
echo "trace smoke: --no-trace opts out"
out_nt="$( cd "$work" && env JOLT_CACHE_DIR="$work/.nt-cache" "$joltabs" --no-trace run -m app.tail 2>&1 )"
expect_match "--no-trace: still reports the message" "$out_nt" 'Unhandled exception (ArithmeticException): Divide by zero'
expect_no_match "--no-trace: no history frames" "$out_nt" 'app\.tail/boom'

# Whether tracing is on changes the code the emitter produces — the entry prologue
# and the per-call save/restore are baked in at compile time. So a cached fasl is
# only valid for the trace mode it was compiled under, and the cache generation has
# to say which. It did not, so the two modes shared a generation and each loaded the
# other's artifacts: a JOLT_TRACE=0 run first left untraced fasls that a later traced
# run happily reused, silently reporting NO history frames — the feature turned off
# by a cache hit. The reverse direction cost speed instead of frames (a traced fasl
# reused under JOLT_TRACE=0), which is how this surfaced.
echo "trace smoke: the AOT cache does not share artifacts across trace modes"
cache="$work/tracecache"
rm -rf "$cache"
# Cold, tracing off. The next run must reject these untraced artifacts.
run_app app.tail "JOLT_CACHE_DIR=$cache JOLT_TRACE=0" > /dev/null
# warm, tracing ON, same cache: must NOT serve the untraced artifacts
out_flip="$(run_app app.tail "JOLT_CACHE_DIR=$cache")"
expect_match "tracing on after an untraced run still names the throwing fn" "$out_flip" 'app\.tail/boom (.*src/app/tail\.clj:4)'
expect_match "...and its caller" "$out_flip" 'app\.tail/-main (.*src/app/tail\.clj:8)'
# and the other direction: a traced generation must not be served to an opted-out run
cache2="$work/tracecache2"
rm -rf "$cache2"
run_app app.tail "JOLT_CACHE_DIR=$cache2" > /dev/null
out_flip2="$(run_app app.tail "JOLT_CACHE_DIR=$cache2 JOLT_TRACE=0")"
expect_no_match "JOLT_TRACE=0 after a traced run has no history frames" "$out_flip2" 'app\.tail/boom'
# A build loads the program too, and what it compiles for that is in the cache a run reads.
cache3="$work/tracecache3"
rm -rf "$cache3"
( cd "$work" && env JOLT_CACHE_DIR="$cache3" "$joltabs" build -m app.tail -o tailbincache >/dev/null 2>&1 )
out_flip3="$(run_app app.tail "JOLT_CACHE_DIR=$cache3")"
expect_match "a run after a build still names the throwing fn" "$out_flip3" 'app\.tail/boom (.*src/app/tail\.clj:4)'
expect_match "...and its caller" "$out_flip3" 'app\.tail/-main (.*src/app/tail\.clj:8)'

# .printStackTrace over each shape a catch can bind: a host-raised arithmetic
# error, an ex-info, and a constructed exception. Each must print "class: message"
# and then the frames — the same rendering the uncaught reporter uses.
cat > "$work/src/app/pst.clj" <<'EOF'
(ns app.pst)

(defn inner [x]
  (/ x 0))

(defn outer [x]
  (inner x))

(defn -main [& _]
  (try (outer 5) (catch Exception e (.printStackTrace e)))
  (try (throw (ex-info "boom" {:a 1})) (catch Exception e (.printStackTrace e)))
  (try (throw (Exception. "plain")) (catch Exception e (.printStackTrace e)))
  ;; the 1-arg overload writes to a PrintWriter/StringWriter instead of stderr
  (let [w (java.io.StringWriter.)]
    (try (outer 5) (catch Exception e (.printStackTrace e w)))
    (when (re-find #"app\.pst/inner" (str w)) (println "WRITER-OK")))
  ;; the rest of the Throwable surface, inherited rather than per-class
  (try (/ 1 0)
       (catch Exception e
         (println "SURFACE"
                  (.getLocalizedMessage e)
                  (count (.getSuppressed e))
                  (identical? e (.fillInStackTrace e)))))
  (println "DONE"))
EOF

# A fault the host itself raised — string-append handed nil — is a typed
# throwable by the time a catch binds it (java/host-faults.ss): printStackTrace
# prints its class and message, and the frames that led to it, off the
# continuation Chez attached to the raw condition. Uncaught, the report names
# the class the same way.
cat > "$work/src/app/fault.clj" <<'EOF'
(ns app.fault)

(defn faulty [s]
  (.concat s nil))

(defn fouter [s]
  (faulty s))

(defn -main [& args]
  (let [w (java.io.StringWriter.)]
    (try (fouter "a") (catch Exception e (.printStackTrace e w)))
    (when (re-find #"^java\.lang\.NullPointerException: string-append: nil is not a string" (str w))
      (println "FAULT-HEADER-OK"))
    (when (re-find #"app\.fault/faulty" (str w))
      (println "FAULT-FRAME-OK")))
  (when (seq args) (fouter "b"))
  (println "FAULT-DONE"))
EOF
echo "trace smoke: a host fault a catch binds is a typed throwable with a trace"
fault="$(run_app app.fault)"
expect_match "host fault: printStackTrace names class and message" "$fault" 'FAULT-HEADER-OK'
expect_match "host fault: printStackTrace reaches the faulting fn" "$fault" 'FAULT-FRAME-OK'
expect_match "host fault: -main completes" "$fault" 'FAULT-DONE'
fault_u="$( cd "$work" && "$joltabs" -m app.fault again 2>&1 )"
expect_match "host fault uncaught: the report names the class" "$fault_u" 'Unhandled exception (NullPointerException): string-append: nil is not a string'
expect_match "host fault uncaught: the trace reaches the faulting fn" "$fault_u" 'app\.fault/faulty'

echo "trace smoke: .printStackTrace works on every throwable a catch binds"
pst="$(run_app app.pst)"
expect_match "arithmetic error prints class and message" "$pst" 'java\.lang\.ArithmeticException: Divide by zero'
# inner divides on 4 (defn on 3), outer calls inner on 7 (defn on 6), -main calls
# outer on 10 — and a catch clause must report the THROWING line, not the line the
# handler itself is on, which is what the snapshot at catch entry is for.
expect_match "printStackTrace: innermost frame at the dividing line" "$pst" 'app\.pst/inner (.*src/app/pst\.clj:4)'
expect_match "printStackTrace: caller frame at its call site" "$pst" 'app\.pst/outer (.*src/app/pst\.clj:7)'
expect_match "printStackTrace: outermost frame at its call site" "$pst" 'app\.pst/-main (.*src/app/pst\.clj:10)'
expect_match "ex-info prints class and message" "$pst" 'clojure\.lang\.ExceptionInfo: boom'
expect_match "constructed exception prints class and message" "$pst" 'java\.lang\.Exception: plain'
expect_match "1-arg overload writes to the given writer" "$pst" 'WRITER-OK'
expect_match "getLocalizedMessage/getSuppressed/fillInStackTrace" "$pst" 'SURFACE Divide by zero 0 true'
expect_match "execution continued past every catch" "$pst" 'DONE'

# Built binaries trace by default (0.6.2): jolt build bakes the tail-site
# instrumentation in, so a deployed binary's uncaught error still names the
# TCO-erased frame with its exact line — no marker files needed, the site
# literals carry the lines. JOLT_TRACE=0 at BUILD time opts the binary out.
#
# A built binary also INLINES (jolt-mbcm.6: splicing follows direct-linking, which
# every non-dev build sets), and a spliced callee has no procedure left to name a
# frame after. The trace reads the same anyway: the splicer stamps each copied
# node with the chain of fns it came through, the emitter folds that into the
# marker and the tail-site pair, and the reporter expands one physical frame back
# into the logical ones (jolt-mbcm.7). These rows are that parity, so they assert
# the SAME two frames the `jolt run` rows above do -- if inline attribution
# regresses, the built binary reports app.tail/-main at line 4 and both fail.
# A caught throw keeps the fn that threw when the chain into it went through a
# fn value: (f) inside a try, in a fn called non-tail. mb tail-calls `/`, the
# anonymous fn tail-calls mb, so neither has a frame; the site pair mb stored is
# all that names it, and it was dropped because nothing registered at the try's
# line names mb (jolt-gqtdc). And its mirror: a callback that returned into core
# code before core threw is NOT a frame of that throw.
cat > "$work/src/app/faultcatch.clj" <<'EOF'
(ns app.faultcatch)
(defn caught [f] (try (f) nil (catch Throwable t t)))
(defn mb [x]
  (let [z (+ x 1)]
    (/ z 0)))
(defn fr2 [f] (let [t (caught f)] t))
(defn names [t] (mapv #(str (.getClassName %) ":" (.getLineNumber %)) (.getStackTrace t)))
(defn cb [x] (inc x))
(defn into-map [] (into {} (map cb [1 2])))
(defn validated [x] (inc x))
(defn swapper [] (swap! (atom 0 :validator neg?) validated))
(defn -main [& _]
  (println "top" (names (caught #(mb 1))))
  (println "nested" (names (fr2 #(mb 1))))
  (println "residue" (names (caught into-map)))
  (println "validator" (names (caught swapper))))
EOF
echo "trace smoke: a caught throw behind a fn value keeps its thrower; a returned callback is no frame"
out_fc="$(run_app app.faultcatch)"
expect_match "faultcatch: top-level catch names mb" "$out_fc" '^top \[app\.faultcatch\$mb:5 '
expect_match "faultcatch: a catch in a non-tail-called fn names mb first" "$out_fc" '^nested \[app\.faultcatch\$mb:5 '
expect_match "faultcatch: ...then the fn the try sits in" "$out_fc" '^nested .*app\.faultcatch\$fr2:6'
expect_match "faultcatch: core's throw after a callback returned starts at its caller" "$out_fc" '^residue \[app\.faultcatch\$into_map:9'
expect_no_match "faultcatch: ...and the returned callback is not in it" "$out_fc" '^residue .*\$cb:'
expect_match "faultcatch: a failed validator starts at swap!'s caller" "$out_fc" '^validator \[app\.faultcatch\$swapper:11'
expect_no_match "faultcatch: ...and the swapped fn is not in it" "$out_fc" '^validator .*\$validated:'

# A built binary names a frame's file by its classpath name (app/tail.clj): it
# has no source roots to say where that file was, and the name is the same
# wherever it was built.
echo "trace smoke: a built binary traces by default"
( cd "$work" && "$joltabs" build -m app.tail -o tailbin >/dev/null 2>&1 )
out_bt="$("$work/tailbin" 2>&1)"
expect_match "built: the spliced callee is named at its own line" "$out_bt" 'app\.tail/boom (app/tail\.clj:4)'
expect_match "built: and its caller at the call site" "$out_bt" 'app\.tail/-main (app/tail\.clj:8)'

# A frame is paused at the call it made, so it names the line that call opens on,
# whatever the operands below it did. Operands with an observable order are bound
# ahead of the call, each with a marker of its own, and the frame read the last one's
# line; a call an inline macro makes (nth, .indexOf, ...) had no position at all and
# read as its fn's def line. One fn per way the back end lowers a call.
cat > "$work/src/app/callline.clj" <<'EOF'
(ns app.callline)
(def one (identity (fn [x] x)))
(def boom (identity (fn [_ _] (throw (ex-info "boom" {})))))
(defn ^:redef linked [_ _] (throw (ex-info "boom" {})))
(defprotocol Q (q [a b]))
(defrecord R [n] Q (q [_ _] (throw (ex-info "boom" {}))))
(defn by-value [x]
  (vector
    (boom
      (one x)
      (one 2))))
(defn by-name [x]
  (vector
    (linked
      (one x)
      (one 2))))
(defn in-core [x]
  (vector
    (merge-with
      (one x)
      (one {:a 1})
      (one {:a 2}))))
(defn core-fault [x]
  (vector
    (swap!
      (one x)
      (one inc))))
(defn index [x]
  (vector
    (nth
      (one x)
      (one 7))))
(defn one-index [x]
  (vector
    (nth x 7)))
(defn arith [x]
  (vector
    (+
      (one x)
      (one 7))))
(defn bits [x]
  (vector
    (bit-and
      (one x)
      (one 7))))
(defn method [x]
  (vector
    (.substring
      (str (one x))
      (int (one 7)))))
(defn static [x]
  (vector
    (Long/parseLong
      (str (one x))
      (int (one 7)))))
(defn digit [x]
  (vector
    (Character/isDigit
      (one x))))
(defn ctor [x]
  (vector
    (java.util.ArrayList.
      (one x))))
(defn proto [x]
  (vector
    (q
      (one x)
      (one 7))))
(defn line [nm f]
  (let [cls (str "app.callline$" nm)]
    (try (f)
         (catch Throwable e
           (println nm (some (fn [^StackTraceElement s] (when (= cls (.getClassName s)) (.getLineNumber s)))
                             (.getStackTrace e)))))))
(defn -main [& _]
  (line "by_value" #(by-value 1))
  (line "by_name" #(by-name 1))
  (line "in_core" #(in-core (fn [_ _] (throw (ex-info "boom" {})))))
  (line "core_fault" #(core-fault nil))
  (line "index" #(index [1]))
  (line "one_index" #(one-index [1]))
  (line "arith" #(arith "a"))
  (line "bits" #(bits "a"))
  (line "method" #(method "abc"))
  (line "static" #(static "zz"))
  (line "digit" #(digit "zz"))
  (line "ctor" #(ctor -1))
  (line "proto" #(proto (->R 1))))
EOF
echo "trace smoke: a frame names the line of the call it made, not of an operand"
callline_want="by_value 9
by_name 14
in_core 19
core_fault 25
index 30
one_index 35
arith 38
bits 43
method 48
static 53
digit 58
ctor 62
proto 66"
# The build comes first: it loads the app, and what it caches is what `jolt run` loads.
( cd "$work" && JOLT_CACHE_DIR="$work/callcache" "$joltabs" build -m app.callline -o calllinebin >/dev/null 2>&1 )
for how in run built; do
  case "$how" in
    run) out_cl="$(run_app app.callline "JOLT_CACHE_DIR=$work/callcache")" ;;
    built) out_cl="$("$work/calllinebin" 2>&1)" ;;
  esac
  if [ "$out_cl" = "$callline_want" ]; then pass=$((pass + 1)); else
    echo "  FAIL: callline ($how)"; echo "--- want ---"; echo "$callline_want"
    echo "--- got ---"; echo "$out_cl"; fails=$((fails + 1))
  fi
done

# Rebinding comp takes the ordinary call at the filter/map pipeline the back end
# would fuse. A throw there points to the call to comp, one line below into.
cat > "$work/src/app/filtertrace.clj" <<'EOF'
(ns app.filtertrace)
(defn ^:redef widths [rows]
  (into []
        (comp
          (filter sequential?)
          (map count))
        rows))
(defn broken-comp [_ _] (throw (ex-info "broken comp" {})))
(defn -main [& _]
  (with-redefs [clojure.core/comp broken-comp]
    (println (widths [[1] [2]]))))
EOF
( cd "$work" && "$joltabs" build -m app.filtertrace -o filtertracebin >/dev/null 2>&1 )
out_xf="$("$work/filtertracebin" 2>&1)"
expect_match "built: rebound comp points to its own call in the pipeline" "$out_xf" 'app\.filtertrace/widths (app/filtertrace\.clj:4)'

# A rebound clojure.string/replace runs inside the header builder's
# collecting step, which is the reducer's own body emitted under the
# literal's frame name. Whatever the root does there, the throwable is the
# one the ordinary driver produces for a map the builder declines: the same
# :via, :trace and data. The roots cover a throwing fn, a host fn's type
# error (subs), a type error from a core fn, IFn and procedure arity errors
# and a value that is not an IFn. Each throws on the first entry, so the two
# maps differ only in whether the builder admits them.
cat > "$work/src/app/kvtrace.clj" <<'EOF'
(ns app.kvtrace
  (:require [clojure.string :as string]))
(defn ^:redef headers [m]
  (reduce-kv (fn [a k v]
               (assoc a k (string/replace v "x" "y")))
             {} m))
(defn explode [s _ _] (throw (ex-info "changed root" {:s s})))
(def roots
  [["explode" explode] ["subs" subs] ["assoc" assoc]
   ["keyword" :replacement] ["fn" (fn [_ _] "wrong arity")] ["long" 42]])
(defn -main [& [mode]]
  (let [m (if (= "ordinary" mode)
            (array-map :a "ax" :b "bx")
            (array-map :a "ax" :b "bx" :c "cx"))]
    (println "KVGUARD" ((jolt.host/scheme-proc "jolt-reduce-kv-builder-source?") m))
    (doseq [[label root] roots]
      (try (with-redefs [string/replace root] (headers m))
           (catch Throwable e
             (println "KVTRACE" label (pr-str (Throwable->map e))))))))
EOF
( cd "$work" && "$joltabs" build -m app.kvtrace -o kvtracebin >/dev/null 2>&1 )
calls="$(grep -hoF '(jolt-reduce-kv-build ' "$work/kvtracebin.build"/app-[0-9]*.ss | wc -l | tr -d '[:space:]')"
expect_match "built: the header reducer emits its builder" "$calls" '^1$'
kv_default="$("$work/kvtracebin" 2>&1)"
kv_ordinary="$("$work/kvtracebin" ordinary 2>&1)"
expect_match "built: the builder admits the three-entry header map" "$kv_default" '^KVGUARD true$'
expect_match "built: it declines a two-entry map" "$kv_ordinary" '^KVGUARD false$'
printf '%s\n' "$kv_default" | grep '^KVTRACE' > "$work/kvtrace.default" || true
printf '%s\n' "$kv_ordinary" | grep '^KVTRACE' > "$work/kvtrace.ordinary" || true
kv_maps="$(cat "$work/kvtrace.default")"
expect_match "built: every rebound root threw" "$(wc -l < "$work/kvtrace.default" | tr -d '[:space:]')" '^6$'
if cmp -s "$work/kvtrace.default" "$work/kvtrace.ordinary"; then
  pass=$((pass + 1))
else
  echo "  FAIL: built: the builder's step throws what the ordinary driver throws"
  diff "$work/kvtrace.ordinary" "$work/kvtrace.default"
  fails=$((fails + 1))
fi
expect_match "built: a throwing root is innermost, above the reducer" "$kv_maps" \
  '^KVTRACE explode .*:trace \[\[app\.kvtrace\$explode invoke [^]]*\] \[app\.kvtrace\$headers\$fn__[0-9][0-9]* invoke'
expect_match "built: a host fn's type error is at the reducer" "$kv_maps" \
  '^KVTRACE subs .*:at \[app\.kvtrace\$headers\$fn__[0-9][0-9]* invoke.*:trace \[\[app\.kvtrace\$headers\$fn__[0-9][0-9]* invoke'
expect_no_match "built: no step reports the tail-called headers frame" "$kv_maps" 'app\.kvtrace\$headers invoke'

# A full Chez continuation may return to a callback after the reduction has
# advanced or finished. Test both AOT paths and check which one was emitted.
cat > "$work/src/app/filterreentry.clj" <<'EOF'
(ns app.filterreentry (:require [jolt.scheme :as scheme]))

(def capture (scheme/proc "call/cc"))

(defn ^:redef collect-rows [pred mapper rows]
  (into [] (comp (filter pred) (map mapper)) rows))

(defn mapper-reentry []
  (let [saved (atom nil)
        results (atom [])
        out (collect-rows identity
                          (fn [x]
                            (if (= x 2)
                              (capture (fn [k] (reset! saved k) :first))
                              x))
                          [1 2])
        completed (swap! results conj out)]
    (case (count completed)
      1 (@saved :second)
      2 (@saved :third)
      (assert (= [[1 :first] [1 :second] [1 :third]] completed)))))

(defn predicate-reentry []
  (let [saved (atom nil)
        resumed? (atom false)
        visited (atom [])
        rows (subvec (vec (range 132)) 33 99)
        out (collect-rows (fn [x]
                            (if (= x 62)
                              (capture (fn [k] (reset! saved k) true))
                              true))
                          (fn [x]
                            (swap! visited conj x)
                            (when (and (= x 96) (compare-and-set! resumed? false true))
                              (@saved false))
                            x)
                          rows)]
    (assert (= (into (vec (range 33 62)) (range 63 99)) out))
    (assert (= (into (vec (range 33 97)) (range 63 99)) @visited))))

(deftype CapturingRow [saved]
  clojure.lang.Sequential
  clojure.lang.Counted
  (count [_] (capture (fn [k] (reset! saved k) 2))))

(defn ^:redef widths [rows]
  (into [] (comp (filter sequential?) (map count)) rows))

(defn count-reentry []
  (let [saved (atom nil)
        results (atom [])
        out (widths [[1] (CapturingRow. saved) (list 1 2 3)])
        completed (swap! results conj out)]
    (if (= 1 (count completed))
      (@saved 9)
      (assert (= [[1 2 3] [1 9 3]] completed)))))

(defn -main [which & _]
  (case which
    "mapper" (mapper-reentry)
    "predicate" (predicate-reentry)
    "count" (count-reentry))
  (println "REENTRY" which))
EOF
echo "trace smoke: resuming inside a built filter/map keeps the captured output prefix"
for mode in fused ordinary; do
  case "$mode" in
    fused) set -- --opt ;;
    ordinary) set -- --opt --no-direct-link ;;
  esac
  reentrybin="$work/reentry-$mode"
  if out_reentry="$(cd "$work" && "$joltabs" build "$@" -m app.filterreentry -o "$reentrybin" 2>&1)"; then
    calls="$(grep -hoF '(jolt-vector-filter-map ' "$reentrybin.build"/app-[0-9]*.ss | wc -l | tr -d '[:space:]')"
    if [ "$mode" = fused ]; then
      expect_match "built: both filter/map re-entry sites exercise fusion" "$calls" '^2$'
    else
      expect_match "built: filter/map re-entry ordinary control skips fusion" "$calls" '^0$'
    fi
    for callback in mapper predicate count; do
      if out_reentry="$("$reentrybin" "$callback" 2>&1)"; then
        expect_match "built: $mode $callback re-entry" "$out_reentry" "^REENTRY $callback\$"
      else
        printf '  FAIL: %s %s re-entry exited nonzero\n%s\n' "$mode" "$callback" "$out_reentry"
        fails=$((fails + 1))
      fi
    done
  else
    printf '  FAIL: %s re-entry build\n%s\n' "$mode" "$out_reentry"
    fails=$((fails + 1))
  fi
done

# The same shape where the callee CANNOT be spliced (^:redef stays var-routed):
# a real frame, not a reconstructed one. Without this row the block above would
# pass on a build that had stopped inlining altogether.
( cd "$work" && "$joltabs" build -m app.tailredef -o tailredefbin >/dev/null 2>&1 )
out_rd="$("$work/tailredefbin" 2>&1)"
expect_match "built: a ^:redef callee keeps its own frame at its line" "$out_rd" 'app\.tailredef/boom (app/tailredef\.clj:4)'
expect_match "built: and its caller at the call site" "$out_rd" 'app\.tailredef/-main (app/tailredef\.clj:8)'
# A custom assertion reads its own stack before do-report. Keep the test body's
# frame through is's binding, including the catch path, and register a built
# deftest's source even when its def is nested in a macro-generated do.
cat > "$work/src/app/stacklocation.clj" <<'EOF'
(ns app.stacklocation
  (:require [clojure.test :as t] [clojure.string :as str]))
(defn ^:redef location []
  (let [s (first (drop-while
                  #(let [c (.getClassName %)]
                     (or (str/starts-with? c "java.lang.")
                         (str/starts-with? c "app.stacklocation$location")))
                  (.getStackTrace (Thread/currentThread))))]
    {:file (when s (.getFileName s)) :line (when s (.getLineNumber s))}))
(defmethod t/assert-expr 'stack-location? [_ form]
  (let [r `(t/do-report (assoc (location) :type :fail
                             :expected-line ~(:line (meta form))))]
    (if (second form)
      ;; Match thrown-match?'s arity branch: its inlined do-report must not
      ;; become the source location of the following guard continuation.
      `(if (not (= 2 2))
         (t/do-report {:type :fail})
         (try (throw (ex-info "mismatch" {})) (catch Exception e# ~r)))
      r)))
(t/deftest captures
  (t/is (stack-location?))
  (t/is (stack-location? :caught)))
(defn -main [& _]
  (let [reports (atom [])]
    (binding [t/report (fn [m] (when (= :fail (:type m)) (swap! reports conj m)))]
      (t/test-var #'captures))
    (println "STACK-LOCATION"
             (mapv (fn [r] [(= "stacklocation.clj" (:file r))
                            (= (:expected-line r) (:line r))]) @reports))))
EOF
echo "trace smoke: custom assertion locations in a source and built test runner"
out_sl="$(run_app app.stacklocation)"
expect_match "source: custom assertions name their file and exact lines" "$out_sl" 'STACK-LOCATION \[\[true true\] \[true true\]\]'
( cd "$work" && "$joltabs" build -m app.stacklocation -o stacklocationbin >/dev/null 2>&1 )
out_slb="$("$work/stacklocationbin" 2>&1)"
expect_match "built: custom assertions name their file and exact lines" "$out_slb" 'STACK-LOCATION \[\[true true\] \[true true\]\]'

echo "trace smoke: JOLT_TRACE=0 at build time opts the binary out"
( cd "$work" && env JOLT_TRACE=0 "$joltabs" build -m app.tail -o tailbin0 >/dev/null 2>&1 )
out_bt0="$("$work/tailbin0" 2>&1)"
expect_match "untraced build: still reports the message" "$out_bt0" 'Unhandled exception (ArithmeticException): Divide by zero'
expect_no_match "untraced build: no baked trace frames" "$out_bt0" 'app\.tail/boom (.*:4)'
( cd "$work" && "$joltabs" build --no-trace -m app.tail -o tailbinnt >/dev/null 2>&1 )
out_btnt="$("$work/tailbinnt" 2>&1)"
expect_match "build --no-trace: still reports the message" "$out_btnt" 'Unhandled exception (ArithmeticException): Divide by zero'
expect_no_match "build --no-trace: no baked trace frames" "$out_btnt" 'app\.tail/boom (.*:4)'
# the deps.edn spelling of the same switch: :jolt/build {:trace false}
mkdir -p "$work/cfgnt/src/app"
cp "$work/src/app/tail.clj" "$work/cfgnt/src/app/tail.clj"
printf '{:jolt/build {:trace false}}\n' > "$work/cfgnt/deps.edn"
( cd "$work/cfgnt" && "$joltabs" build -m app.tail -o tailbincfg >/dev/null 2>&1 )
out_btcfg="$("$work/cfgnt/tailbincfg" 2>&1)"
expect_match "build :trace false: still reports the message" "$out_btcfg" 'Unhandled exception (ArithmeticException): Divide by zero'
expect_no_match "build :trace false: no baked trace frames" "$out_btcfg" 'app\.tail/boom (.*:4)'

echo "trace smoke: a non-tail throw under a host callback is its own innermost frame"
out_cb="$(run_app app.hostcb)"
first_cb="$(printf '%s\n' "$out_cb" | sed -n '/trace:/{n;p;q;}')"
expect_match "innermost frame is the throwing fn" "$first_cb" 'app\.hostcb/boom '
expect_no_match "no frame for a fn that never ran" "$out_cb" 'only-tail-caller'

echo "trace smoke: a caught throw leaves no site behind for the next host fault"
for which in tail nontail; do
  out_c="$( cd "$work" && "$joltabs" run -m app.caught "$which" 2>&1 )"
  first_c="$(printf '%s\n' "$out_c" | sed -n '/trace:/{n;p;q;}')"
  expect_match "$which: the faulting fn is innermost" "$first_c" 'app\.caught/fault '
  expect_no_match "$which: no frame for the fn that threw and left" "$out_c" 'thrower'
done

if [ "$fails" -gt 0 ]; then
  echo "trace smoke: $fails failed, $pass passed"
  exit 1
fi
echo "trace smoke: $pass passed (exact per-frame lines, JOLT_TRACE=0 / --no-trace opt-out, Throwable surface)"
