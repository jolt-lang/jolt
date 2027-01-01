// web-smoke.cjs — run a built browser bundle under node and check what it says.
//
//   node host/gambit/web-smoke.cjs target/gambit/jolt-web.js [profile]
//
// The gsi gates run the boot interpreted, so they never see what gsc did to it:
// the declarations gen-boot.ss writes and the renaming shorten-js.ss does only
// exist in the compiled bundle. This drives the bundle through the same two
// globals the page uses (joltQueue in, joltOut(kind, text) out) and compares
// each answer. With profile `repl` the regex rows expect the excluded-group
// error instead, and with `browser` the pprint row expects no clojure.pprint.

const { Worker, isMainThread, parentPort, workerData } = require('worker_threads');

// The bundle runs in a worker: a form that spins (the repl profile's println
// recursed forever) never yields, so a timer on its own thread would never fire.
if (!isMainThread) {
  globalThis.joltQueue = [];
  globalThis.joltOut = (kind, text) => parentPort.postMessage([kind, text]);
  parentPort.on('message', (src) => globalThis.joltQueue.push(src));
  require(workerData);
  return;
}

const bundle = require('path').resolve(process.argv[2] || 'target/gambit/jolt-web.js');
const profile = process.argv[3] || 'full';
const noRegex = profile === 'repl';
const noPprint = profile === 'browser';
const excluded = ['error', /regex feature group was excluded/];

const cases = [
  ['(+ 1 2)', 'result', '3'],
  // println goes through clojure.pprint's write hook; it hung the repl profile
  ['(println "hi" :k [1 2])', 'out', 'hi :k [1 2]\n', 'result', 'nil'],
  ['(newline)', 'out', '\n', 'result', 'nil'],
  ['(with-out-str (prn {:a 1 :b [1 2 3]}))', 'result', '"{:a 1, :b [1 2 3]}\\n"'],
  ['(do (defrecord P [x y]) (assoc (->P 1 2) :z 3))', 'result', '#user.P{:x 1, :y 2, :z 3}'],
  ['(do (defprotocol Area (area [s])) (extend-type P Area (area [p] (* (:x p) (:y p)))) (area (->P 3 4)))',
   'result', '12'],
  ['(do (defmulti shape :kind) (defmethod shape :circle [s] (* 3 (:r s) (:r s))) (shape {:kind :circle :r 2}))',
   'result', '12'],
  ['(take 5 (map * (range) (iterate inc 10)))', 'result', '(0 11 24 39 56)'],
  ['(try (throw (ex-info "boom" {:a 1})) (catch clojure.lang.ExceptionInfo e [(ex-message e) (ex-data e)]))',
   'result', '["boom" {:a 1}]'],
  ['(/ 22 7)', 'result', '22/7'],
  // eval'd code calls the fx aliases as procedures (eval-fns.ss): try/finally
  // writes fx+/fx-, the bit-op inline fxxor/fxior, ^long arithmetic fx+
  ['(let [a (atom 0)] [(try 1 (finally (swap! a inc))) @a])', 'result', '[1 1]'],
  ['[(bit-xor 12 10) (bit-or 12 3)]', 'result', '[6 15]'],
  ['(let [f (fn [^long a ^long b] (+ a b))] (f 40 2))', 'result', '42'],
  // reify interns its protocol list in an equal-hash table: the object->string
  // fold on this target, equal?-hash being unlinked
  ['[(str (reify Object (toString [_] "r1"))) (str (reify Object (toString [_] "r2")))]', 'result', '["r1" "r2"]'],
  ['(bit-and 1392991556 255)', 'result', '68'],
  // what an entry set!s, or the namespace it changes to, the next one finds
  ['(set! *print-length* 2)', 'result', '2'],
  ['(range 5)', 'result', '(0 1 ...)'],
  ['(set! *print-length* nil)', 'result', 'nil'],
  ['{:a/b 1 :a/c 2}', 'result', '#:a{:b 1, :c 2}'],
  ["(do (in-ns 'zork) nil)", 'result', 'nil'],
  ['(clojure.core/str clojure.core/*ns*)', 'result', '"zork"'],
  ["(do (clojure.core/in-ns 'user) nil)", 'result', 'nil'],
  ['(hash :kw)', 'result', '1158308175'],
  ['(sorted-map :b 2 :a 1 :c 3)', 'result', '{:a 1, :b 2, :c 3}'],
  ['(into [] (comp (filter odd?) (map inc)) (range 10))', 'result', '[2 4 6 8 10]'],
  ['(format "%05.2f|%s" 3.14159 :x)', 'result', '"03.14|:x"'],
  ['(keyword "ns" "k")', 'result', ':ns/k'],
  ['(re-find #"(\\d+)-(\\d+)" "ab 12-34")', ...(noRegex ? excluded : ['result', '["12-34" "12" "34"]'])],
  ['(clojure.string/split "a,b,,c" #",")', ...(noRegex ? excluded : ['result', '["a" "b" "" "c"]'])],
  ['(with-out-str (clojure.pprint/pprint {:a (range 12)}))',
   ...(noRegex ? excluded
       : noPprint ? ['error', /No such namespace: clojure\.pprint/]
       : ['result', '"{:a (0 1 2 3 4 5 6 7 8 9 10 11)}\\n"'])],
];

let failures = 0;
let i = -1;
let got = [];
const t0 = Date.now();

function check() {
  const [src, ...want] = cases[i];
  const ok = want.length === got.length &&
    want.every((w, k) => (w instanceof RegExp ? w.test(got[k]) : w === got[k]));
  if (ok) console.log(`  ok     ${src}`);
  else { failures++; console.log(`  FAIL   ${src}\n         want ${JSON.stringify(want.map(String))}\n         got  ${JSON.stringify(got)}`); }
}

function next() {
  if (++i === cases.length) {
    console.log(`web-smoke: ${failures} failure(s), boot + ${cases.length} forms in ${Date.now() - t0} ms`);
    process.exit(failures ? 1 : 0);
  }
  got = [];
  worker.postMessage(cases[i][0]);
}

// A browser worker parses the bundle with far less stack than node gives a
// thread by default, and a deep enough expression (a long quoted list compiles
// to nested cons calls) loaded under node but died in Chrome with "Maximum call
// stack size exceeded". Half a megabyte failed on those bundles.
const worker = new Worker(__filename, {
  workerData: bundle,
  resourceLimits: { stackSizeMb: +(process.env.WEB_SMOKE_STACK_MB || 0.5) },
});
let timer;
function arm() {
  clearTimeout(timer);
  timer = setTimeout(() => {
    console.log(`web-smoke: TIMEOUT at ${i < 0 ? 'boot' : cases[i][0]}`);
    process.exit(1);
  }, +(process.env.WEB_SMOKE_TIMEOUT_MS || (i < 0 ? 120000 : 20000)));
}
worker.on('message', ([kind, text]) => {
  if (kind === 'ready') { console.log(`web-smoke: ${bundle} ready in ${Date.now() - t0} ms`); next(); arm(); return; }
  got.push(kind, text);
  if (kind !== 'out') { check(); next(); arm(); }
});
worker.on('error', (e) => { console.log(`web-smoke: bundle threw ${e && e.message}`); process.exit(1); });
arm();
