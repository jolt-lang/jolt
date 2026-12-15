set -eu
export JOLT_CACHE_DIR="$PWD/small-$1" JOLT_NO_USER_DEPS=1
j="$PWD/$1"
dir="$PWD/sanity-$1"
mkdir -p "$dir/src"
cd "$dir"
echo '{:paths ["src"]}' > deps.edn
cat >src/helper.clj <<'EOF'
(ns helper)
(defmacro plus [a] `(+ ~a 1))
(println "side")
EOF
cat >src/app.clj <<'EOF'
(ns app (:require [helper :refer [plus]]))
(defn answer [x] (plus x))
(defn boom [] (throw (Exception. "expected")))
(defn -main [& args]
  (println (answer 41) (with-redefs [answer (constantly 13)] (answer 100)))
  (when (seq args) (boom)))
EOF
for phase in cold warm recompile; do
  if [ "$phase" = recompile ]; then sed -i '' 's/~a 1/~a 2/' src/helper.clj; fi
  JOLT_DEBUG=1 "$j" run -m app 2>&1 | grep -E 'aot|^side|^[0-9]|error|Exception'
done
"$j" run -m app err 2>&1 | head -10
find "$JOLT_CACHE_DIR" -name '*.so' | wc -l
