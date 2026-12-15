set -eu
for bin in baseline lean; do
  echo "$bin"
  printf '%s\n' '(defn value [] 1)' '(defn caller [] (value))' '(caller)' '(defn value [] 2)' '(caller)' '(defn bad [] (missing))' '(+ 40 2)' ':repl/quit' | env JOLT_CACHE_DIR="$PWD/repl-$bin" "./$bin" repl
done
