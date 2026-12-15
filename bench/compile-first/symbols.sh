set -eu
for bin in baseline lean; do
  echo "$bin"
  ./$bin -e "(require 'jolt.scheme) (println (jolt.scheme/eval-string \"(format \\\"~s\\\" (map (lambda (s) (cons s (and (top-level-bound? s) (procedure? (top-level-value s))))) '(jolt-tier0-try-eval t0-tierup! t0-osr-compile! jolt-form-cache-run aot-compile-worker jolt-make-deferred-fn jolt-ondemand-try-eval)))\"))"
done
