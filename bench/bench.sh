#!/bin/bash
# bench/bench.sh LABEL -- time one from-scratch pipeline build.
#
# Run from the project root. Invalidates every target, rebuilds with the
# current _targets.R and .env (NOVELS_WORKERS), and reports wall-clock time,
# the peak RSS summed over all R processes (the main session plus crew
# workers, which /usr/bin/time does not see), and the CV baseline check.
# Logs go to $BENCH_OUT (default: a fresh directory under ${TMPDIR:-/tmp}).
set -u
label=${1:?usage: bench/bench.sh LABEL}
[ -f _targets.R ] || { echo "run from the project root" >&2; exit 1; }
out=${BENCH_OUT:-$(mktemp -d "${TMPDIR:-/tmp}/novels-bench.XXXXXX")}

Rscript -e 'if (nrow(targets::tar_meta())) targets::tar_invalidate(tidyselect::everything())' || exit 1

( while true; do
    ps -C R,Rscript -o rss= |
      awk -v t="$(date +%T)" '{s += $1} END {printf "%s %.2f\n", t, s / 1048576}'
    sleep 2
  done > "$out/mem-$label.log" ) &
sampler=$!
/usr/bin/time -v -o "$out/time-$label.txt" \
  Rscript -e 'targets::tar_make(reporter = "timestamp")' > "$out/make-$label.log" 2>&1
status=$?
kill "$sampler"

grep -E "Elapsed|Exit status" "$out/time-$label.txt"
echo "peak GB (all R processes): $(sort -k2 -n "$out/mem-$label.log" | tail -1 | cut -d' ' -f2)"
[ "$status" -eq 0 ] || { echo "build failed: $out/make-$label.log" >&2; exit "$status"; }
Rscript -e 'x <- targets::tar_read(cv_baseline_check)
cat("max |delta| vs baseline:", max(abs(x$delta)), " beyond 2 SE:", sum(x$beyond), "\n")'
echo "logs: $out"
