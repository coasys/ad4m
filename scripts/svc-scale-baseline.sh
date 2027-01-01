#!/usr/bin/env bash
# The baseline of the svc-scale wind tunnel: every case below, RUNS times (default 3), each run
# writing $OUT/<case>/run<k>/svc-scale.json; then the summary (median, min, max per metric).
#
#   systemd-run --user --scope -q -p MemoryMax=16G -p MemorySwapMax=0 scripts/svc-scale-baseline.sh <out-dir>
#
# Run it inside a memory cap: the 50-tenant cases start 50 executors. It needs the executor
# built (`cargo build --release --manifest-path cli/Cargo.toml`) and the local test languages
# (`cd tests/js && pnpm run prepare-test-local`), under Node 24. CASES="ppt-10 sp-50" runs just
# those. A run is skipped, and the script exits 1, when less than MIN_AVAILABLE_GIB (default 24)
# of memory is available.
set -uo pipefail

OUT=${1:?usage: svc-scale-baseline.sh <out-dir>}
RUNS=${RUNS:-3}
ROOT=$(cd "$(dirname "$0")/.." && pwd)
CASES=${CASES:-"idle-hc-off idle-hc-on one-5p-hc-off ppt-10 sp-10 ppt-50 sp-50"}
DURATION=${DURATION:-30}

topology() { # tenants perspectives holochain isolation
  printf '{"topology":"single","tenants":%s,"perspectivesPerTenant":%s,"holochain":%s,"isolation":"%s","activeShare":0.1,"durationSecs":%s}\n' "$1" "$2" "$3" "$4" "$DURATION"
}

case_json() {
  case "$1" in
    idle-hc-off) topology 1 0 false process-per-tenant ;;
    idle-hc-on) topology 1 0 true process-per-tenant ;;
    one-5p-hc-off) topology 1 5 false process-per-tenant ;;
    ppt-10) topology 10 5 false process-per-tenant ;;
    sp-10) topology 10 5 false shared-process ;;
    ppt-50) topology 50 5 false process-per-tenant ;;
    sp-50) topology 50 5 false shared-process ;;
    *) echo "unknown case $1" >&2; return 1 ;;
  esac
}

status=0
for c in $CASES; do
  for k in $(seq 1 "$RUNS"); do
    dir="$OUT/$c/run$k"
    mkdir -p "$dir"
    case_json "$c" > "$dir/topology.json" || exit 2
    avail=$(free -g | awk '/^Mem:/ {print $7}')
    echo "=== $c run $k: ${avail} GiB available before"
    if [ "$avail" -lt "${MIN_AVAILABLE_GIB:-24}" ]; then
      echo "SKIPPED: $c run $k (less than ${MIN_AVAILABLE_GIB:-24} GiB available: the machine is not safe for it)"
      status=1
      continue
    fi
    ( cd "$ROOT/tests/js" && SVC_TOPOLOGY="$dir/topology.json" PERF_RESULTS_DIR="$dir" pnpm run test:svc-scale ) > "$dir/run.log" 2>&1 \
      || { echo "FAILED: $c run $k (see $dir/run.log)"; status=1; }
  done
done
node "$ROOT/scripts/perf/svc-scale-summary.mjs" "$OUT" > "$OUT/summary.md"
exit $status
