#!/usr/bin/env bash
# Runs points of the multi-user executor scaling sweep (tests/js/tests/svc-sweep.test.ts), one
# point after the other, each in its own memory-capped scope, and writes one JSON per run:
#   <out>/<point>/run<k>/<point>.json   (and run.log, topology.json)
#
# usage: scripts/svc-sweep.sh <out-dir> <spec>...
#   spec = name:members:perspectives:links:activeShare[:repeats[:loadSecs[:sharedSpaces]]]
#   sharedSpaces = neighbourhoods that every member joins (the first member publishes them)
# example: scripts/svc-sweep.sh /tmp/out base:50:5:50:0.1:3 n100:100:5:50:0.1:1
#
# Needs: Node 24 on PATH, a release build (EXECUTOR_PATH or target/release/ad4m-executor),
# `pnpm run prepare-test-local` done. Env: SVC_SWEEP_MEMORY_MAX (default 16G),
# SVC_SWEEP_MIN_AVAILABLE_GIB (default 24: a point does not start with less available memory),
# SVC_SWEEP_RSS_STOP_MIB (default 13000), SVC_SWEEP_LINKS is set per spec. Diagnostics (read by the
# test): SVC_SWEEP_THREADS=1 (CPU per thread name in each idle window and in the load window), SVC_SWEEP_CLOSE_SOCKETS=1 (an
# extra idle window with every member's connections closed), SVC_SWEEP_STOP_AFTER_IDLE=1,
# SVC_SWEEP_EXTRA_IDLE_WINDOWS=<n>, SVC_SWEEP_IDLE_SECONDS=<n>, SVC_SWEEP_LISTEN_ACTIVE_ONLY=1 (only the
# active members ask for `link-added`; the load result also reports the test process's own CPU and
# event-loop delay, because every member's client runs in that one process). SVC_SWEEP_PASSIVE_PROCS=<n>
# runs the passive (non-active) members' clients in n child Node processes: they watch `link-added`
# and count the events; the active members and the latency timing stay in the test process. The
# load result then has a `passive` block: per child CPU, loop figures, events got against the
# expected count (every link the active members wrote into the shared spaces). Not with
# SVC_SWEEP_LISTEN_ACTIVE_ONLY=1.
# Client profile (read by the test; default is the worst case: every member online, watching
# `link-added` on every perspective, active members writing every 200 ms):
#   SVC_SWEEP_WATCH_OPEN=<k>     each member watches `link-added` only on k shared spaces (member i: spaces
#                                i, i+1, ... mod the number of spaces, so members spread evenly) and on its
#                                private perspectives, with the per-perspective watch of the SDK
#                                (`on(..., { perspective })`). Active members then write only into the
#                                perspectives they watch (a round waits for its own event). Works with
#                                SVC_SWEEP_PASSIVE_PROCS; the expected event count is then per member.
#   SVC_SWEEP_ONLINE_SHARE=<f>   only this share of the members keeps a client open in the load (the active
#                                members always do); the others close their clients and watch nothing.
#   SVC_SWEEP_THINK_MS=<ms>      pause between the rounds of an active member (default 200).
#   SVC_SWEEP_HOLOCHAIN=1        the host runs Holochain and the shared spaces use the Holochain link
#                                language (bootstrap-languages/p-diff-sync/build/bundle.js must be built).
#                                The restart stage is skipped. SVC_SWEEP_SMAPS then copies only `status`:
#                                the host refuses its smaps files (EACCES).
#   SVC_SWEEP_SLICE_SECS=<n>     also record the executor's CPU in consecutive n-second slices of the load
#                                window (`loadSlicesCpuPct`).
# tests/js/tests/svc-sweep-remote.test.ts is the variant with a second executor that joins one shared
# space over Holochain (its own knobs are in its header).
# The point file records the values under `profile` and the executor's open connections at the load start.
set -u
out="${1:?usage: svc-sweep.sh <out-dir> <spec>...}"
shift
root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
mem="${SVC_SWEEP_MEMORY_MAX:-16G}"
min_avail="${SVC_SWEEP_MIN_AVAILABLE_GIB:-24}"
mkdir -p "$out"
cd "$root/tests/js" || exit 1
unset NODE_ENV

for spec in "$@"; do
  IFS=: read -r name members persp links active repeats secs shared <<<"$spec"
  repeats="${repeats:-1}"
  secs="${secs:-30}"
  shared="${shared:-0}"
  for k in $(seq 1 "$repeats"); do
    avail=$(awk '/MemAvailable/ {printf "%d", $2/1048576}' /proc/meminfo)
    if [ "$avail" -lt "$min_avail" ]; then
      echo "SKIP $name run$k: ${avail} GiB available, need ${min_avail}" | tee -a "$out/skipped.txt"
      continue
    fi
    dir="$out/$name/run$k"
    mkdir -p "$dir"
    cat >"$dir/topology.json" <<JSON
{"topology":"single","isolation":"shared-process","tenants":$members,"perspectivesPerTenant":$persp,"activeShare":$active,"sharedSpaces":{"spaces":$shared,"membersEach":$members},"durationSecs":$secs}
JSON
    echo "== $name run$k: members=$members perspectives=$persp links=$links active=$active  load: $(cut -d' ' -f1-3 /proc/loadavg)"
    SVC_TOPOLOGY="$dir/topology.json" SVC_SWEEP_LINKS="$links" SVC_SWEEP_POINT="$name" \
      PERF_RESULTS_DIR="$dir" LOCAL_MODE=true \
      systemd-run --user --scope -q -p MemoryMax="$mem" -p MemorySwapMax=0 \
      npx ts-mocha -p tsconfig.json --timeout 14400000 --exit tests/svc-sweep.test.ts >"$dir/run.log" 2>&1
    echo "   exit $? ($(test -f "$dir/$name.json" && echo json || echo 'NO JSON'))"
  done
done
