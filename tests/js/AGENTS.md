# tests/js — agent guide

Integration suites run against a built `ad4m-executor`. The SFU wind tunnel has its own
guide: `helpers/sfu/AGENTS.md`. CI-side notes: `../../.circleci/AGENTS.md`; nightly perf
history: `../../scripts/perf/AGENTS.md`.

## Running Integration Tests

The integration tests are in `tests/js`. Four suites, one CI job each:

| Script (in `tests/js`) | CI job | Executors |
|---|---|---|
| `pnpm run test-main` (= `test-main-local`) | `integration-tests-js` (required check) | single-executor suites + Alice/Bob on `bootstrap-languages/local/*`, `--run-holochain false` |
| `pnpm run test-model`, then `pnpm run test-flow` | `integration-tests-model` | the `Ad4mModel` and flow suites. Not part of `test-main`, so a CI run does not run them twice. |
| `pnpm run test-main-server-link` | `integration-tests-multi-node-server-link` | Alice + Bob on local languages, links over the server-link-language and a link-server the suite starts (`tests/js/tests/integration-server-link.test.ts`); then `perspective.status` and `perspective.languageLog` with two managed agents on one multi-user executor and a third on a second executor (`tests/js/tests/perspective-status.test.ts`, `pnpm run test-perspective-status`) |
| `pnpm run test-main-multi-node-holochain` | `integration-tests-multi-node-holochain` | Alice + Bob with Holochain: agent language + p-diff-sync (`tests/js/tests/integration.test.ts`) |

Where a two-executor test belongs: if it only needs one executor to see
languages, neighbourhoods or agent profiles the other published, the local
suite — `startExecutor` points the local language-language, neighbourhood store
and agent-language of every executor at shared directories under
`tests/js/tst-tmp` (`tests/js/utils/sharedStores.ts`). If it needs links to sync
between executors, the server-link suite (and, for p-diff-sync itself, the
Holochain suite); such suites take a `LinkLangConfig` (`utils/linkLangConfig.ts`)
so the same file runs on both link languages.

## AI wind tunnel

`pnpm run ai-wind-tunnel` (in `tests/js`) runs every cell of providers (Ollama,
llama-server, vLLM, whisper-server, speaches) × services (llm, completion,
embeddings, stt, tts) for real through a fresh executor, verifies each answer,
measures it and writes `ai-wind-tunnel/evidence/<class>/<date>-<id>.json`;
`pnpm run ai-wind-tunnel-recommend` derives `ai-wind-tunnel/recommendations.json`
from all evidence. Not in any CI job (it needs real models); the unit tests
(`pnpm run test-ai-wind-tunnel-unit`) are cheap. See `ai-wind-tunnel/README.md`.

- Every measured call goes through the executor as an app's would: endpoints
  and models registered with `ai.addEndpoint`/`ai.addModel` (Ollama models
  pulled with `ai.pullModel`), requests over the SDK and `/v1`. Direct calls
  to the provider only give the executor's overhead.
- A cell is `pass`, `fail` (with the failed check), `unsupported` (the provider
  cannot serve it: `ai-wind-tunnel/matrix.json`) or `skipped` (not available on
  this machine). Never record timing without the checks.
- Shared data the executor will read: the runtime/model manifest at
  `rust-executor/src/ai_service/local/manifest.json`, the hardware-class rules
  `ai-wind-tunnel/hardware-classes.json` with their fixtures
  (`hardware-class-fixtures.json`, which a Rust classifier must pass too), and
  `recommendations.json` (schema v1). Change their meaning only with a schema
  version bump.
- Recommendations cite evidence; a class without evidence has none. Never edit
  `recommendations.json` by hand: add evidence and regenerate (a unit test
  fails when it is stale).
- The run binds free ports on 127.0.0.1 only, never the `AI_WT_RESERVED_PORTS`,
  stops only processes it started and removes only `ai-wt-<run id>-*`
  containers. ts-mocha needs Node 24 (it fails to load under Node 26).

## Port Conflicts

Sometimes an old `ad4m-executor` binary is still running from a previous test run, causing port conflicts. Before running tests, kill any lingering processes:

```bash
pkill -9 ad4m-executor
```

## Rebuild Requirements

The integration tests use the `ad4m-executor` CLI binary. Depending on what code was changed, different rebuilds are required:

| What Changed | Required Rebuild |
|--------------|------------------|
| Rust code in `cli/` | `cargo build --release` in `cli/` |
| Rust code in `rust-executor/` | `cargo build --release` in `cli/` |
| Deno JS (`js_core/*.js`, `*_extension.js`) | `pnpm build` in `rust-executor/` (rebuilds the Deno snapshot) |

**Deno Snapshot**: Anything that changes the content of the Deno JS engine at startup (language bootstrap, `ad4m:host`, or `#[op2]` extension `.js` files) requires rebuilding the snapshot. `pnpm build` in `rust-executor/` does that; `cargo build --release` in `cli/` does not.

## Tenants in tests

A multi-user executor has no email and password sign-up. A test that needs a tenant mints one
with `TenantFactory` (`tests/js/helpers/tenants.ts`): it starts an identity store, and `mint`
starts a person's executor with its own device key, joins the host with `host.join`, waits
until the join is `active` and signs in with that key (`agent.loginWithKey`); it returns the
tenant's DID and a client holding its token. The host and the person's executor both start
with `factory.executorEnv()`, `sharedStores` and a seed whose agent language is the centralized
one; `startAgent({ tenants: true })` (`helpers/executor.ts`) does that and gives
`mintTenant(label)`. A host lets one address join ten times an hour; `executorEnv()` sets
`AD4M_JOINS_PER_HOUR` so a suite can mint more tenants than that. `helpers/rawRpc.ts` sends one raw RPC, for a method the SDK has no call
for. `tests/host-tenants.test.ts` shows the same route step by step.

## Agent-scale wind tunnel

How the work of ONE executor grows with the number of agents it holds. One executor in
multi-user mode, no Holochain, at 10, 20, 50 and 100 agents; each count gets a fresh
executor and data dir. `tests/js/tests/agent-scale.test.ts` runs, per count: onboarding
(each agent joins the host with its own device key and signs in with it, `helpers/tenants.ts`, a few at a time), a concurrent `agent.status` of all agents, writes
(each user a perspective and `AGENT_SCALE_LINKS` links, default 200, in batches of 20, all
users at once), reads (a SPARQL count, all users at once, 5 rounds), events (each user's own
`link-added`, and none of another user's), one shared neighbourhood on the local link
language (all users join; the first writes; time until every member sees it), 30 s idle CPU,
and a restart on the same data (time to ready, and from ready to each user's first answer).
RSS and threads come from `/proc` every second; open perspectives and SPARQL stores from the
executor's `/metrics`.

- Run it: `pnpm run prepare-test-local` once, then `pnpm run test:agent-scale` in `tests/js`
  (`pnpm run test-main-agent-scale` does both). `AGENT_SCALE_COUNTS=10,20` for a short run,
  `AGENT_SCALE_LINKS`, `AGENT_SCALE_IDLE_SECONDS` (30), `EXECUTOR_PATH` as for the other
  suites. Set `PERF_RESULTS_DIR` to get `agent-scale.json`. Run it under a memory cap
  (`systemd-run --user --scope -p MemoryMax=16G -p MemorySwapMax=0`); a count of 100 is a
  few hundred MB of executor. Mocha runs under Node 24 here: `ts-mocha` fails under Node 26.
- It prints each metric by count with `growth_<smallest>_<largest>` and a flag: **a time of
  one call (median, p95, per-agent memory) above 2x is flagged, a total (wall time, RSS,
  threads) above 15x.** A flag never fails the test; `scripts/perf/check` fails a regression
  against the job's own history (rules `agent-scale` in `thresholds.json`). The test fails
  only on a functional error: a user that cannot log in, an event that reaches another user,
  a link that is lost, a perspective that is not back after the restart.
- The pure helpers (percentile, growth, flags, results file, table, `/proc` parsers) are in
  `tests/js/helpers/agent-scale.ts`, with their unit test in `test-perf-unit`.
- `fds_peak` needs root: the executor forbids core dumps (`forbid_core_dumps`), so the
  kernel makes its `/proc/<pid>/fd` readable by root only. Without root the metric is
  left out, not recorded as 0.
- The restart waits for each user's perspective: `agent.unlock` answers before the
  executor has loaded every perspective, so a query at once finds none.

## Svc-scale wind tunnel (hosted-executors spike)

What N tenants cost on ONE node and how fast they answer. `tests/js/tests/svc-scale.test.ts`
reads a topology file (`SVC_TOPOLOGY`, `helpers/svc/topology.ts`, examples in
`helpers/svc/topologies/`) and runs: start, seed (`perspectivesPerTenant` perspectives each),
an idle window, then a load window where `activeShare` of the tenants make rounds of a write, a
read and an event (`helpers/svc/tenants.ts`). Only `topology: "single"` runs: `isolation:
"process-per-tenant"` starts N executors with a data folder each, `"shared-process"` one
multi-user executor with N users. `one-node` and `multi-node` fail with a "not built yet"
error. `sharedSpaces: {spaces, membersEach}` works with `process-per-tenant` only (the other
isolation fails at once): the topology starts a link server, the first member of each space
publishes it, and the other members join it. Space `s` has the tenants `s*membersEach ...`
(wrapping round). `RunningTopology.spaces` lists the spaces; `TenantDriver.adoptShared` makes
the tenant use them. `PERF_RESULTS_DIR` writes `svc-scale.json` (same shape as `agent-scale.json`);
the `svc-scale` rules in `scripts/perf/thresholds.json` judge it; the CircleCI job `svc-scale` is
defined and in no workflow. `scripts/svc-scale-baseline.sh <out>` runs the baseline cases 3 times
and `scripts/perf/svc-scale-summary.mjs` gives median and spread.

- Run it inside a memory cap (`systemd-run --user --scope -q -p MemoryMax=16G -p MemorySwapMax=0`),
  under Node 24, with `NODE_ENV` unset for `pnpm install` (production skips the dev tools).
- The executor forbids core dumps (`PR_SET_DUMPABLE` 0), so `/proc/<pid>/fd` is readable by
  root only: without root the fd count is not recorded and `fd_table` (`FDSize`, an upper bound)
  stands in for it.
- Unit tests: `tests/svc-scale.unit.test.ts` (in `pnpm run test-perf-unit`).

### Svc guest load

`pnpm run svc-guest-load` (`tests/svc-guest-load.test.ts`) shows what guests cost the link
server and whether they slow the paid tenants. 10 paid tenants (every one active) share one
space. For each count in `GUEST_LOAD_COUNTS` (default `0,10,50,200`), repeated
`GUEST_LOAD_REPEATS` times (default 3), a fresh topology and link server start, the guests join,
the processes go quiet, and the tenants run a load window of `GUEST_LOAD_SECONDS` (default 30).
It reports the tenants' write, read and subscribe p50, p95 and p99, and the link server's CPU,
RSS, connections, requests per second and bytes. `PERF_RESULTS_DIR` gets `svc-guest-load.json`
(median of the repeats, with `.min` and `.max`) and `svc-guest-load.web-guests.json`. The test
fails when the write p95 with 50 guests is more than 1.5 times that with none. It also fails when
the link server gets less than half the commits of the 0-guest run at some count: a tenant's
write returns before the server has it, so a stalled replication gives a fast but false write p95.
There is no CI job.

- The guests' key requests make each tenant grant keys. This pushes each tenant over the server
  limit of 300 requests per minute per JWT, and replication stops for about a minute. The test
  waits `GUEST_LOAD_COOLDOWN_SECS` (default 75) after the guests join, so the window shows the
  steady state. Set it to 0 to measure the flash crowd.

- The guests are protocol-level clients (`helpers/svc/guest-load.ts`, `ProtocolGuest`): they
  authenticate, open the WebSocket and fetch `/sync`, as the server link language does. Each
  guest binds its own loopback address, because the server limits each IP to 100 auth requests
  per minute.
- The web executor (wasm) of this tree cannot join a neighbourhood: it has no language runtime
  (`neighbourhood.join` answers `404 Unknown type`) and it contacts no outside host. The case
  `GUEST_LOAD_WEB` (default `10,50`) boots that many web executors in worker threads
  (`helpers/svc/web-guest-worker.mjs`), records the hosts they contact and checks the memory. It
  needs `bash scripts/web-executor/build.sh node`. Each web executor uses about 160 MiB.
- The link server has no metrics endpoint. `helpers/svc/link-server-probe.ts` counts its request
  log lines, its sockets in `/proc/net/tcp` and its bytes in `/proc/<pid>/io`. The bytes are an
  upper bound: they include the SQLite file. The server does not tell tenants and guests apart.
- Unit tests: `tests/svc-guest-load.unit.test.ts` (in `pnpm run test-perf-unit`).

## Link-scale wind tunnel

How the server link language and the link server hold up as a room grows.
`tests/js/tests/link-scale.test.ts` starts one link server and, per network profile and room
size, two fresh executors (multi-user, no Holochain): Alice publishes a room of N links (time
until the link server's database holds them all), Bob joins (time to the room key, to his first
query, to all N links, and the end-to-end latency of a small language call made again and again
during the render), 20 small commits in turn, then Bob stops while Alice commits N/4 links and
the test times his catch-up after the restart. A last case per profile ramps diffs added in one
call (`LINK_SCALE_RAMP`, default 2000,5000,10000,15000 links, a room each that Bob joined) for
the largest Bob holds whole within the deadline (`max_received_diff_links`). With
`LINK_SCALE_LARGE` set (the nightly job sets 100000), a large room over loopback with a third
executor: Bob and Carol join together, Bob restarts and catches up an N/10 diff, and each
member's peak memory (VmHWM) and language directory size are recorded. The case fails when an
executor exits or a language directory reaches 1 MB: the language keeps a cursor, not links. The
size leaves out SQLite's `-wal` and `-shm` files of the language's store, which SQLite bounds at
its checkpoint.

- The ramp expects the executor to commit a large diff in batches (coasys/ad4m#2043). Without
  that, a diff past the server's 10 MiB body limit can fail the job.
- Profiles: `loopback` (direct) or a profile of `tests/js/helpers/throttle-proxy.ts`, a TCP
  proxy that shapes each connection (`wan`: 285 ms RTT, 0.32 MB/s up, 0.64 MB/s down;
  `mobile`: 150 ms, 64 KiB/s). Its timing test (`throttle-proxy.timing.test.ts`) runs first.
- Run it: `pnpm run prepare-test-local` once, then `pnpm run test:link-scale` in `tests/js`.
  `LINK_SCALE_COUNTS` (default 1000,5000,20000), `LINK_SCALE_PROFILES` (loopback,wan),
  `LINK_SCALE_RAMP`, `LINK_SCALE_LARGE` (unset: no large room); `PERF_RESULTS_DIR` writes
  `link-scale.json`. It needs
  `link-server/dist` and its native modules (`pnpm --filter @coasys/link-server install`).
- The test fails only on a functional error: a room key that never comes, a link that never
  arrives, a count off after the catch-up, a ramp step Bob does not hold in time (only a clean
  refusal ends the ramp: a 4xx, no 5xx, at most 3 attempts, none left unanswered). A slow number is
  judged by `scripts/perf/check` (rules `link-scale` in `thresholds.json`).
- Commits are read from the link server's request log (`POST /rooms/<id>/commit` and its
  status), so retries and duplicates show as `server.commit_attempts`. The room key is the
  language's `E2E key ring acquired` log line, which the executors print at
  `rust_executor::js_core::utils_extension=debug`.
