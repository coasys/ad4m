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

## Social harness (`Cast`)

`pnpm run test-main-identity-social` (suite script `test-identity-social`) runs the social test files
that share `Cast` (`helpers/identity.ts`). It is not in a CI job yet. `Cast.start(names)` starts one
identity-store and, for every name, a holder (`Holder`) connected to an executor of that name
(`startIdentityNode`: multi-user mode, no Holochain, the centralized agent language). It starts the
executors together, so a cast of six takes about as long as one executor. Methods: `holder(name)`,
`node(name)`, `restartStore()` (same database, port, key and clock), `fastForward(ms)` and `stop()`.

The store is built with the `test-clock` feature (`build-identity-social`, and `Cast.start` asks cargo
again). `fastForward(store, ms)` and `IdentityStore.clock()` use that build's `/v1/test/clock` route;
the clock only goes forward, whole seconds. Against a default store they fail with a message that
names the missing feature. `scripts/social-demo.ts` runs the cast for a human and prints each step
(`pnpm run social-demo`; same prerequisites as the suite).

The store and the executors are built with the `format-2` features (`identity-store/format-2`,
`ad4m/format-2`, `ad4m-identity-client/format-2`), so the social suites read and write key log
format 2. `Cast.start(names, dir, { storeSettings })` sets the store's env (`CHANGE_DELAY_S`,
`MIN_RECOVER_DELAY_S`, `MAX_RECOVER_DELAY_S`); format 2 itself has no setting, the build decides. `cast.addExecutor(name, initArgs,
{ executable, env, custodyCredential, credential })` starts one more executor, with no holder: for a
device that joins later, or an executor of another build (`executable`).

`tests/identity-recovery.test.ts` runs a social recovery (owner, four guardians, a reader, a new
device) on real executors. Each guardian first makes a relationship credential with the owner
(`vrcOffer`, `vrcPropose`, `vrcReceive`) before the `guard`; the owner hands each guardian its
sealed share of the guardians key (`guardians-accept`). Every approval carries that credential, a
nonce that the recovering device issued, and the guardian's share (`recover-ask` with `count`
answers one ask for each guardian: each ask holds the nonce and the share key; `guardian-approve`
answers the approval and the sealed share). The cases cover no credential, a repeated nonce, a
nonce not issued, and a credential younger than the change delay (refused until `fastForward` ages
it; that case runs before the first `fastForward`, because the store's clock offset only grows).
After three guardians approved and the `recover` landed, `recover-record` opens the old record, so
that the restore reads the same policy and the same credentials of the owner. It needs
`AD4M_OLD_EXECUTOR`, the path of an `ad4m-executor` built
from origin/dev (no `format-2` feature): the suite fails when it is unset, and checks that this build
reports `newerFormat` for the recovered identity. The test crosses the delays with `fastForward`
and then waits for the store's sweep (every 60 s). A signed store request is good for 60 s on the
store's clock, so the moves of the clock stay under 60 s in all, and signed calls (`cancel`,
`identity.pending`) run before the clock is far ahead.

The identity suites (`pnpm run test-main-identity`, which runs `test-identity`) start a real identity store and one executor for each person. `tests/identity-vrc.test.ts` makes a relationship credential between two executors. `tests/identity-discovery.test.ts` (`pnpm run test-identity-discovery`) puts three executors in a line (A knows B, B knows C, each pair by a real credential exchange) and asks along it: the test carries the sealed texts between the executors, as an app does, and reads every perspective to show that no executor stored the ask or the path. A bare `test-identity-discovery` needs `pnpm run prepare-test-local` first.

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
