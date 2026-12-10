# Web executor boot timeline

Measured with Playwright on `/usr/bin/chromium` against the local `we-web-exec`
build (`http://127.0.0.1:8787`, staging seed). The driver clicks "Run ADAM in
this browser" in the real Connect UI, injects `[tl]` marks into the served
`worker.js` (marks buffered in `self.__tlMarks`), times every network request,
and probes `language.get` per seed language plus `agent.status` for the first
answered RPC. Times are ms from navigation start. Driver: `timeline.mjs` in the
task's scratch dir.

## Before (`data/web-connect-probe`, commit 1c0d17415)

### First boot (fresh profile, create agent)

| t (ms) | event |
|---:|---|
| 0 | navigation start |
| 1093 | We page loaded, Connect options visible |
| 2067 | `worker.js` fetched, worker eval |
| 2069–2094 | wasm fetch + `__wbg_init` (25 ms) |
| 2094–2101 | IndexedDB file-store load + `restore_files` + `open_storage` (7 ms) |
| 2101–2201 | `core.boot` (config, db, wallet, agent service, handler map — 100 ms) |
| 2201 | worker posts `ready` — **RPC answers** |
| 2298 | first answered RPC (`agent.status`) |
| 2321 | passphrase form visible ("Starting ADAM" spinner until then showed only 'Loading the executor in this browser…') |
| 2330 | create-agent submitted |
| 2203–4274 | **system language load, sequential**: LL eval (5 ms) → agent fetch 598 ms + load 14 ms → neighbourhood fetch 290 ms → perspective fetch 237 ms → link-1 fetch 335 ms (load **fails**: no storagePath in seed `languageSettings`) → link-2 fetch 285 ms + load 8 ms |
| 4275 | `agent.generate` returns — it waited out the whole system load (~1.95 s of the ~2 s it took) |
| 4357 | agent unlocked — **app usable** |
| 4275–9472 | background: agent publish `expressionCreate` (~5.2 s, store.ad4m.dev unreachable from this env), two `expressionGet` meta probes, DM-language fetch+load |
| 24841 | `neighbourhood.joinFromUrl` → ok in 282 ms |

Observations:

- The worker already posts `ready` right after `core.boot`; the RPC that blocks
  is `agent.generate`/`agent.unlock` — they wait for the **whole** system load
  (`wait_system_languages`), not just the agent language.
- The system load installs one language at a time; every `languageGetSource`
  goes through the single language-language host queue, so fetch latencies
  serialize (~2.05 s total here; on a slow link each fetch is the bottleneck).
- Load (module eval + init) is ~3–20 ms per language — cheap; **fetch dominates**.
- Link-1 (`QmzSYwde85N2gm…`) fails on `init`: the bundle asks for
  `readStorageFile` and the seed's `languageSettings` gives it no
  `storagePath`. Pre-existing seed gap, surfaced per-language.
- No boot-progress signal reaches the page: the UI spinner is static and the
  app cannot tell "executor busy" from "language n of m still loading".

### Boot after reload (unlock existing agent)

| t (ms, from reload nav) | event |
|---:|---|
| 0 | reload navigation |
| ~500 | worker eval → wasm init → files → storage → `core.boot` → `ready` (all phases re-run; ~0.5 s) |
| 2827–2833 | language-language re-evaluated (no cache) |
| 2834–3237 | every bundle **re-fetched and re-verified** through the same serial LL queue: NH link lang (from `ensure_link_language`) + agent + neighbourhood + perspective + link-1 (fails again) + link-2 |
| 3652 | unlock submitted (form appeared at ~3.65 s) |
| 3652–12210 | `agent.unlock` waits the whole re-load — **8.5 s** |
| 12210 | agent unlocked |
| 27257 | join after reload: ok in 1 ms (perspective restored, link language re-attached) |

### What the numbers say

| metric | first boot | reload |
|---|---:|---:|
| nav → first answered RPC | ~2.3 s | ~0.5 s |
| nav → interactive (unlocked) | ~4.4 s | ~12.2 s |
| system languages | ~2.1 s sequential, blocking `generate` | ~4.0 s re-fetched, blocking `unlock` |

The executor's core is fast (≈0.5 s to `ready`). Everything the user waits on
is language work: serial fetches, whole-load waits on calls that need only one
language, and a full re-fetch on reload because verified bundles are not kept.

## After (`data/web-async-boot`)

Same driver and marks, rebuilt `we-web-exec` dist against this branch's
`connect` + `worker.js` + 14.2 MiB wasm.

### First boot (fresh profile, create agent)

| t (ms) | event |
|---:|---|
| 908 | navigation start |
| 2591 | Connect options visible |
| 2650 | `worker.js` fetched, worker eval |
| 2652–2675 | wasm fetch + `__wbg_init` (23 ms) |
| 2675–2684 | file-store load + `restore_files` + `open_storage` |
| 2684–2788 | `core.boot` (104 ms) |
| 2789 | worker posts `ready` — **RPC answers** |
| 2884 | first answered RPC (`agent.status`) |
| 2904 | passphrase form visible — now with live progress lines behind it |
| 2913 | create-agent submitted |
| 3438 | **agent unlocked — 525 ms** (was 2027 ms): `agent.generate` waits only for the agent language, which was already loaded |
| 2791–11033 | system languages load in the background — LL eval, then per-language install futures; fetches still serialise on the single language-language host-call channel (~8.2 s wall here, one slow 5.2 s R2 download) — now invisible to the user |
| 23666 | `neighbourhood.joinFromUrl` → ok in 458 ms |

`linkLanguage0` still fails init with "language storage directory not
available" — the pre-existing seed gap (no `storagePath` in
`languageSettings`), unchanged.

### Boot after reload (unlock existing agent)

| t (ms) | event |
|---:|---|
| 23832 | reload navigation |
| 24188 | worker eval |
| 24190–24220 | wasm re-fetch (29 ms — still no HTTP cache on the 14 MiB wasm) |
| 24220–24303 | files + storage + `core.boot` → `ready` (83 ms) |
| 26622–26670 | **all six seed languages in ~48 ms, in parallel**: LL re-eval 6 ms, then five `load:start` within 4 ms — verified bundles served from the web file store, **zero language requests on the network** (baseline re-fetched every bundle over ~4 s) |
| 27020–27042 | NH link language from `ensure_link_language`, also cache-hit |
| 27466 | first answered RPC (`agent.status`) |
| 27468 | unlock submitted — system languages already done |
| 28003 | **agent unlocked — 535 ms** (was 8558 ms): `agent.unlock` waits only for the agent language |
| 43010 | `neighbourhood.joinFromUrl` after reload → ok in 2 ms |

### What changed, by the numbers

| metric | before | after |
|---|---|---|
| nav → first answered RPC (first boot) | ~2.3 s | ~2.9 s (unchanged; wasm fetch dominates) |
| create-submit → unlocked | ~2.0 s | **~0.5 s** |
| unlock-submit → unlocked (reload) | ~8.6 s | **~0.5 s** |
| language bundle requests on reload | 7 re-fetches | **0** |
| system load shape | sequential, blocking `generate`/`unlock` | per-language install futures in background; fetches serialise on the LL channel; verified bundles cached in the web file store |
| progress visibility | none — static spinner | `boot-progress` events → Connect 'Starting ADAM' view + `client.on('boot-progress')` |

Calls that need no language answer while installs run; calls that need a
specific language wait on that language's install future alone (30 s timeout,
clear error). The worker stays responsive — verify/hash and module eval yield
between steps.

## After (`data/web-asset-cache`): the executor files cached, every step timed

Measured by the e2e case `connect: a warm reload boots from the asset cache`
(Playwright, `/usr/bin/chromium`, the package source through a routed tarball
fetch). `t` is ms from page start; `[ad4m boot]` lines are the page's and the
Worker's own timings. Localhost numbers — a real ~1 s tarball download makes
the warm/cold gap that much wider.

### Cold boot (fresh Cache Storage)

| t (ms) | event |
|---:|---|
| 86 | progress `download` — cache miss (13 ms), tarball fetch starts |
| 142 | progress `verify` — fetched (33 ms), untarred (22 ms), digests (17 ms) |
| 159 | progress `worker` — digests checked, Worker spawning |
| 177 | `wasm` — wasm-compile 23 ms, instantiate 1 ms |
| 206 | `boot` — files 1 ms, storage 5 ms, core.boot 107 ms |
| 313 | **`ready`** — RPC answers; `[ad4m boot] cache-write 31 ms` floated meanwhile |

### Warm reload (digest-keyed Cache Storage hit)

| t (ms) | event |
|---:|---|
| 35 | progress `download` **status `cached`** — cache hit, 5 files, 11 ms; **zero fetches** |
| 38 | progress `worker` |
| 48 | `wasm` — wasm-compile 22 ms, instantiate 1 ms |
| 77 | `boot` — files 2 ms, storage 5 ms, core.boot 26 ms |
| 103 | **`ready`** — 3.0x faster than cold here; the skipped ~1 s download is the real win |

One tarball fetch across both boots; the warm Worker runs from a blob: URL of
the cached bytes. No compiled-module cache: Chromium refuses `WebAssembly.Module`
in IndexedDB (`DataCloneError`), and `WebAssembly.compile` is lazy anyway
(~20–30 ms here — background tier-up continues past it).

### Wasm size (`web_executor_bg.wasm`)

| stage | before (default release) | after (LTO + codegen-units=1) |
|---|---:|---:|
| cargo release | 20,310,614 (19.4 MiB) | 16,994,507 (16.2 MiB) |
| wasm-bindgen | 18,427,974 (17.6 MiB) | 15,347,003 (14.6 MiB) |
| wasm-opt -Oz | 14,919,070 (14.2 MiB) | **13,087,588 (12.5 MiB), −12.3%** |
| gzip -9 | 5,906,612 (5.6 MiB) | 5,401,041 (5.2 MiB), −8.6% |

The workspace has no `[profile.release]`: rustc defaults (opt-level 3, no LTO,
no strip; panic=abort is the wasm32 default regardless). The LTO and
codegen-unit overrides ride `CARGO_PROFILE_RELEASE_*` env vars inside
`scripts/web-executor/build.sh`, so native builds keep their defaults.
`opt-level=z` was not taken: an unmeasured runtime-perf risk for at most a
small further shrink on top of LTO.
