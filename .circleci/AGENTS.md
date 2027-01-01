# .circleci — agent guide

CI config (`config.yml`) and its scripts.

`integration-tests-mcp` runs on dev pushes only (a branch filter in
`build-and-test`), from `build`'s stash. To run it on a PR, run its script
locally. `integration-tests-sfu-e2e` runs on every
PR that passes `heavy_gate`, except one whose changed files are all on
`.circleci/sfu-e2e-skip-paths` (the "Path gate" step,
`.circleci/scripts/paths-changed.sh`; syntax in its header), and on every dev
push. The `full-ci` label or `[full-ci]` makes `heavy_gate` answer `force:` and
write `CI_FULL_CI` to `$BASH_ENV`, so the path gate runs the job too.

A push to `staging` or `main` runs the light jobs only: `heavy_gate` halts the heavy
suites there (rust-tests, rust-client-tests, the integration suites, browser-live). Those
branches carry their universe's seal in `seeds/default-universe.txt`, the suites test the
development universe, and the same code passed them on dev. `[full-ci]` in the head
commit's message still runs them there. The nightly is a separate workflow that runs against
dev. Of these suites it runs only the timing sets (`integration-tests-sfu-e2e` with `set: timing`,
and `rust-tests-timing`), so it does not replace the skipped suites on staging or main.

The jobs that end with the `dev_red_report` command (parameter `workflow`).
On dev, a red run opens the GitHub issue `dev red: <job>`, or comments on it when
it is open, with the first-parent commits since the job's last green run (from
CircleCI's v1.1 API, read without a token). A green run comments "Green again"
and closes it, but only when its commit contains every commit the issue names as
"Red at" (`git merge-base --is-ancestor`): dev pushes overlap, and an older green
leaves a newer red open. Two red runs at the same moment can open two issues.
Other branches report nothing (`.circleci/scripts/dev-red.sh`).
The token is the project environment variable `DEV_RED_GITHUB_TOKEN` (Issues:
read and write on coasys/ad4m), not a context: a job that names a context does
not start on a fork PR. Without it the step prints the issue text and passes.
The CI step "Test paths-changed.sh, dev-red.sh and fail-fast.sh" runs the three scripts' tests;
the first also checks that every skip-list entry matches a tracked file and none
matches a file that `tests/js/tests/sfu-e2e.test.ts` imports.

## Runner hosts: disk and agent failures

- Every job starts with `fix_workdir`, which first runs `free_disk` (before checkout: a
  full disk makes checkout and the `.git` repair fail with `HEAD.lock` errors). It logs `df -h`
  and fails at once with `free_disk: ERROR: only N GB free` when the workdir's or the home
  disk is below `CI_MIN_FREE_GB` (15; a job can set its own). Below the limit it first removes
  only what this CI made: stale `~/.cache/ad4m-ci/*/artifacts`, `*/unpacked` and
  `*/tmp` (not when a running executor names it or it changed in the last 60 min),
  then this runner's own `target/`. `scripts/ci-free-disk.test.sh` tests it. The runner's
  owner must still clear the rest of a full disk (other services' data, logs, other runners'
  work folders) and should run a scheduled prune with a size limit per cache, and an alert.
- `Checkout code` can fail with `circleci-agent: text file busy`: the runner agent updates
  itself while another job on the host starts the binary. `checkout` is a CircleCI built-in
  and cannot be retried in the config. Re-run the job from failed. The runner's owner fixes
  it: one agent install directory per runner instance, or the agent version pinned and
  updated while the runners are idle.
- In the PR pipeline only `browser-live` and `integration-tests-local-universe` have a serial
  group (one group, `local-universe`, for both), so two pipelines can run any other job on one
  host at once (two PRs, or a PR and a dev push). Suites that bind fixed ports clash then; the
  nightly jobs have serial groups for this reason. Both start the local universe's gateway on the
  seed's fixed `127.0.0.1:8787`; `browser-live` also clears and removes the shared
  `~/.cache/coasys-browser` and serves its page on the fixed port 4177.
- `integration-tests-agent-harness` needs Docker. No workflow runs it now, because no
  runner host has Docker; to run it again, put it back in `nightly-llm-e2e`. A resource class does not provide Docker:
  every `coasys/marvin` host that can take the job must have Docker Engine, and each
  runner user must reach the daemon without `sudo` (the `docker` group; restart the
  runner service after the change, so the agent gets the group). The job's first step,
  `Check Docker`, fails and names the host and user when this is not so.

## PR pipeline (`build-and-test`)

- A new push to a branch cancels the branch's older pipelines: the CircleCI project
  setting "Auto-cancel redundant workflows" is on. It does not apply to dev, the
  default branch, so every dev commit runs to the end.
- Fail fast on a PR branch: every job of `build-and-test` ends with the `fail_fast`
  command, an `on_fail` step. When the job fails, it cancels the other queued and
  running jobs of its workflow (`.circleci/scripts/fail-fast.sh`); jobs that wait on a
  cancelled job never start. The failed job is not cancelled, so its check stays
  "failed" and names the cause; the others show "canceled". A job that already has a
  failed step (from the v1.1 job API) is not cancelled either, so two jobs that fail
  at the same moment both keep their "failed" check. Nor is a job whose steps cannot
  be read (an HTTP error, bad JSON, no steps): it may have failed. dev, staging, main, tags
  and the nightly run every job to its end (dev red issues, publishes, nightly
  numbers). The token is the project environment variable `CIRCLECI_API_TOKEN` (a
  CircleCI API token that can cancel jobs in the project), not a context, for the
  same reason as `DEV_RED_GITHUB_TOKEN`. Without it the step cancels nothing and
  passes. A new job of `build-and-test` ends with `fail_fast` too: an `on_fail`
  step sees only the steps before it.
- "Build bootstrap languages" fails after 15 min without output. A normal run takes
  about 2 min, and its WASM cargo builds can wait up to 10 min, silent, on the host's
  shared `~/.cargo` package-cache lock.
- `publish-executor` (light pool, after `build`) publishes the stashed executor at
  `https://executor.ad4m.dev/<commit>/manifest.json`, and beside it `identity-store` and the
  test `holder` (`identity-store.manifest.json`, `holder.manifest.json`). No job requires it.
- `clippy` starts with the pipeline, beside `build`, and only lints
  (`cargo clippy --all --exclude ad4m-launcher`). It does not restore `build`'s
  artifacts. The Deno snapshot comes from the host-wide cache; a miss writes
  compile-only stubs and no stamp (`.circleci/scripts/clippy-snapshot.sh`).
  `dapp/dist` is created only when it is absent. The release tests that used
  to run in this job are `rust-crate-tests`.
- `rust-crate-tests` (after `build`, beside `rust-tests`) runs the release
  tests of the cli, the identity crates and ad4m-literal, and the wasm32
  checks. ad4m-ldk is its own workspace and runs on the test profile
  (`cd ad4m-ldk/rust && cargo test`), not `--release`. The job restores the
  non-test release units `build` saved (`.circleci/scripts/release-units.sh`),
  including the registry crates those rlibs link and the host-profile crates
  their build scripts and proc-macros link, and links them. Restore extracts
  into `release-units/`, not `target/`, and does not rewrite the build
  workdir's path in those files: Cargo hashes it. Each cargo command runs
  under `.circleci/scripts/with-release-root.sh`, which bind-mounts this
  workdir onto that path, and `release-units/target` onto the recorded
  `target`, in a private mount namespace. This runner's `target/` is
  unchanged. The heavy pool's workdirs are `ci-workdir` and `ci-workdir-2`
  through `ci-workdir-6`.
  The wrapper saves the caller's environment and sources it after `sudo`,
  because `sudo`'s `secure_path` drops `~/.cargo/bin`. Bash sources
  `$BASH_ENV` before that save. `setup_env` writes the cargo `PATH` there.
  `cargo test -p ad4m` is a separate invocation from the identity-client
  tests, so identity-core stays on the `build` feature the executor was
  compiled with. `build` records `target/release/.release-units-since` before
  it compiles, and `target/release/.release-units-keep`, the artifact hashes
  Cargo reported for that build, including a unit it reused. `save` archives
  those slots and any slot newer than the marker, then the deps those units
  link, including a dep this build reused. ad4m-ldk is `cdylib` and `rlib`,
  so its library filenames have no hash. A reused unit of that kind is older
  than the marker and is not in the keep file. `save` still packs
  `deps/libad4m_ldk.rlib` and `.so` with the fingerprint the executor's unit
  names. Without them Cargo misses the output and rebuilds the executor.
  A slot this build did not compile and Cargo did not report is not archived,
  so a test whose feature set the build did not compile builds that unit from
  this checkout. The identity-client test passes
  `ad4m-identity-client/ws,test-vault,store` and `ad4m-client/vendored`.
  `build` records that list twice: `cargo build` for the identity-store
  binary and the holder example, then `cargo test --no-run` for the same
  package. The test links dev-dependencies, and that feature unification is
  a different registry hash from `cargo build`. The `--no-run` compile can
  overwrite `deps/libad4m_ldk.rlib`. `shelter` / `unshelter` put the
  executor's copy back and drop the ldk fingerprint that compile added, so
  the cli test links the rlib the executor unit names and the identity-client
  test rebuilds ldk instead of trusting the other graph's output.
  `restore` still gives the archived files
  one mtime, after the test checkout, so the units this build did produce
  stay fresh. It is not part of `rust-tests`: nextest
  compiles rust-executor only as a cfg(test) harness, which these tests do
  not link, and that job is already the long one. `draft_gate`, so a PR
  whose base is not dev still runs them.
- `browser-live` (light pool, after `build`, `heavy_gate`) runs `scripts/browser-live.sh`: does the
  Coasys browser (coasys/coasys-browser at the commit of `browser.ref`, cloned by
  `scripts/build-browser.sh` into `~/.cache/coasys-browser/<commit>`, outside this checkout) still
  work with this checkout? It (1) builds the browser's web app against this checkout's packages
  (`scripts/build-browser.sh web`, development universe), (2) type-checks the page against this
  checkout's `@coasys/ad4m` and `@coasys/connect` (`tsc --noEmit`; the rest of the browser's own
  `checks.yml` (units, `cargo test`, `check.mjs`, `check-harm.mjs`) does not depend on ad4m and
  runs in the browser's CI), (3) builds the link server (`link-server/dist`; `build` stashes it for other jobs, this
  job does not restore it) and starts the world of `scripts/browser-live-world.mjs`: the local
  universe of the `.ci/identity-services` checkout without the hosting index (`startUniverse` of
  `scripts/local-universe/stack.mjs`) and two executors of this checkout
  (`target/release/ad4m-executor` and `identity-store`, restored by `restore_binaries`) in it, each
  made by `executorWithIdentity` of that module, as the sync phase of
  `integration-tests-local-universe` makes its two: its own `ad4m-custody` (built by the job's
  `build_custody`) and a vouched identity made through the email check, since the link server and
  the gateway take only an identity with a pass of the universe's store. A space `Live` is shared
  over the link server with the seed's server link language (the browser's `scripts/ad4m-world.mjs`
  starts one executor only). (4) It opens the page headless against the first executor
  (`scripts/browser-smoke.mjs`, through the `#ad4m=<url>&token=<token>` link of the browser's
  `web/src/ad4m/door.ts`, with the browser's `scripts/lib.mjs`). With a read token it passes when
  the page settles, its connection to the executor carries frames both ways, the executor answers
  with a result and the page logs no console error. With a token that may write it makes a record
  in `Live` the way the browser's `check-write.mjs` does, and it passes when the executor has the
  record, the page shows it again after a reload, and the second executor (which joined `Live`
  by its neighbourhood URL) has it too (the write reached it over the link server). Ports: the
  page's 4177 and the gateway's 8787; the other services and the executors take free ports. The smoke test launches `CHROME`, else a system Chrome, else the
  Chromium of the browser's own Playwright, which `browser-live.sh` installs (the job installs its
  system libraries first). The runner needs Rust with `wasm32-unknown-unknown`.
- `rust-tests` runs rust-executor's tests under cargo-nextest (`.config/nextest.toml`,
  profile `ci`), one process per test. It leaves out the timing tests on
  `.config/timing-tests.txt`, which run only in the nightly `rust-tests-timing`.
  nextest runs no doc-tests; the crate's doc-tests are all `ignore`, so a runnable one
  needs a CI step of its own.
- The timed parts of tests run only in the nightly, with their production values. A
  part is timed when it holds a fixed wall-clock period past a time bound, or
  asserts on elapsed time, a ratio or a rate over a fixed window. A wait for a state
  under a timeout is not. The functional checks of a timed test stay on PRs, in a
  test of their own or in the same scenario without its holds. There is one list per
  runner:
  - Rust: `.config/timing-tests.txt`. `scripts/timing-tests.sh` turns it into
    nextest's `-E` filter. `rust-tests` runs
    `not (<filter>)` and the nightly `<filter>`, so every test runs in one of the two;
    a stale name selects nothing, and a renamed test runs in `rust-tests`.
  - sfu-e2e: two lists in `tests/js/helpers/sfu/e2e/sets.ts`, chosen with
    `SFU_E2E_SET=pr|timing|all` (unset: `all`). `TIMED_SCENARIOS` are timed
    throughout; `HOLD_SCENARIOS` are timed only in their holds (`call.holds`). The
    `pr` set runs every scenario not in `TIMED_SCENARIOS`, and a hold there checks its
    condition once and logs the skip; the `timing` set runs both lists in full.
    `integration-tests-sfu-e2e` runs its `set` parameter (default `pr`). The suite
    refuses an id that names no scenario or is in both lists, and fails a hold in the
    `pr` set of a scenario on neither list.
  - To move a test, add it to its list; to bring one back, remove it.

### Release artefacts

CircleCI does not build them; GitHub workflows do. `release.yml` (push to `main`: a draft
release; push to `staging`: a published prerelease) calls
`.github/workflows/build-apps.yml`, which builds:

- the headless executor and the CLI client for Linux x86_64 and macOS arm64, each started
  with `--version`;
- the Coasys app: the Coasys browser (coasys/coasys-browser) at the commit that `browser.ref`
  pins, built against that same ad4m commit by `scripts/build-browser.sh <target>`, which runs
  the browser's `scripts/release.sh`: AppImage, signed and notarised dmg, and
  the Coasys web app's deploy to Netlify (`--prod` to the site of the universe: `main`
  or `staging`). A push to `dev` deploys the web app too (`web.yml`).

There is no phone app: the browser has no phone build yet.
The secrets `ANDROID_KEYSTORE_BASE64`, `ANDROID_KEYSTORE_PASSWORD`, `ANDROID_KEY_ALIAS` and
`ANDROID_KEY_PASSWORD` stay in GitHub, unused, and no job asks for them.

Every build holds the identity store (`identityStore`: URL and keys) of the
default universe's seed (`seeds/<universe>.json`; `seeds/default-universe.txt` names it; every
seed is compiled into every executor, each with bootstrap languages of its own: the languages are
built and published per universe by `.github/workflows/bootstrap-publish.yml` (a push to `dev`, and the first job of `release.yml`, which releases nothing when it has to bring in a new seed), in the GitHub
environments `bootstrap-publish-development`, `-staging` and `-production`, each with the secrets `AD4M_BOOTSTRAP_AGENT_JSON`, `AD4M_BOOTSTRAP_PASSPHRASE` and `BOOTSTRAP_GATEWAY_TOKEN`). Each job belongs to one
universe: the committed default is development's (a build nobody sealed), a staging release
(`release.yml` on `staging`) first runs `.github/actions/seal-universe`, which writes `staging`
into `seeds/default-universe.txt`, and a production release (`release.yml` on `main`) writes `production`
and the production store into `seeds/production.json`
from the repository variables `PRODUCTION_IDENTITY_STORE_URL` and
`PRODUCTION_IDENTITY_STORE_KEYS`, and fails the job, naming them, when either is unset. The
executor jobs run `scripts/universe-seed.cjs check` on the built binary. `build-browser.sh` runs
`scripts/check-browser-build.sh` on every build: it fails when the packaged executor does not hold
the universe's sealed seed, when the web build names no identity site of the universe (or names
that of another), and when the app has not the universe's application id and name.

The docs site (`docs-src`, output `docs-src/out`, never committed) is built by the same
workflow with `.github/actions/build-docs` and attached to the release as
`ad4m-docs-<version>.tar.gz`. `release.yml` deploys it to GitHub Pages (docs.ad4m.dev) on `main`
and with the Netlify CLI to docs-staging.ad4m.dev on `staging`. `docs.yml`
builds it on a PR that touches it, and uploads nothing; a manual run of `docs.yml` deploys it
to GitHub Pages without a release. A repository admin sets up once:

- the Pages source "GitHub Actions" (Settings, Pages), with the `github-pages` environment
  allowing `main` and the branch that runs `docs.yml` by hand. With the source on a branch
  folder, the deploy fails and the site has no `docs/` to serve. Until the next push to `main`
  deploys, run `docs.yml` by hand once after the switch;
- one Netlify site of the Coasys app per universe: production's id as the
  secret `NETLIFY_SITE_ID`, staging's as `NETLIFY_STAGING_SITE_ID`, dev's (`coasys-app-dev`) as
  `NETLIFY_DEV_SITE_ID`. `web.yml` holds the web steps in two jobs. The job `build` runs the
  repository's code and holds no secret. The job `deploy` runs no repository code: it downloads
  the build and deploys it to its universe's site with `--prod`, using `NETLIFY_AUTH_TOKEN`.
  `build-apps.yml` calls `web.yml` for a release. A push to `dev` runs `web.yml` by itself and
  deploys the development universe to the dev site; dev runs have no concurrency group, so
  none cancels or replaces another, and a run deploys only when its commit is still the head of `dev` (a re-run of an older push does not). Every build uses the browser commit that `browser.ref` pins, not the browser's `main`
  head, so a browser change shows on dev.coasys.app only after a re-pin. Each site carries its universe's custom domain (staging:
  staging.coasys.app, dev: dev.coasys.app) and a DNS-only `CNAME` record to it
  (`dev` to `coasys-app-dev.netlify.app`);
- a Netlify site for staging, its id as the secret `NETLIFY_DOCS_STAGING_SITE_ID`
  (`NETLIFY_AUTH_TOKEN` is the one the Coasys web app uses), the custom domain docs-staging.ad4m.dev on
  that site, and a DNS `CNAME` record for docs-staging.ad4m.dev to it.

Every release file gets its `.sha256` line from `scripts/release-checksum.sh`. A job whose
signing or deploy secret is not set fails and names it (`.github/actions/require-secrets`). `build-browser.yml` runs the same builds
unsigned, uploading nothing, on a PR that touches `browser.ref` or how it is built. `bump-browser.yml`
keeps one PR moving the browser pin (`browser.ref`) to the head of coasys-browser's `main`. `services.yml` runs on a push to `staging` or `main`: it tests and pushes the `identity-store`
and `link-server` images as `:<commit sha>`, then deploys their digests over SSH with a per-environment
deploy key (`staging` branch to staging, `main` branch to production, after its reviewers approve;
`deploy/services/README.md`). A pull request runs the tests and image builds only.
`gateway.yml` runs on a push to `staging` or `main` that touches the bootstrap store gateway or identity-wasm: it tests the gateway and runs `wrangler deploy` for the branch's universe (`bootstrap-store-gateway/README.md`, "Deploy").
`relay.yml` runs on a push to `staging` or `main` that touches the relay login, identity-wasm or the relay's config: it deploys the universe's coturn over SSH (with its shared secret on stdin), checks TLS and a login on it, then tests the relay login and runs `wrangler deploy` with the same secret (`relay-login/README.md`, "Deploy").
The `deploy-scripts` job runs `scripts/release-checksum.test.sh`, `deploy/services/test/ssh-command.test.sh`,
`deploy/services/test/http-ok.test.sh` and `deploy/services/test/coturn-config.test.sh`,
and shellchecks `deploy/services/`; it does not run
`deploy/services/test/deploy.test.sh`, which builds both images and needs Docker, nor
`deploy/services/test/coturn.test.sh`, which runs coturn on the host's ports 3478/udp and 28580-28599
(run them by hand when `deploy/services/` changes).

## Nightly (`nightly-llm-e2e` workflow)

A pipeline with `run-nightly-llm: true` runs only this workflow, on `coasys/marvin`.
The GitHub workflow `.github/workflows/nightly-trigger.yml` starts it every night at
03:06 UTC (CircleCI's pipeline-run API, `dev`). It needs the secret `CIRCLECI_API_TOKEN` and the
variable `CIRCLECI_PIPELINE_DEFINITION_ID` (the same two as `heavy-suites.yml`); without one the run fails and names it. CircleCI's
Project Triggers are not in the repository and not in the API: they stopped firing on
29 Nov 2026 with no sign. A second trigger on a night is harmless (serial groups, and the
skip-if-already-passed checks). Delete any trigger that sets `run-dev-2-hourly`: CircleCI
refuses a pipeline with a parameter that no longer exists.
Each job has its own serial group. The jobs: `llm-e2e`,
`integration-tests-sfu`, `integration-tests-sfu-browsers` (see below),
`integration-tests-sfu-turn` (coturn in Docker and the relay-login service's relay logins: `sfu-turn.test.ts`, which also runs the wind tunnel's W5 and F3; the runner needs Docker),
`integration-tests-sfu-capacity` (executor CPU for 3, 8 and 16 participants,
recorded in the perf history),
`agent-scale`
(see "Agent-scale wind tunnel" in `tests/js/AGENTS.md`), `link-scale` (see "Link-scale
wind tunnel" there; it builds its own binaries), `unyt-billing` (see "Unyt billing
end to end" below), and the two timing jobs
(see "PR pipeline" above): `rust-tests-timing` and
`integration-tests-sfu-e2e-timing` (`integration-tests-sfu-e2e` with `set: timing`).
Both build their own binaries. A red run of either opens or comments the GitHub issue
`dev red: <job>` (`dev_red_report` with `workflow: nightly-llm-e2e`, so "last green"
is the job's last green nightly run).

`llm-e2e` runs the ignored Rust interpretation suites and the JS suites gated
by `LLM_E2E=1`. It does not start a model server. It prompts staging's
llama-server at `http://127.0.0.1:12460/v1` (alias `qwen3.8-27b-ud-q4_k_m`,
kind `LLAMA_SERVER`, context budget 57344 under the server's 65536-token
slot) and embeds with Ollama's `nomic-embed-text` on `:11434`. A preflight
checks `/health` and that `/v1/models` lists the alias, and fails the job
when the unit is down. Requests share that one slot with staging's own AI
processing. Before the JS model suites, the job runs `prepare-test-local`: those suites mint
key tenants (`TenantFactory`), which read the agent language that step publishes
(`scripts/centralized-agent-language-hash`). Without it the job reads a hash that an earlier
job left on the runner, and the host answers `store-unreachable`.

To run the workflow by hand on a branch (the definition id is in
Project Settings → Pipelines):

```bash
curl -X POST https://circleci.com/api/v2/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/pipeline/run \
  -H "Circle-Token: $CIRCLECI_TOKEN" -H 'content-type: application/json' \
  -d '{"definition_id": "<definition id>",
       "config": {"branch": "<branch>"}, "checkout": {"branch": "<branch>"},
       "parameters": {"run-nightly-llm": true}}'
```

This runs all the nightly jobs.

### Unyt billing end to end

`unyt-billing` (`tests/js/tests/unyt-billing.test.ts`, `pnpm run test-unyt-billing`) runs the
hosting-and-HoloFuel path on a private network, with no model and no GPU: a
`kitsune2-bootstrap-srv` from `$PATH`, a stub of the joining service's `/now`, a signer made by
`ad4m unyt testnet-signer`, and two executors (host and payer) on the bundled alliance DNA
(`ad4m unyt testnet-provision` signs each provision). The host is the progenitor:
`runtime.unytInitializeNetwork` writes the global definition and the HF unit. It then checks
the free path, the 403 "Insufficient compute credits" of a paid host, the payment errors, and
a payment: `hosting.requestPayment` (proposal), `runtime.unytIncomingProposals` and
`runtime.unytCommit` on the payer, the host's settlement within its 30 s poll, one credit
only. It runs the `ad4m` CLI from `target/release` (`AD4M_PATH` overrides) and starts
`ad4m-executor` through `startExecutor` (`EXECUTOR_PATH` overrides); to test another build, set both. It mints key tenants, so
the job runs `prepare-test-local` first, for the same reason as `llm-e2e`. The executor logs are in
`tests/js/tst-tmp/unyt-billing/`; the job stores them. The mechanics of the payment are in
`mental-models/agents/executor/services/billing-and-hosting.md`.

### Nightly suites before a merge

A PR that changes code in the left column runs the jobs on its row before the
merge (rule in the root `AGENTS.md`). Run them locally, or run the whole
workflow on the branch with the request above. `tests/js` commands run with
`LOCAL_MODE=true` after the preparation the command names: `prepare-test`
(Holochain) or `prepare-test-local` (local languages). Compare the perf numbers
with the last lines of `nightly/<job>.jsonl` in the history repository
(`scripts/perf/AGENTS.md`).

| Code the PR changes | Nightly jobs | Local commands |
|---|---|---|
| The SFU and the call layer: `rust-executor/src/sfu/`, `rust-executor/src/api/sfu_ws.rs`, `Session`, `MeshManager` and `SfuManager` in `core/src/neighbourhood/`, `tests/js/helpers/sfu/` | `integration-tests-sfu`, `integration-tests-sfu-browsers`, `integration-tests-sfu-turn`, `integration-tests-sfu-capacity`, `integration-tests-sfu-e2e-timing` | in `tests/js`: `pnpm run prepare-test`, then `pnpm run test-sfu` (T21 needs Holochain); `pnpm run prepare-test-local`, then `SFU_BROWSERS_REQUIRED=1 pnpm run test-sfu-browsers`, `pnpm run test-sfu-turn` (Docker), `SFU_BROWSERS_REQUIRED=1 pnpm run test-sfu-capacity` and `SFU_E2E_SET=timing pnpm run test-sfu-e2e` |
| Agents, users, identity and link verdicts, perspective storage, executor start and stop: `rust-executor/src/{agent,identity,perspectives,db}`, `rust-executor/src/db.rs` | `agent-scale` | in `tests/js`: `pnpm run prepare-test-local`, then `pnpm run test:agent-scale` |
| The server link language and the link server: `bootstrap-languages/server-link-language/`, `link-server/` | `link-scale` | in `link-server/`: `pnpm run bench`; then in `tests/js`: `pnpm run prepare-test-local`, `pnpm run test:link-scale` |
| The AI service and prompts: `rust-executor/src/ai_service/` | `llm-e2e` | the job's commands (needs a model server) |
| MCP: `rust-executor/src/mcp/`, `tests/agent-harness/` | `integration-tests-agent-harness` (in no workflow now) | the job's commands (needs Docker) |
| Hosting and Unyt billing: `rust-executor/src/{unyt_service,unyt_join,unyt_testnet}.rs`, the Unyt methods of `rust-executor/src/api/runtime_ws.rs`, `rust-executor/src/api/hosting_ws.rs`, `check_credits` in `api/perspectives_ws.rs`, `tests/js/tests/unyt-billing.test.ts` | `unyt-billing` | in `tests/js`: `pnpm run prepare-test-local`, then `pnpm run test-unyt-billing` (needs `kitsune2-bootstrap-srv`; to test another build, set both `AD4M_PATH` to its `ad4m` binary and `EXECUTOR_PATH` to its `ad4m-executor` binary) |
| A test in `.config/timing-tests.txt` | `rust-tests-timing` | the job's `cargo nextest` filter |

Two cases the table does not catch by path:

- A PR that renames or removes an SDK or RPC method searches `tests/js` and `scripts/`
  for its callers, nightly suites included, and runs the jobs that call it.
- A PR that changes a hot path (executor start, the WebSocket RPC layer, the SDK
  client) runs `agent-scale` too: its numbers move with them.


## K2 bootstrap server in CI (`install-hc-toolchain`)

`scripts/install-hc-toolchain.sh` installs `hc` and `kitsune2-bootstrap-srv` per
workspace, at the versions `Cargo.lock` pins. `tests/js/utils/utils.ts` starts
`kitsune2-bootstrap-srv` from `$PATH`. A host copy at another kitsune2 version
drifts on the wire protocol, so the script installs its own under `.hc-toolchain/bin`.
Test it with `scripts/install-hc-toolchain.test.sh`.

## CI looks stuck

Before you blame the disk, check these in order:

1. The runner units. A paused unit looks like a hang.
2. Unclaimed tasks per resource class:
   `runner.circleci.com/api/v3/runner/tasks?resource-class=...`.
3. Duplicate workflows. Cancel them. A new push cancels a branch's older
   pipelines, but not on dev, and each branch, including a temp gate branch,
   starts a full pipeline. CircleCI has no per-PR priority.

## Self-hosted runner failure signatures

- `checkout: branch already used by worktree`: a worktree under a runner's
  `ci-workdir*` pins its branch. Remove that worktree.
- `unresolved deltas` or `invalid index-pack` on checkout: the runner's
  `ci-workdir` clone lost its `blob:none` partial-clone config. Restore it.
- `tmpfile.exists()` panic in the v8 `build.rs`: `~/.cargo/.rusty_v8` is missing
  the lib `.a.gz` or the `src_binding` `.rs`. Put both there.
- `kitsune2-bootstrap-srv already exists in destination`: the runner's
  `.hc-toolchain` cargo records are out of sync. Reinstall with
  `cargo install --force`.
- `waiting for file lock on package cache`: low-priority builds on the same
  host hold the shared cargo lock. Wait for them or stop them.
