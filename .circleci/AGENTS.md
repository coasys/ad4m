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

## Resource classes

The anchor `host_class` under `references` in `config.yml` is `coasys/marvin-host`.
A job that must run on marvin sets `resource_class: *host_class`.

| Class | Runners | Jobs |
|---|---|---|
| `coasys/marvin` | marvin and miguel | `rust-tests-timing`, `integration-tests-sfu`, `agent-scale`, `link-scale` |
| `coasys/marvin-host` | marvin only | `build`, `clippy`, `rust-tests`, `rust-crate-tests`, `rust-client-tests`, `integration-tests-sfu-e2e`, `integration-tests-sfu-browsers`, `integration-tests-sfu-capacity`, `llm-e2e`, `integration-tests-agent-harness`, `coasys-spaces`, `feed-scale` |
| `coasys/marvin-light` | marvin only | the other jobs: the integration suites, `integration-tests-cli`, `publish-executor`, `fmt`, `js-unit-tests`, `plugin-ad4m-tests`, `deploy-scripts` |

`coasys/marvin-host` stays on marvin because those jobs share one disk with `build`, or they need something only that machine has. `build` writes the stash under `CI_ARTIFACT_DIR`: the binaries, `compile-inputs.tar` and `integration-inputs.tar`. `clippy` and `rust-tests` restore `compile-inputs.tar`. `rust-crate-tests` restores `compile-inputs.tar` and `release-units.tar`. `rust-client-tests` and the PR run of `integration-tests-sfu-e2e` restore the binaries (the e2e job also restores `integration-inputs.tar`). The nightly `integration-tests-sfu-e2e-timing` run builds its own binaries; it is the same job, so it uses the same class. The light-pool jobs that call `restore_binaries` or `restore_integration_inputs`, and `publish-executor`, read that same directory, so `coasys/marvin-light` stays on marvin too. `fmt`, `js-unit-tests`, `plugin-ad4m-tests` and `deploy-scripts` do not restore the stash; they stay on that class. A stash is a directory on one host. Setting `CI_ARTIFACT_DIR` on another machine does not show them `build`'s files.

Rule: every job that restores from `CI_ARTIFACT_DIR` (the binaries, `compile-inputs.tar`, `release-units.tar`, `integration-inputs.tar`) sets `resource_class: *host_class` or runs in the light pool, which is marvin only. A job on the shared `coasys/marvin` class never restores a stash. A new restoring job sets `resource_class: *host_class` and is added to the `coasys/marvin-host` row of the table above in the same change. `rust-crate-tests` (#2122) is on that row.

The rest of `coasys/marvin-host` needs this machine. `integration-tests-agent-harness` needs Docker. `integration-tests-sfu-browsers`, `integration-tests-sfu-capacity`, `coasys-spaces` and `feed-scale` install browser libraries with `sudo` and read Playwright's browsers from `/home/marvin/.cache/ms-playwright-debian13`. `feed-scale` stores its artifacts under `/home/marvin/.cache/ad4m-ci/feed-scale/artifacts`. `llm-e2e` and `coasys-spaces` prompt staging's llama-server on `127.0.0.1:12460`. `llm-e2e` embeds with Ollama on `:11434`. `coasys-spaces` and `feed-scale` use the executor `publish-executor` wrote under `EXECUTOR_PUBLISH_DIR` (default `/mnt/hdd/executor-artifacts`) when that file is there, and build one when it is not (`scripts/coasys-spaces.sh`).

`coasys/marvin` is the shared class. Those four jobs build their own binaries (`build_adam`, or `setup_integration_test_environment` with `build_binaries`). They do not restore a stash, call Docker, or use a `/home/marvin` path or a staging service. `integration-tests-sfu`'s f4 scenario calls `sudo -n iptables` and skips when passwordless sudo is missing, so that scenario does not run on miguel. Ports: `rust-tests-timing` binds none (its slow-RPC test uses in-memory channels). `integration-tests-sfu`, `agent-scale` and `link-scale` take ports from the OS (`getFreePorts`; the link server and the throttle proxy listen on port 0). Each of the four has its own serial group in `nightly-llm-e2e`, so two instances of one job do not run at once. Two different jobs can. They do not share a fixed port.

`CI_ARTIFACT_DIR` (that spelling, no extra S) is the stash and the host-wide Deno snapshot cache. Unset, it is `/var/lib/ci-artifacts`. Every stash and restore in `config.yml`, and the executor build in `scripts/coasys-spaces.sh`, uses `${CI_ARTIFACT_DIR:-/var/lib/ci-artifacts}`. `rust-executor/scripts/build-deno-snapshot.sh` writes `$CI_ARTIFACT_DIR/deno-snapshot/` when the variable is set, and a cache it cannot write does not fail the build. `.circleci/scripts/should-run-heavy.sh` caches under `$CI_ARTIFACT_DIR/heavy-gate` and skips the cache when that directory is not writable. miguel's runners set `CI_ARTIFACT_DIR=$HOME/ci-artifacts`, because they cannot write `/var/lib/ci-artifacts`.

## Runner hosts: disk and agent failures

- Every job starts with `fix_workdir`, which first runs `free_disk` (before checkout: a
  full disk makes checkout and the `.git` repair fail with `HEAD.lock` errors). It logs `df -h`
  and fails at once with `free_disk: ERROR: only N GB free` when the workdir's or the home
  disk is below `CI_MIN_FREE_GB` (15; `feed-scale` sets 40). Below the limit it first removes
  only what this CI made: stale `~/.cache/ad4m-ci/*/artifacts`, `*/unpacked` and
  `feed-scale/tmp` (not when a running executor names it or it changed in the last 60 min),
  then this runner's own `target/`. `scripts/ci-free-disk.test.sh` tests it. The runner's
  owner must still clear the rest of a full disk (other services' data, logs, other runners'
  work folders) and should run a scheduled prune with a size limit per cache, and an alert.
- `Checkout code` can fail with `circleci-agent: text file busy`: the runner agent updates
  itself while another job on the host starts the binary. `checkout` is a CircleCI built-in
  and cannot be retried in the config. Re-run the job from failed. The runner's owner fixes
  it: one agent install directory per runner instance, or the agent version pinned and
  updated while the runners are idle.
- The PR pipeline has no serial groups, so two pipelines can run the same job on one host
  at once (two PRs, or a PR and a dev push). Suites that bind fixed ports clash then; the
  nightly jobs have serial groups for this reason.
- `integration-tests-agent-harness` needs Docker. No workflow runs it now, because no
  runner host has Docker; to run it again, put it back in `nightly-llm-e2e`. A resource class does not provide Docker:
  the `coasys/marvin-host` runners that take the job must have Docker Engine, and each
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
  link, including a dep this build reused. A slot this build did not compile
  and Cargo did not report is not archived, so a test whose feature set the
  build did not compile builds that unit from this checkout. `restore`
  still gives the archived files one mtime, after the test checkout, so the
  units this build did produce stay fresh. It is not part of `rust-tests`: nextest
  compiles rust-executor only as a cfg(test) harness, which these tests do
  not link, and that job is already the long one. `draft_gate`, so a PR
  whose base is not dev still runs them.
- `we-live` (light pool, after `build`, `heavy_gate`) runs WE's live tests against this
  checkout's executor (`pnpm verify:ad4m`, `scripts/build-we.sh verify`) from the WE commit of
  `we.ref` (cloned by the script), with the restored `identity-store` and test holder as
  `AD4M_TARGET_DIR` (the tests sign in as a tenant); WE runs the same tests in its own CI against its ad4m pin. Not a required check: the suite lists cases AD4M
  is known to fail.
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
- the Coasys app: the WE commit that `we.ref` pins, built with WE's Coasys seed
  (`seeds/coasys.seed.json`) against that same ad4m commit (`scripts/build-we.sh`; WE's own
  ad4m pin is ignored): AppImage, signed and notarised dmg, signed APK, and
  the Coasys web app's deploy to Netlify (`--prod` to the site of the universe: `main`
  or `staging`). A push to `dev` deploys the web app too (`web.yml`). WE's own releases and deploys (its default seed, its Netlify site `coasys-we`,
  `@we/agent-tools`) stay in coasys/we and are not built here.

The APK is built with the identity store (`identityStore`: URL and keys) of the
default universe's seed (`seeds/<universe>.json`; `seeds/default-universe.txt` names it; every
seed is compiled into every executor, each with bootstrap languages of its own: the languages are
built and published per universe by `.github/workflows/bootstrap-publish.yml` (a push to `dev`, and the first job of `release.yml`, which releases nothing when it has to bring in a new seed), in the GitHub
environments `bootstrap-publish-development`, `-staging` and `-production`). Each job belongs to one
universe: the committed default is development's (a build nobody sealed), a staging release
(`release.yml` on `staging`) first runs `.github/actions/seal-universe`, which writes `staging`
into `seeds/default-universe.txt`, and a production release (`release.yml` on `main`) writes `production`
and the production store into `seeds/production.json`
from the repository variables `PRODUCTION_IDENTITY_STORE_URL` and
`PRODUCTION_IDENTITY_STORE_KEYS`, and fails the job, naming them, when either is unset. The
executor jobs run `scripts/universe-seed.cjs check` on the built binary. `build-we.sh` fails on an
empty store, and when the built app does not hold it.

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
- one Netlify site of the Coasys app per universe (not WE's `coasys-we`): production's id as the
  secret `NETLIFY_SITE_ID`, staging's as `NETLIFY_STAGING_SITE_ID`, dev's (`coasys-app-dev`) as
  `NETLIFY_DEV_SITE_ID`. `web.yml` holds the web steps in two jobs. The job `build` runs the
  repository's code and holds no secret. The job `deploy` runs no repository code: it downloads
  the build and deploys it to its universe's site with `--prod`, using `NETLIFY_AUTH_TOKEN`.
  `build-apps.yml` calls `web.yml` for a release. A push to `dev` runs `web.yml` by itself and
  deploys the development universe to the dev site; dev runs have no concurrency group, so
  none cancels or replaces another, and a run deploys only when its commit is still the head of `dev` (a re-run of an older push does not). Every build uses the WE commit that `we.ref` pins, not WE's `dev`
  head, so a WE change shows on dev.coasys.app only after a re-pin. Each site carries its universe's custom domain (staging:
  staging.coasys.app, dev: dev.coasys.app) and a DNS-only `CNAME` record to it
  (`dev` to `coasys-app-dev.netlify.app`);
- a Netlify site for staging, its id as the secret `NETLIFY_DOCS_STAGING_SITE_ID`
  (`NETLIFY_AUTH_TOKEN` is the one the Coasys web app uses), the custom domain docs-staging.ad4m.dev on
  that site, and a DNS `CNAME` record for docs-staging.ad4m.dev to it.

Every release file gets its `.sha256` line from `scripts/release-checksum.sh`. A job whose
signing or deploy secret is not set fails and names it (`.github/actions/require-secrets`). `build-we.yml` runs the same builds
unsigned, uploading nothing, on a PR that touches `we.ref` or how it is built. `bump-we.yml`
keeps one PR moving the WE pin (`we.ref`) to WE `dev`'s head. The agent tools the executor
compiles in are WE's release (`agent-tools-v<version>` on coasys/we; `rust-executor/build.rs`
downloads it). `services.yml` runs on a push to `staging` or `main`: it tests and pushes the `identity-store`
and `link-server` images as `:<commit sha>`, then deploys their digests over SSH with a per-environment
deploy key (`staging` branch to staging, `main` branch to production, after its reviewers approve;
`deploy/services/README.md`). A pull request runs the tests and image builds only.
The `deploy-scripts` job runs `scripts/release-checksum.test.sh`, `deploy/services/test/ssh-command.test.sh` and
`deploy/services/test/http-ok.test.sh`,
and shellchecks `deploy/services/`; it does not run
`deploy/services/test/deploy.test.sh`, which builds both images and needs Docker (run it by hand
when `deploy/services/` changes).

## Nightly (`nightly-llm-e2e` workflow)

A pipeline with `run-nightly-llm: true` runs only this workflow. Which class each job uses is under Resource classes.
The GitHub workflow `.github/workflows/nightly-trigger.yml` starts it every night at
03:06 UTC (CircleCI's pipeline-run API, `dev`). It needs the secret `CIRCLECI_API_TOKEN` and the
variable `CIRCLECI_PIPELINE_DEFINITION_ID` (the same two as `heavy-suites.yml`); without one the run fails and names it. CircleCI's
Project Triggers are not in the repository and not in the API: they stopped firing on
29 Nov 2026 with no sign. A second trigger on a night is harmless (serial groups, and the
skip-if-already-passed checks). Delete any trigger that sets `run-dev-2-hourly`: CircleCI
refuses a pipeline with a parameter that no longer exists.
Each job has its own serial group, except `llm-e2e` and `coasys-spaces`, which
share `nightly-llm`. The jobs: `llm-e2e`,
`integration-tests-sfu`, `integration-tests-sfu-browsers` (see below),
`integration-tests-sfu-capacity` (executor CPU for 3, 8 and 16 participants,
recorded in the perf history),
`coasys-spaces`, `feed-scale`, `agent-scale`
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

`coasys-spaces` runs WE's product suite (`pnpm --filter @we/app-web test:spaces`,
WE `apps/we-web/tests/live/coasys-spaces/`): a Coasys space, a call, its
transcript (executor Whisper), extraction on staging's llama-server
(`http://127.0.0.1:12460/v1`, model `qwen3.8-27b-ud-q4_k_m`), and flows.
That server is already running (`llama-qwen27b.service`, one 98304-token slot)
and already holds the GPU. The job does not start it and does not load a model.
`COASYS_SPACES_LLM_NUM_CTX` is empty, so `llm-check` does not make a context
variant. `/api/create` runs only when the server is Ollama (`/api/version`
returns a version) and `COASYS_SPACES_LLM_NUM_CTX` is set: a hand run against
Ollama can still make a variant such as `coasys-spaces-gemma3-12b:ctx16384`
when the model's own `num_ctx` is smaller. A model whose own `num_ctx` is
already that large is used as it is. The job also sets
`COASYS_SPACES_LLM_ENDPOINT_KIND=LLAMA_SERVER`,
`COASYS_SPACES_LLM_NATIVE_TOOLS=true`,
`COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS=900` and
`COASYS_SPACES_LLM_MAX_NUM_CTX=90112`. The script passes those through;
WE's real tier (we#468) registers them on the endpoint. The 900s limit
includes time queued on the one slot. It uses this commit's executor and SDK:

- The executor, `identity-store` and the test `holder` are the ones the `publish-executor`
  job published for the commit (`$EXECUTOR_PUBLISH_DIR/<sha>/`, sha256 checked). WE's suites
  make their tenants with the last two. If one is missing, the job builds all three.
- `core` and `connect` are built and packed. WE's ad4m pin (root `pnpm.overrides`)
  points at the two tarballs.
- WE comes from the pipeline parameter `we-ref` (branch, tag or full commit;
  default `dev`). WE installs with its own pnpm (10).

The job halts green when the same ad4m commit, WE commit, tier and model already
passed on the host (`~/.local/state/ad4m-ci/coasys-spaces/last-success`). Set
`COASYS_SPACES_FORCE=1` to run anyway. A checkout with changes (a run by hand
with local edits) runs, but neither skips nor records a pass. It shares the serial group
`nightly-llm` with `llm-e2e`, so the two do not run at once: both prompt
staging's llama-server on :12460, and `llm-e2e`'s embeddings stay on Ollama.
A completion in this job may wait a few minutes on llama-server's one
slot, behind staging. Screenshots, traces and logs are under the
job's artifacts, `coasys-spaces/`.

In both browser jobs, `coasys-spaces` and `feed-scale`, the performance history's deploy key
(`perf_history_key`, a write key on `coasys/ad4m-wind-tunnel`) loads only after the suite, so
WE's test dependencies never run beside it. The suite step goes on after a failed suite so that
the key still loads and the `perf` step pushes the failed run's record. The suite's status is in
`test.exit`, and the `record` step fails the job unless it is 0 (`feed-scale` also needs passed
results). The jobs that use `perf_setup` still load the key before their tests.

Each step is a subcommand of `scripts/coasys-spaces.sh`. `bash
scripts/coasys-spaces.sh all` runs the whole job. The real tier needs the model
server named by `COASYS_SPACES_LLM_*` (the nightly job uses staging's
llama-server). `COASYS_SPACES_TIER=stub` needs no model. `bash
scripts/coasys-spaces.test.sh` tests the script.

Both browser jobs, `coasys-spaces` and `feed-scale`, trace the AD4M RPC calls of every
browser tab, to show what causes latency (for example a flood of calls while a space
opens). The `devtools` step builds `coasys/ad4m-devtools` at the commit `AD4M_DEVTOOLS_REF`
pins in `scripts/coasys-spaces.sh` (once per commit, in the job's work dir). Move the pin to
use a newer report. The step never fails the job: when the build fails, the suite runs with no
trace. With the build, the suite step sets `AD4M_DEVTOOLS_INJECT` and WE writes
`rpc/<device>-<tab>.json` in the artifacts. The `build-web` step sets `WE_SOURCEMAP=1`, which
WE's `apps/we-web/vite.config.ts` must read to build source maps, so that callers show as
source file and line. The `rpc-report` step runs the DevTools' `rpc-report.mjs` over those files:
`rpc-report/rpc-report.md` and `rpc-metrics.json` in the artifacts, and a last log line `rpc: N
calls, peak P in flight, p95 T ms` (`rpc: no trace` with no trace). When the step ends, however it ends (a SIGTERM included), it
deletes `rpc/`: the recorded calls hold every request and answer in full, and the artifacts are
uploaded. A failed
DevTools build leaves no `.built` marker and no partial build. The numbers go to the
performance history as the `rpc.*` metrics of the job (`rpc.calls`, `rpc.peak_in_flight`,
`rpc.p95_ms`, `rpc.max_ms`, `rpc.wall_ms`, `rpc.errors`, `rpc.repeated_calls`,
`rpc.method.<method>.calls`): `coasys-spaces` has a `perf` step for them, `feed-scale`'s `perf`
step records them with its own. Their limits are in `scripts/perf/thresholds.json`: the counts
limit at 2 times the median (and 50 calls); the peak in flight at 3 times (and 60 calls), as
calls pile up on a loaded host; errors at a ceiling of 5, as a clean run has none; the times at
3 times (and 5 s, 60 s for the model-bound `coasys-spaces`), as they depend on the host, with
two `feed-scale` exceptions: its slowest single call (`rpc.max_ms`) at 5 times (and 30 s), and
`rpc.wall_ms`, the longest span of one tab from its first call to its last, at 3 times (and 60 s).

`feed-scale` measures WE's Feed in a space with a million messages
(`pnpm --filter @we/app-web test:feed-scale`, WE `apps/we-web/e2e/feed-scale/`).
It needs no model and no GPU, and has its own serial group, `nightly-feed-scale`.

- The suite seeds `FEED_SCALE_MESSAGES` (1000000) TextBlock messages, 12 links each.
  It generates every link already signed by the message's author (one of 40 seed
  agents; the Feed shows its author and time) into one file, on all cores, and loads the
  file into the space's perspective with `runtime.importData` (`type: "perspective"`,
  Oxigraph's bulk loader, one commit; nothing goes to the link language). The import
  only adds links new to the perspective: it refuses the whole file (a 400) if a link is
  already stored, repeats in the file, or is ended by a tombstone in the file (a tombstone
  that ends a link of the file, or a link the store holds, refuses it too). A link that a
  tombstone already in the store ended is not loaded and counts as `covered`; the same
  link twice in the file is refused. The import takes the perspective's `persist_lock`,
  so it lands before or after a diff's write, never between. Then WE web opens the
  space in Chromium five times (cold, then warm) and loads the newest page and one
  older page. The links file (~6 GB at a million) lives in the data dir, beside the
  store.
- WE registers an auto-processor for the space's own collection when the space opens
  (`we-call-<collection>`, intended behaviour). The suite removes it for the seeding
  only, which is setup. The app registers it again for the loads, and the job measures
  its cost: `executor.cpu_seconds.ui_phase` (the executor's CPU over the loads) and
  `executor.idle_cpu_percent.after_ui` (idle with the watch on). A fix to the
  auto-processor's tick shows in these two.
- It writes `metrics.json` (metrics in the performance-history record format, job
  `feed-scale`, params `{"messages": N}`; the failure counts and
  `executor.cpu_seconds.ui_phase` add `"loads": L`, the number of loads, so a run with
  another number of loads makes its own series) and `results.json` (the same, with the
  per-call detail). The `perf` step gives `metrics.json` to `scripts/perf/record`,
  draws the trend page with `scripts/perf/report`, and for a passed run asks
  `scripts/perf/check` for the verdict, by the `feed-scale` rules in
  `scripts/perf/thresholds.json`. The records and the trend page are in the artifacts
  under `feed-scale/perf/`. The `rpc-report` step (see above) runs before `perf`, and `perf`
  records its `rpc-report/rpc-metrics.json` in the same record.
- The executor, SDK, WE and we-web steps are `coasys-spaces.sh`'s, run in
  `~/.cache/ad4m-ci/feed-scale`. The executor's data goes there too, not to /tmp
  (a shared tmpfs): a million messages take tens of GB.
- The test step ends the suite after `FEED_SCALE_TEST_TIMEOUT` (60m) and exits 124; the
  `perf`, `cleanup` and artifact steps then run. CircleCI has no maximum run time per
  step, and `no_output_timeout` does not end a suite that is stuck but still printing.
- It halts green when the same ad4m commit, WE commit and size were already measured
  (`~/.local/state/ad4m-ci/feed-scale/last-success`; `FEED_SCALE_FORCE=1` runs anyway).
  Results, logs and failure screenshots are under the job's artifacts, `feed-scale/`. The
  job log ends with the suite's summary line and the RPC totals line.

`bash scripts/feed-scale.sh all` runs the whole job by hand
(`FEED_SCALE_MESSAGES=10000` for a short run). `bash scripts/feed-scale.test.sh` tests the
script.

To run the workflow by hand on a branch, with another WE ref (the definition id
is in Project Settings → Pipelines):

```bash
curl -X POST https://circleci.com/api/v2/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/pipeline/run \
  -H "Circle-Token: $CIRCLECI_TOKEN" -H 'content-type: application/json' \
  -d '{"definition_id": "<definition id>",
       "config": {"branch": "<branch>"}, "checkout": {"branch": "<branch>"},
       "parameters": {"run-nightly-llm": true, "we-ref": "<WE branch>"}}'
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
| The SFU and the call layer: `rust-executor/src/sfu/`, `rust-executor/src/api/sfu_ws.rs`, `Session`, `MeshManager` and `SfuManager` in `core/src/neighbourhood/`, `tests/js/helpers/sfu/` | `integration-tests-sfu`, `integration-tests-sfu-browsers`, `integration-tests-sfu-capacity`, `integration-tests-sfu-e2e-timing` | in `tests/js`: `pnpm run prepare-test`, then `pnpm run test-sfu` (T21 needs Holochain); `pnpm run prepare-test-local`, then `SFU_BROWSERS_REQUIRED=1 pnpm run test-sfu-browsers`, `SFU_BROWSERS_REQUIRED=1 pnpm run test-sfu-capacity` and `SFU_E2E_SET=timing pnpm run test-sfu-e2e` |
| Agents, users, identity and link verdicts, perspective storage, executor start and stop: `rust-executor/src/{agent,identity,perspectives,db}`, `rust-executor/src/db.rs` | `agent-scale` | in `tests/js`: `pnpm run prepare-test-local`, then `pnpm run test:agent-scale` |
| Link import and sync, model queries, the SDK's perspective and mirror code: `rust-executor/src/perspectives/`, `rust-executor/src/languages/`, `core/src/perspectives/`, `core/src/mirror/` | `feed-scale` | at the top level: `bash scripts/feed-scale.sh all` |
| The server link language and the link server: `bootstrap-languages/server-link-language/`, `link-server/` | `link-scale` | in `link-server/`: `pnpm run bench`; then in `tests/js`: `pnpm run prepare-test-local`, `pnpm run test:link-scale` |
| The AI service and prompts: `rust-executor/src/ai_service/` | `llm-e2e`, `coasys-spaces` | the `llm-e2e` job's commands; at the top level: `bash scripts/coasys-spaces.sh all` (both need a model server) |
| MCP: `rust-executor/src/mcp/`, `tests/agent-harness/` | `integration-tests-agent-harness` (in no workflow now) | the job's commands (needs Docker) |
| Hosting and Unyt billing: `rust-executor/src/{unyt_service,unyt_join,unyt_testnet}.rs`, the Unyt methods of `rust-executor/src/api/runtime_ws.rs`, `rust-executor/src/api/hosting_ws.rs`, `check_credits` in `api/perspectives_ws.rs`, `tests/js/tests/unyt-billing.test.ts` | `unyt-billing` | in `tests/js`: `pnpm run prepare-test-local`, then `pnpm run test-unyt-billing` (needs `kitsune2-bootstrap-srv`; to test another build, set both `AD4M_PATH` to its `ad4m` binary and `EXECUTOR_PATH` to its `ad4m-executor` binary) |
| A test in `.config/timing-tests.txt` | `rust-tests-timing` | the job's `cargo nextest` filter |

Two cases the table does not catch by path:

- A PR that renames or removes an SDK or RPC method searches `tests/js`, `scripts/`
  and the WE suites for its callers, nightly suites included, and runs the jobs that call it.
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
