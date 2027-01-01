# Build browser: commit-addressed executor reuse

`Build browser` calls `build-apps.yml` with `publish: false`. Its normal PR matrix is Linux
executor/Electron and web (there is no Android job: the browser has no phone build yet). macOS executor/Electron jobs run only for a manual
`workflow_dispatch` or a PR carrying `build:macos`; label changes retrigger the workflow.
The reusable boolean `macos` defaults false, but `publish: true` always builds macOS.
All its jobs check out the PR
**head SHA**, not GitHub's synthetic merge SHA: CircleCI builds the head, and the app's
packages and native code must agree. A workflow dispatch uses `github.sha`.

## Producers and consumers

| Target | Producer | Consumer / destination |
| --- | --- | --- |
| Linux x64 executor | CircleCI `build` (`coasys/marvin`, Linux machine), `pnpm build-libs` | Local `/var/lib/ci-artifacts/<SHA>/` stash, restored by other CircleCI jobs |
| Linux x64 published executor | CircleCI `publish-executor`, requires `build`, light pool on same host | `https://executor.ad4m.dev/<SHA>/manifest.json`, gzip/zstd binary, compressed SHA-256, uncompressed size, glibc floor; retained 35 days |
| Linux Electron | GitHub fetch job, or `executor-linux` source fallback in the pinned Ubuntu 22.04 build container | GitHub `executor-linux` run artifact → `$RUNNER_TEMP/executor/ad4m-executor` → `AD4M_EXECUTOR` in `build-browser.sh electron-linux` |
| macOS arm64 Electron | GitHub `executor-macos`: `pnpm build-libs`, plus custody | `executor-macos` artifact → `AD4M_EXECUTOR` / `AD4M_CUSTODY` → `build-browser.sh electron-mac` |
| Web | JS packages and Coasys web app | No native executor |

CircleCI does **not** publish macOS, Windows, iOS or Android executors. This reusable
workflow has no Windows/iOS jobs. CircleCI `rust-crate-tests` also builds desktop custody,
and CircleCI `publish-executor` publishes the one `build` makes, beside the executor
(`ad4m-custody.manifest.json`). The GitHub workflow does not fetch it: custody is built locally by
the Electron job on a reuse hit. A source fallback retains the existing bundled custody artifact.
`pkg.pr.new` publishes JS core/connect snapshots, not native executors. Executor binaries
are not uploaded as CircleCI artifacts, S3 objects or GitHub releases by this pipeline;
the nginx-served public commit directory is the existing WE executor-resolution contract.

## Fetch and fallback

The composite `fetch-ci-executor` action polls that public manifest for up to 45 minutes.
It requires an exact SHA and Linux x64 platform, an allowlisted filename, compressed
SHA-256 and exact uncompressed size, then runs `--version` (ABI/startup check) and checks
the embedded development universe seed. The version output does **not** contain a commit;
SHA binding is the HTTPS commit-addressed manifest plus checksum, not a fictional version
SHA comparison. The script installs atomically only after successful verification.

A missing publication (including CircleCI failure/draft gate), timeout, bad checksum,
wrong SHA/platform, unusable ABI or wrong universe logs an explicit source fallback.
The fetch job has an additional 50-minute job limit; failed fetch/upload jobs also select
the source producer. There is no CircleCI token or other new secret. A checksum is an
integrity check, not an independent signature: trust remains the existing HTTPS publisher.

The published Linux binary currently requires glibc 2.39. Fetch/startup runs on Ubuntu 24.04; unpublished Linux Electron packaging uses
`ubuntu-latest` (currently Ubuntu 24.04) or the opted-in Marvin runner with glibc >=2.39,
**outside** the existing Ubuntu 22.04 source container. Reused PR AppImages therefore inherit that higher glibc floor; release
artifacts do not. Unsupported older binaries fail the universe/startup checks and rebuild.

## Universe and release boundaries

CircleCI compiles the committed **development** seed. PR builds formerly sealed **staging**,
which cannot safely accept a development executor. All unpublished app jobs now explicitly
use development, preserving consistent app names, IDs, custody and compiled seed across
targets, including fallback. They retain the committed staging identity store, but are
not staging-channel release artifacts. This is intentional and visible in the PR app name.

`publish: true` skips fetching, compiles executors from source, seals staging/production
as before, and preserves signing, CLI/executor uploads and release validation. This avoids
substituting a development binary into a signed/sealed release.

## Expected savings and verification

A cache hit eliminates one Linux executor/CLI build, not the macOS build. The >1-hour
`Build / executor-macos` on ad4m#2224 motivated investigation but **cannot** be removed by
Linux artifact reuse. Default PR checks now skip macOS, removing that >1-hour job
from their critical path; explicitly opted-in macOS runs may still determine wall time. A hit downloads
roughly 90 MB rather than compiling the executor; a miss can add up to 45 minutes before
fallback. Native macOS publication is separate future infrastructure work.

Local checks: `python3 scripts/fetch-ci-executor.test.py`, actionlint on the two workflows,
shellcheck on composite action scripts, and `node --test scripts/universe-seed.test.cjs`.
A real public download at dev `5d2dc16e9ecbdda0331169549174ab751cd58976` verified checksum,
400778160-byte decompressed size, startup (`ad4m 0.13.1-staging.29`) and development seed.
No signing or full multi-platform app build is claimed by those checks.

## Optional Marvin GitHub runners

The three Linux build jobs (`executor-linux`, `electron-linux`, `web`) select
`[self-hosted, linux, x64, marvin-gh]` **only** when unpublished, repository variable
`USE_SELF_HOSTED` is exactly `true`, and either there is no PR event (push/dispatch) or
the PR head repository's full name equals `github.repository`. Missing PR-head metadata
fails closed. The reusable workflow's `github` context belongs to its caller, so no
caller-supplied trusted/fork boolean is needed. Fork PRs, a missing/false variable, and
all `publish: true` releases select `ubuntu-latest`. The hosted fetch-only probe stays
on Ubuntu 24.04; macOS routing is unchanged. Builds remain GitHub Actions jobs, not
CircleCI jobs. Three matching slots can execute at most three jobs concurrently.

**A human must enable this** in coasys/ad4m → Settings → Secrets and variables → Actions
→ Variables → repository variable `USE_SELF_HOSTED=true`. It is a nonsecret switch;
this PR does not set it. Delete it or change its value to disable new self-hosted jobs.
Already-running or queued jobs are not migrated automatically.

Runner provisioning prerequisites (operator-owned, not global installs in build jobs):
- Separate runner installations/work directories/tool caches and unique runner names
  for the three slots. Do not share `_work`/`_tool` between installations. Each slot
  needs Docker access for the existing executor build container.
- Ubuntu 24.04-compatible x64 userspace (glibc >= 2.39 for the downloaded executor),
  Bash, Python 3, Git, curl/unzip, rustup on PATH, native build tools/CMake/pkg-config,
  OpenSSL development headers, and `libfuse.so.2` for AppImage packaging. No runtime
  apt install is done on the persistent host; missing FUSE fails with an operator hint.
- The source executor container keeps its existing toolchain/image. Its always-cleanup
  uses root or the image's passwordless sudo to restore checkout ownership to the host
  work-directory owner; the host-native job must not inherit container-owned files.

Checkout explicitly cleans/reset state, and always-cleanup removes ignored/untracked
products (including the browser checkout, node_modules and targets). Shared workspaces are prohibited;
cleaning is scoped to the runner's own checkout. Cleanup after a lost runner process
is not guaranteed; the next checkout cleans again. Host-native jobs disable persisted
checkout credentials. Bare-runner mutable Cargo/Rustup/npm/pnpm/Gradle/Electron/XDG and
Android state goes under `<runner-work-root>/.we-runner-cache/<runner-name>/`, outside
the cleaned checkout. GitHub's setup-node/setup-java tool cache remains the slot's own
runner-provisioned tool cache (no reserved `RUNNER_*` overrides). pnpm installs into
`runner.temp`; cargo-ndk 4.1.2 installs/checks a slot-local `--root`, not shared Cargo bin.

Android setup idempotently installs command-line tools, API 36, build-tools 36.0.0 and
NDK 27.2.12479018 in the slot's SDK; SDK user state/licenses and Gradle state are isolated
as well. The source executor's mutable tool state remains in its per-job container,
not the host's default Rust/npm directories. Three slots therefore do not concurrently
modify a global cargo install, SDK, Gradle cache or package-manager configuration.

`bash scripts/setup-we-runner.test.sh` verifies three disjoint slot caches and repeatable
setup. Actual runner provisioning, SDK downloads and complete apps still require a live
GitHub run after the operator enables the variable; local syntax/unit tests are not proof
that Marvin's runner fleet is provisioned correctly.
