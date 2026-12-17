# Build WE: commit-addressed executor reuse

`Build WE` calls `build-apps.yml` with `publish: false`. Its normal PR matrix is Linux
executor/Electron, Android and web. macOS executor/Electron jobs run only for a manual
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
| Linux Electron | GitHub fetch job, or `executor-linux` source fallback in the pinned Ubuntu 22.04 build container | GitHub `executor-linux` run artifact → `$RUNNER_TEMP/executor/ad4m-executor` → `AD4M_EXECUTOR` in `build-we.sh electron-linux` |
| macOS arm64 Electron | GitHub `executor-macos`: `pnpm build-libs`, plus custody | `executor-macos` artifact → `AD4M_EXECUTOR` / `AD4M_CUSTODY` → `build-we.sh electron-mac` |
| Android | `build-we.sh android` builds `ad4m-phone-custody` via WE's cargo-ndk script | Phone library, **not** a headless executor |
| Web | JS packages and Coasys web app | No native executor |

CircleCI does **not** publish macOS, Windows, iOS or Android executors. This reusable
workflow has no Windows/iOS jobs. CircleCI `rust-crate-tests` also builds desktop custody,
but does not publish that binary externally; custody is built locally by the Electron
job on a reuse hit. A source fallback retains the existing bundled custody artifact.
`pkg.pr.new` publishes JS core/connect snapshots, not native executors. Executor binaries
are not uploaded as CircleCI artifacts, S3 objects or GitHub releases by this pipeline;
the nginx-served public commit directory is the existing WE executor-resolution contract.

## Fetch and fallback

The composite `fetch-ci-executor` action polls that public manifest for up to 45 minutes.
It requires an exact SHA and Linux x64 platform, an allowlisted filename, compressed
SHA-256 and exact uncompressed size, then runs `--version` (ABI/startup check) and checks
the embedded development network seed. The version output does **not** contain a commit;
SHA binding is the HTTPS commit-addressed manifest plus checksum, not a fictional version
SHA comparison. The script installs atomically only after successful verification.

A missing publication (including CircleCI failure/draft gate), timeout, bad checksum,
wrong SHA/platform, unusable ABI or wrong network logs an explicit source fallback.
The fetch job has an additional 50-minute job limit; failed fetch/upload jobs also select
the source producer. There is no CircleCI token or other new secret. A checksum is an
integrity check, not an independent signature: trust remains the existing HTTPS publisher.

The published Linux binary currently requires glibc 2.39. Fetch/startup and unpublished
Linux Electron packaging run on Ubuntu 24.04, **outside** the existing Ubuntu 22.04 source
container. Reused PR AppImages therefore inherit that higher glibc floor; release
artifacts do not. Unsupported older binaries fail the network/startup checks and rebuild.

## Network and release boundaries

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
shellcheck on composite action scripts, and `node --test scripts/network-seed.test.cjs`.
A real public download at dev `5d2dc16e9ecbdda0331169549174ab751cd58976` verified checksum,
400778160-byte decompressed size, startup (`ad4m 0.13.1-staging.29`) and development seed.
No signing or full multi-platform app build is claimed by those checks.
