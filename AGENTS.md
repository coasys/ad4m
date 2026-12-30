# AD4M monorepo — agent guide

Canonical instructions for this directory. Claude Code (v2.1.281 or later),
Codex, Devin and Cursor read `AGENTS.md` files directly.

Area detail lives in the `AGENTS.md` of the folder it describes. Read that file
before you work there.

## Package map

| Path | Start at |
|---|---|
| `rust-executor/` | `rust-executor/AGENTS.md` (the runtime; the biggest package) |
| `cli/`, `rust-client/` | `ad4m` CLI binary; Rust client for the executor's WS RPC |
| `ad4m-literal/` | `Literal`, the `literal:` URL codec; pure Rust, builds for wasm32; `ad4m-client` re-exports it |
| `web-executor-link-test/` | a cdylib that proves the web executor links; `scripts/web-executor/check.sh` builds it. Empty on native |
| `web-executor/` | the web executor: `ad4m-executor` for wasm32 behind `boot`, `dispatch`, `on_event`; build `scripts/web-executor/build.sh`, smoke `node tests/web-executor/smoke.mjs`. Empty on native |
| `ad4m-hash-chain/`, `ad4m-identity-core/`, `ad4m-identity-client/` | their own `AGENTS.md` (`did:scid:coasys:1`: chain, key log, master-key side) |
| `ad4m-custody/`, `ad4m-phone-custody/`, `ad4m-identity-steps/` | their own `AGENTS.md` (the master key's custody: the desktop service and sidecar, the phone's uniffi library, the identity steps both share; none may link the executor) |
| `scripts/local-universe/` | `pnpm local up`: every service of the `local` universe on loopback (identity store, identity services and site, mail catcher, hosting index, link server, gateway; spaces of the seed's server link language sync through the link server); `scripts/local-universe/README.md` |
| `identity-store/` | `identity-store/AGENTS.md` (shared store of key logs) |
| `core/` | TS SDK `@coasys/ad4m` (`Ad4mClient`, generated RPC contracts); its client data mirror: `core/src/mirror/AGENTS.md` |
| `connect/` | `@coasys/ad4m-connect`, deprecated (still built and published; its email sign-in does not work with this executor; depends on the published `@coasys/ad4m` 0.13.1-staging.31); `@coasys/connect` replaces it |
| `connect-lib/` | `@coasys/connect`, the app's side of Coasys Connect on the web: asks the app's signer to sign in, redeems the one-time code with a PKCE verifier (`user.redeemCode`); replaces `@coasys/ad4m-connect`; `connect-lib/AGENTS.md` |
| `identity-wasm/` | `@coasys/identity-wasm`, `ad4m-identity-core`'s `wasm` exports built for `web`, for the app's signer; never holds an Ed25519 key; `identity-wasm/AGENTS.md` |
| `bootstrap-languages/` | `bootstrap-languages/AGENTS.md` (system Languages) |
| `link-server/` | `link-server/AGENTS.md` (self-hosted link server) |
| `bootstrap-store-gateway/` | `bootstrap-store-gateway/README.md` (each universe's store of language bundles: a Cloudflare Worker over R2) |
| `relay-login/` | `relay-login/README.md` (the TURN login of a universe: a Cloudflare Worker that holds the relay's secret and gives a login to a member with a membrane pass) |
| `ad4m-ldk/` | Language Development Kit (Rust + JS crates) |
| `ad4m-hooks/`, `hooks/` | React/Vue hooks for the SDK |
| `ui/` | Launcher UI (Tauri) |
| `dapp/` | Web dapp bundled into the executor and served on its dapp port; a plain `@coasys/ad4m` client of the workspace `core/` (capability request, no Connect library) |
| `tests/js/` | `tests/js/AGENTS.md` (integration suites) |
| `docs-src/` | `docs-src/README.md` (the docs site, built and deployed by the release workflows, never committed) and the language interface specs (`language-interface-spec.md`, `host-contract.md`) |
| `mental-models/` | `mental-models/README.md` (the mental models of this code base: a tree of short pages, one concept each, from ADAM down to links into the code) |
| `planning/` | Dated design specs |
| `browser.ref` | pins the commit of the Coasys browser (the Coasys apps, https://github.com/coasys/coasys-browser). Its checkout lives outside this tree (`~/.cache/coasys-browser/<commit>`, or `BROWSER_DIR`): inside it, pnpm would install this workspace instead of the browser's |

## The browser pin

ad4m pins the commit of the Coasys browser (coasys/coasys-browser) in `browser.ref` (one line);
the release builds the Coasys app from that commit against this checkout's packages and
executor. The browser is not a submodule: the jobs that build it fetch it
(`.github/actions/setup-build-browser`), and `scripts/build-browser.sh` clones the pinned commit
(`scripts/fetch-browser.sh`) into `~/.cache/coasys-browser/<commit>` (or `BROWSER_DIR`, which may not be inside this checkout). `scripts/build-browser.sh <target>` (`web`,
`electron-linux`, `electron-mac`) builds the `@coasys/*` packages of this checkout, then runs the
browser's `scripts/release.sh <target>` with the universe of `seeds/default-universe.txt`, this
checkout's executor and `ad4m-custody`; it checks the result (`scripts/check-browser-build.sh`) and
copies it to `target/browser/<target>/`. The release workflows, the PR check
(`build-browser.yml`) and CircleCI's `browser-live` job run it; its header lists the environment it
reads. Change the browser in coasys/coasys-browser, then move the pin (`bump-browser.yml` does so
daily) and run `scripts/browser-docs.sh`: it writes the documents for agents that write views
(`rust-executor/src/mcp/docs/browser.md`) as that commit makes them, and `browser-docs.yml` checks it. There is no phone app until the browser has a phone build.

There is no `executor/` package any more: ignore references to it in older docs.

## Repo-wide rules

- Package manager is `pnpm`, never `npm`. Tests: `pnpm run test-main`
  (integration), `cd rust-executor && pnpm test` (crate unit tests, serial).
- JS/TS files embedded into the Deno snapshot (`rust-executor/src/js_core/*.js`
  and extension `.js` files) must be pure ASCII: non-ASCII fails const-eval in
  `ascii_str_include!`.
- Commit messages: Conventional Commits (`feat:`, `fix:`, `refactor:`, `docs:`, `test:`).
- **Do not edit `CHANGELOG` in a PR.** It is written at release time. Every
  edit conflicts with the next PR's, and resolving it is a push that dismisses
  approvals. Put the release note in the PR description under a `### Changelog` heading (what
  changes for users, apps or operators; **Breaking:** first when it is; "none"
  for internal-only PRs). If a branch already carries an entry, leave it.
- Design docs go to `planning/<topic>-<yyyy-mm-dd>.md`; delete stale ones.
- Per-directory agent docs live in `AGENTS.md` only. Do not add a `CLAUDE.md`:
  Claude Code reads `AGENTS.md` only when no `CLAUDE.md`, `.claude/CLAUDE.md` or
  `CLAUDE.local.md` sits in the working folder or above it, so one such file
  stops every `AGENTS.md` below it from loading. To keep a personal
  `CLAUDE.local.md`, set Claude Code's Project instructions to
  `claude-md-and-agents-md` (`/config`).
- **Keep `mental-models/` true in the same PR.** A change to how the system works
  (a component, a flow, who decides what, where a rule lives, what a term means)
  updates the page that owns that concept in the same PR. A change that only
  touches internals no page describes updates nothing. Follow
  `mental-models/CONVENTIONS.md`, and keep the update small:
  - Change only the sentences the code makes untrue, with the fewest words, at
    the level the change lives. A parent page changes only when its own model
    changes; detail goes into the leaf page and its diagram.
  - A new concept gets its own page under the right parent, plus one line in the
    parent's Parts list. A removed concept loses its page and that line.
  - State the code as it is after the PR: no plans, open questions, defects,
    PR numbers or history. Relative links to code, no line numbers.
  - Use the terms in `mental-models/GLOSSARY.md`; add a term there when a page
    needs a new ADAM term (general technical terms get no entry).
  - Before you add a sentence to a page, search `mental-models/` for the fact. A
    fact belongs to the owner page of its concept (`mental-models/README.md`
    Index): change it there, and on any other page write at most one clause with
    a link. A fact the PR adds goes on that owner page; the parent's Parts entry
    may summarise a new component in one line with a link.
  - A new or renamed command, RPC or option: search `mental-models/` for the
    name of a sibling (another subcommand of the same command, another method of
    the same RPC group) and update every page that lists them, not only the
    owner page.
  - Before pushing, check that every relative link in the changed pages resolves.
- **RPC contracts are generated.** Every executor method registers
  `map.method::<Params, Result>(name, handler)` (`.read()`, `.long()`). After
  changing a method or a type it reaches, run `cd core && pnpm run generate:api-types`;
  a unit test fails when the committed files are stale. Never hand-merge
  `core/src/generated/api/*` or the guard table in `rust-executor/src/api/AGENTS.md`
  (in a conflict too): rerun the generator.
- **Events are typed and opt-in.** Every pushed event has a name in
  `events_ws::events` and a payload type in `event_specs()` (generates
  `Events.ts`). A socket gets no event until it sends `events.watch` naming it,
  so a raw-WebSocket test client must send the watch and wait for its reply
  before it triggers the event (see `tests/js/helpers/sfu/events.ts`).
- **Tests wait for a signal, never for time.** No fixed sleep before an
  assertion or before the action a test triggers. Wait for an event, a callback
  or the reply of the call that set the state up (a subscribe reply works: the
  executor registers the subscription before it computes the first result);
  else poll at 100 ms or less. To prove something did not happen, cause a
  sentinel event on the same channel, wait for it, then check; this holds only
  where the channel keeps event order. For code that waits on time, use a test
  override, `#[tokio::test(start_paused = true)]` or fake timers. Do not pause
  the tokio clock in a test that talks to a real language runtime thread: that
  thread has its own clock.
- **A change ships the test that proves it.** A PR that adds or changes behaviour
  adds a test that fails without the change, and the test asserts the result,
  not only that the code ran. Reviewers ask for this more than for any other rule.
- **A test fails when it cannot run.** A missing precondition (a fixture, a
  built binary, a service the test needs) is a failure, not a skip. The only
  skips are machine capabilities that CI provides by setting a flag, as
  `SFU_BROWSERS_REQUIRED=1` does; with the flag set, the test fails instead.
- **Reuse before you write.** Use the existing type, helper or function for the
  same job; do not add a second one beside it. When the existing one does not
  fit, change it.
- **New code goes in the module that owns the concept.** Do not add a helper in
  the caller's file when a module for that concept exists.
- **Remove what the change leaves behind.** Delete the dead branch, the
  unused helper and the duplicate path in the same PR.
- **Docs move with the code.** A PR that changes behaviour, a name or a path
  updates every doc and code comment that states it, in the same PR.
- **Code comments do not cite PRs or issues.** A comment says why the code is
  the way it is; the PR number lives in the commit and in `git blame`. A
  workaround is the exception: it names the issue that will remove it.
- **Split a file past about 1,000 lines** into parts along the concepts it
  holds, in a PR of its own when the split is large.
- **Commit only the change.** No review-reply notes, scratch files, logs or
  local planning files. Design docs go to `planning/` (rule above).
- `connect-lib/` tests (vitest + happy-dom) fail under Node 26 (`localStorage.clear`
  undefined); run them under Node 24.
- Run `scripts/fmt.sh` (and push) from the worktree's own top level, and
  `scripts/fmt.sh --check` before a push. Not `cargo fmt --all` alone:
  `rust-executor/src/lib.rs` pulls its crate roots in with `include!`, which
  rustfmt does not follow, so `cargo fmt` skips every executor module and
  still exits 0. In the main checkout the script changes nothing in a linked
  worktree, so CI fails `fmt --check`.

## PR rules

- A change the TS client can see needs integration tests under `tests/js` and
  docs, not only Rust tests.
- Zero unresolved CodeRabbit threads before the PR goes to a human reviewer.
- **Run the nightly suites of the area you change before the merge.** The PR
  pipeline does not run the nightly jobs, so a regression in them shows only
  the night after the merge. A PR that changes code a nightly job covers runs
  that job's suite on its head, updates the suite when the change alters what
  it measures, and puts the result in the PR's test plan: pass or fail, and
  the job's perf numbers next to the last nightly values. The map from code
  to job and the commands are in `.circleci/AGENTS.md` ("Nightly suites
  before a merge").
- Bot commits and PRs carry no `Co-Authored-By: Claude` trailer and no
  "Generated with" line.

## Where the detail lives

- Integration suites, test lanes, port conflicts, rebuild requirements, AI, agent-scale and link-scale wind tunnels: `tests/js/AGENTS.md`
- SFU wind tunnel (e2e, browsers, cascade), and the mesh signalling and presence
  rules of `core/src/neighbourhood/` it pins: `tests/js/helpers/sfu/AGENTS.md`
- CI, nightly `nightly-llm-e2e`, runner failures, K2 bootstrap-srv install: `.circleci/AGENTS.md`
- Nightly performance history: `scripts/perf/AGENTS.md`
- The SDK's client data mirror (entries, keyed caches, live queries, reconnect rules): `core/src/mirror/AGENTS.md`
- Lib-test prerequisites, `CARGO_TARGET_DIR`: `rust-executor/AGENTS.md`
- Runner disk check, the nightly trigger, `text file busy`: `.circleci/AGENTS.md`
- Holochain DHT, `GetStrategy`, K2 spaces: `rust-executor/src/holochain_service/AGENTS.md`
- `@coasys/ad4m-ldk` path in `esbuild.ts`: `bootstrap-languages/AGENTS.md`
- Link languages (`link-server/`, `bootstrap-languages/server-link-language/`): their own `AGENTS.md`
- Coasys Connect on the web (`connect-lib/`, `identity-wasm/`): their own `AGENTS.md`
