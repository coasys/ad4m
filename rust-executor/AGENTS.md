# rust-executor — agent guide

Crate `ad4m-executor` (lib `rust_executor`). The AD4M runtime. The "spec item" notes in
the `AGENTS.md` files under `src/` refer to the refactoring spec
(`planning/rust-executor-refactoring-spec-2026-09-04.md`) in open PR #970, which has not reached `dev`.

## Build and test

```bash
pnpm build                 # deno snapshot (scripts/build-deno-snapshot.sh). Run it after every pull and
                           # every js_core/ or extension change: it skips when the snapshot's inputs
                           # did not change (stamp CUSTOM_DENO_SNAPSHOT.inputs). FORCE_DENO_SNAPSHOT=1
                           # builds anyway. A stale snapshot can make deno_core panic at runtime creation
                           # ("Extensions from snapshot loaded in wrong order") or call the wrong op silently
cargo build --release      # Rust-only change
pnpm test                  # = cargo test --release -- --test-threads=1  (serial: global singletons)
cargo test --release -- --test-threads=1 <name>   # one test
cd .. && pnpm run test-main                        # JS integration suites against built binary; pkill -9 ad4m-executor first
```

**Formatting:** run `scripts/fmt.sh` from the repo root (`--check` before a push), not
`cargo fmt` alone. `src/lib.rs` pulls `lib_native.rs` and `lib_wasm.rs` in with `include!`,
which rustfmt does not follow, so `cargo fmt` skips every module of this crate and exits 0.

`--release` and `--test-threads=1` are required: the tests share global singletons, and some
are time-sensitive and expect a release build.

**Where a create or join spends its time:** `grep 'timing:'` in the executor log. Each line is
`timing: <step> [address] <ms>ms` (`logging::span`), logged when the step ends. `applyTemplate`,
`publish` and `join` are the totals of the three calls; `applyTemplate.*`, `publish.*`,
`installLanguage.*`, `loadLanguage.*` and `holochain.*` are their steps.

**Where a call spends its time:** `grep '\[call-diag\]'` (`call_diag.rs`): socket open and close,
late pongs, RPCs over 2 s, broadcasts over 1 s, language queues every 30 s. `runtime.setLogFilter`
raises a module's level for a while without a restart (`log_filter.rs`, `LOGGING.md`).

Some tests in `perspectives/*_e2e.rs` and `flow_context/real_llm_e2e.rs` call real LLMs.

## Module map (what lives where)

| Module | Role | Doc |
|---|---|---|
| `lib.rs` | Boot sequence (`run()`): config → wallet/db backends → `Ad4mDb` → `AIService` → `AgentService` → runtime → V8 → `LanguageController` → perspectives → axum. Order is hand-maintained. | — |
| `config.rs` | `Ad4mConfig` + global config accessor | — |
| `config_file.rs` | The `run --config` JSON file shared with the launcher (`launcher-state.json` key names), secret resolution (`AD4M_*_FILE`), and the one mapping to `Ad4mConfig` | `docs-src/pages/developer-guides/executor-config.mdx` |
| `config_rpc.rs` | The config file as RPC (`runtime.config`, `runtime.setConfig`, handlers in `api/config_ws.rs`): key classes (`restart`, `machine`), atomic 0600 writes, pinned keys, validators (`register_config_key`), `config-changed`. A value is written only when the file still maps to `Ad4mConfig` as the next start maps it (`to_ad4m_config`), else `invalid` | — |
| `exit.rs` | The run contract a supervisor reads: `ExitReason` (0, 75, 78, 79, 80), `StartRefused`, the graceful stop (`request_shutdown`), `--watch-stdin` (`stop_when_closed`, on the process's buffered `Stdin`, after the custody line when `--custody-channel` took one), the data-folder lock (`executor.lock`, taken before the log folder rotates, so a refused start leaves the running executor's log alone and reports to stdout), no core dumps on Linux | — |
| `log_files.rs` | `--log-dir`: one file per run (`executor-0.log`), five runs kept, 50 MiB cap per file, `tail` for `runtime.logTail` | — |
| `api/` | axum WS RPC (`/api/v1/ws`), event stream, OpenAI-compatible `/v1` | `src/api/AGENTS.md` |
| `mcp/` | MCP server + tools (static + SHACL-generated dynamic tools) | `src/mcp/AGENTS.md` |
| `perspectives/` | Perspective registry, `PerspectiveInstance`, SPARQL store, SHACL/model queries, flows, interpretation, auto-processor | `src/perspectives/AGENTS.md` |
| `ai_service/` | AI through model servers (endpoints): LLM, embedding, transcription and speech models, AI tasks; `harness/` = tool-calling loop for interpretation, agent sessions (`perspectives/agent_session.rs`) and `ai_sessions/` | `src/ai_service/AGENTS.md` |
| `ai_sessions/` | AI chat sessions (`ai.session*`): transcripts in `db/ai_sessions.rs` (`ai_sessions`/`ai_messages`, owner-DID scoped), one detached turn per session through `ai_service::harness`, `ai-session-changed` events | — |
| `prolog_service/` | Scryer Prolog engine pools. **Disabled by default** (`PROLOG_MODE`), kept as an option | `src/prolog_service/AGENTS.md` |
| `languages/` + `js_core/` | Language runtime: one Deno isolate per Language on its own thread; install, templates, expressions | `src/languages/AGENTS.md`, `src/js_core/AGENTS.md` |
| `tool_bundles/` | Tool bundles: an app's JS for its agents' tools, one bare `JsRuntime` per bundle with two ops (random bytes, a log line); time limit on load and every call, memory cap on heap and ArrayBuffers. `builtin.rs` compiles in WE's template tools (`template_read` / `template_update` in `mcp/`), downloaded from a WE release by `build.rs` (version and sha256 pinned there) | `src/tool_bundles/AGENTS.md` |
| `holochain_service/` | Embedded Holochain conductor behind an actor channel; signal fan-in | `src/holochain_service/AGENTS.md` |
| `agent/` | Agent keys/DID, signing, multi-user (managed agents by DID; a user's email is only the login name), `capabilities/` (auth tokens, capability defs) | — |
| `identity/` | `did:scid:coasys:1` on the executor: `KelCache` (key logs on `ad4m-hash-chain`'s `SqliteChainStore` in `ad4m_db.sqlite`), the agent-language backend, the operator record and first-link rule, `ClaimService`, the `identity.*` calls (handlers in `api/identity_ws.rs`), the device inbox, the private record and the request box, the `identity-fork`, `link-ticket` and `inbox-message` events | `src/identity/AGENTS.md` |
| `db.rs`, `db/` | All SQLite access (`rusqlite`): `impl Ad4mDb` in `db.rs` plus child modules in `db/`. Executor code reaches it through `db_backend::db_backend()`, never `Ad4mDb` directly. Perspective **links** are not here (they are in `perspectives/sparql_store.rs`); `db` holds handles, diffs, agent data, AI models/tasks, users, billing, notifications. | `src/db/AGENTS.md` |
| `db_backend.rs` | `DbBackend`: the executor's database, one domain method per `Ad4mDb` method that executor code calls (`ad4m_db_methods!`), plus key-value methods for the shared records. `LocalDb` runs on SQLite; `SharedDb` (`config.db_backend == "shared"`) serves the key-value methods from the platform Worker over HTTP and every domain method from SQLite | `src/db/AGENTS.md` |
| `directory/`, `db/directory.rs` | The tenant directory (`ad4m-executor directory`, off unless run): `server.rs` is the `POST /directory` socket, `Register` and `Activate` (an unknown instance is `NotFound`), moves and failover; `lease.rs` the leases of the nodes; `placer.rs` the placement (most free memory); `store.rs` and `db/directory.rs` the SQLite rows (the tables are created by `Ad4mDb::new`); `client.rs` the directory client and the node's heartbeat loop; `node_client.rs` the call to a node's `ensure`, `drain` and `release`; `mover.rs` `MoveTenant` (drain, restore, cut over, clean up; abandoned back to the source on failure). The node's half of the lease is `node/fence.rs` | `mental-models/agents/executor/directory.md`, `mental-models/agents/executor/tenant-move.md` |
| `gateway/` | The gateway (`ad4m-executor gateway`, off unless run): `mod.rs` routes by host name (`<instance>.<base domain>`, nothing else is checked), has the HTTP proxy and the config, `router.rs` finds the instance's node through the directory (`Resolve`, else `Activate`) with the epoch cache and the hold (`HoldReason`, deadline, `Overloaded`), `session.rs` relays a client WebSocket and closes it with 1012 when the instance moves (the SDK reconnects and resubscribes), `fanin.rs` renders `/metrics`. Settings: the `gateway` section of the config file and the `gateway` command's flags; secrets only in `AD4M_DIRECTORY_GATEWAY_TOKEN` and `AD4M_GATEWAY_METRICS_TOKEN` | `mental-models/agents/executor/gateway.md` |
| `svc_kit/` | The parts that the callers of the hosted-executor services share: `request.rs` (`Call`, `CallError`, `ServiceClient`; repeats are safe through epochs and the directory's per-tenant lock, not request keys), `backoff.rs` (`Backoff`, also the node supervisor's restart backoff), `proof.rs` (`CallerProof`: node token or gateway token) | `mental-models/agents/executor/directory.md` |
| `metrics.rs` | Resource counters for `GET /metrics` (`api/metrics.rs`): `PerspectiveCounters` on each `PerspectiveInstance` (`metrics` field), `LanguageCallStats` on each `LanguageRuntimeHandle`, `UserCounters` per acting DID, two executor-wide gauges. Hot paths only add to atomics; a client query counts from `query_gate` until its `EvalStop` drops; link writes count in `write_link_diff`, for the caller of the RPC request (`metrics::as_caller` in `HandlerMap::dispatch`); gauges owned elsewhere (subscriptions, owners, store bytes) are read at scrape time | — |
| `node/` | The node agent (`ad4m-executor node`, off unless run): `supervisor.rs` runs one `hosting::tenant_unit` child per instance (epoch check, restart with backoff, a reconcile loop, the unlock file `<data root>/.run/<instance>.unlock` with the passphrase derived from the node secret; an instance never suspends), `limits.rs` puts a child in a `systemd-run --user --scope` cgroup (memory, tasks) with `prlimit` for fds and reports a limit it cannot enforce as `not enforced`, `proxy.rs` relays `/t/<instance>/<path>` to a running instance and never starts one; `mod.rs` has the control socket (`POST /node`). Settings: the `node` section of the config file and the `node` command's flags. Secrets only in the environment: `AD4M_NODE_SECRET`, `AD4M_NODE_CONTROL_TOKEN`, `EXECUTOR_TOKEN_KEY` (each instance's `INTERNAL_API_TOKEN` is `<instance>.<hex HMAC-SHA256>` from it, the Worker's format; the file-backed `hosting_backend/` takes the same key and the instance from the token). Instance names are `[a-z0-9-]{1,63}` | `mental-models/agents/executor/node-agent.md` |
| `pubsub.rs` | Global broadcast bus: one channel of typed events (`events.rs`: `Topic`, `Audience`, `Event`) for every event (live query updates too, as `Event::for_connection`); feeds `api/events_ws.rs` | `src/api/AGENTS.md` |
| `types/` | `core.rs` = domain types (Link, Expression, Perspective…), `domain.rs` = wire/input types; some duplicates, see spec item 5 | — |
| `runtime_service/`, `entanglement_service/`, `neighbourhoods.rs`, `billing.rs`, `user_management.rs`, `unyt_service.rs`, `wallet.rs`, `perspective_snapshot.rs`, `logging.rs` | Smaller services; `unyt_service.rs` = Unyt alliance DNA + HoloFuel (HF) payments | — |

## Cross-cutting facts you need before editing

- **Services are global singletons** (`lazy_static`), e.g. `db_backend::db_backend()`,
  `AgentService::with_global_instance`, `LanguageController::global_instance()`,
  `AIService::global_instance().await`, `get_global_pubsub()`, `perspectives::get_perspective(uuid)`.
  Do not add new ones; spec item 11 introduces `AppContext`.
- **Perspective links live in the per-perspective `SparqlStore`** (oxigraph), not SQLite.
  `PerspectiveInstance` is `Clone` and cheap: all state is behind `Arc`. `get_perspective()` returns a clone.
- **Open files.** Each perspective's RocksDB store holds about 17 fixed descriptors plus one
  per SST file its table cache keeps open (about 70 SSTs for a typical store). The cap is
  `table_cache_files`, from 266 to 4106, chosen at open and then cut back by one
  process-wide pool of extras above 266 (see `perspectives/AGENTS.md`). A 256
  soft `RLIMIT_NOFILE` ran out at about a dozen perspectives ("Too many open files"). The
  executor raises its soft limit at startup in `fd_limit::raise_fd_limit_at_startup` (#1462);
  do not add another.
- **The run contract** (`exit.rs`), for a supervisor (the desktop app, systemd, a host). Exit
  codes: 0 stopped (`runtime.quit`, SIGTERM, SIGINT, stdin closed with `--watch-stdin true`),
  75 `runtime.restart`, 78 a refused config (the CLI's resolve, the admin-credential check,
  `--custody-channel` without a custody credential of at least 32 bytes
  on stdin's first line,
  or with `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE` set), 79 another
  executor holds
  `<app_data_path>/executor.lock`, 80 the API port does not bind; any other code is a crash.
  `run` returns a refused start through its handle as a `StartRefused`, and
  `exit_when_api_fails` exits with its code. Readiness: `GET /health` answers once the API
  listener is bound, the last step of `run`. The admin credential comes from the environment
  (`AD4M_ADMIN_CREDENTIAL`, or `AD4M_ADMIN_CREDENTIAL_FILE`), never from a file the executor
  writes; a supervisor gives a new one at each start. On Linux `run` sets `RLIMIT_CORE = 0`
  and `PR_SET_DUMPABLE = 0`.
- **Local only.** A method registered `.local_only()` answers only the operator on this
  machine (`Session::is_operator_on_this_machine`: the admin credential, or no token on an
  executor without one, on a loopback listener). The method's guard answers first (403 "Admin
  credential required" for a caller without the credential); the admin credential on a
  network listener gets 403 `local-only`. It is on `agent.unlock`,
  `agent.signSessionStatement`, `identity.rekey`, `identity.custodyStatus`,
  `identity.inboxSealed`, `identity.prepareDevice`, `identity.endPrepared`, `identity.inbox`,
  `identity.inboxAck`, `identity.unwrapRecordKey`, `identity.signHolderFact`,
  `identity.acceptJoin`, `identity.cancelJoin`,
  `runtime.quit` and `runtime.restart`, and `runtime.setConfig`
  refuses its `machine` keys the same way (the guard table in `api/AGENTS.md` marks them).
  An operator from a key login is never on this machine, so these refuse it too; it calls
  every other method as the operator, `agent.generate`, `agent.import`, `agent.lock`,
  `runtime.exportData` and `runtime.importData` included (a remote operator may move the
  whole data folder).
  An executor on `--localhost false` without TLS has no loopback listener, so these calls
  answer on no listener there.
- **Prolog is off.** `prolog_service::PROLOG_MODE` is `Disabled`; Prolog query paths return empty.
  Subject classes, flows and model queries run on SHACL + SPARQL (`perspectives/model_query`).
- **Classes are registered with `perspective.registerShapes`** (`perspective_instance/shapes.rs`):
  one call for all of an app's shapes, matched by target class IRI, idempotent (an unchanged
  shape writes nothing), answered once the shape cache holds the new shapes. `perspective.shapes`
  reads them back with a hash of each shape's canonical JSON. Details in `perspectives/AGENTS.md`.
- **Tokio vs std locks** are both used; check the import before assuming `.lock()` is async.
- **JS ↔ Rust bridge**: `#[op2]` extensions in `js_core/*_extension.rs`, `holochain_service/`,
  `runtime_service/`; JS side in the sibling `.js` file and `js_core/host.js`. Every Language
  runtime gets every one of these extensions, so third-party language code reaches every op: an op
  that signs must take the call's agent token (`#[cppgc] call: Option<&CallAgent>`, passed by
  `caller()` in `agent_extension.js`) and sign as `agent_of(call)?`, never as the main agent
  directly: calls into one language overlap, so the agent travels with the call, not the thread
  (`js_core/agent_extension.rs`, "The agent a call acts as"). No token means no agent: the op
  refuses. Host code that enters language JS goes through the token machinery
  (`__ad4mRunCall` via `LanguageRuntime::execute_as_host` for scripts, `__ad4mEnterCallAgent`
  via `JsCore::load_module_from_source` for the bundle's `mod_evaluate`), never a bare `execute`. The one
  other kind of JS runtime is a tool bundle's (`tool_bundles/sandbox.rs`), and it gets none of
  them: only its own `tool_bundle_host` extension. Never register a `js_core` extension there.
  Languages are called by building JS source strings and evaluating them (`languages/mod.rs`).
- **Agents and sessions**: an executor hosts N agents, and **an agent is its DID**.
  `AgentContext` (`agent/mod.rs`) is `main_agent()` (agent #0, `is_main_agent()`) or
  `managed(did)` (`managed_did()`). An email is only the optional login name of the user account that owns a managed
  agent (`users.did` is the primary key, `users.email` is nullable and unique): it resolves to the DID once, where a caller names an address (a capability request, the language host's `*ForUser(email)` ops) via
  `AgentService::did_for_email` / `managed_agent_for_email`. The operator's `user.*` calls and `runtime.computeLog { userDid }` name the user by DID, so an account with no email is reachable. Code that needs an address (hosting info) looks it up with `AgentService::email_for_did` and handles `None`; the profile directory is named by the email, else by the DID with `:` as `_` (`profile_dir_name`). A wallet that cannot rename keys (a shared wallet) names a managed key by email, so it refuses an account with none.
  `agent/session.rs` opens one `Session` per connection: `Principal::Operator` (the admin
  credential: the executor's administrator role, not an agent), `Principal::Agent(AgentContext)`
  (a grant on the main agent or on a managed agent, by DID), or `Principal::Anonymous`.
  Capabilities, the grant and the agent's DID are `Session` fields. Read identity with
  `acts_as()` / `acts_as_did()` / `managed_did()` / `is_operator()`; never decode the token
  again. Any signing/DID/billing path takes the `AgentContext` explicitly.
- **Grants** (`agent/grants.rs`, table `grants` in `db/grants.rs`) are the one allowlist of
  tokens: a token (id = its `nonce`) opens a session only while its grant exists, is active and
  has not expired, and the session's capabilities are the grant's (tokens carry `iss, aud, iat,
  exp, nonce, sub` only). A grant names its agent by `agent_did` (`NULL` = the main agent); a
  token's `sub` must name the same agent: none for the main agent, the DID for a managed agent.
  Both mint paths go through `grants::mint`: the app capability flow (a grant on the main agent)
  and a key login (`user.loginWithKey`, an auto-approved grant on that user's agent). The admin credential is no
  token. Revoking or removing a grant cancels its `ended` token, which every socket of the
  session watches through `Session::ended()`. Start-up drops expired rows. The app registry of
  executors before grants (`apps_data.json`) is not read: no migration exists. Tests mint with
  `test_utils::granted_token(auth)`; a token signed without a grant is refused.
- **Key sessions** (`identity/key_login.rs`, `grants::mint_key_grant`): a login signed by a
  person's device key (`user.sessionChallenge`, `user.loginWithKey`; the statement names the
  origin it was signed for, accepted only from `public_origins` or, without them on a
  loopback-only listener, this executor's own loopback origins; a network listener with
  `public_origins` unset accepts no audience: `src/identity/AGENTS.md`) mints a grant bound to that
  key (`KeyBinding`: the `did:scid`, the multikey, its key id; columns `scid`, `signing_key`,
  `key_id`, `head_seq`, `checked_at`) for one hour. Its role (`GrantRole`, column `role`) is
  `Operator` for the operator record's identity (`Session::open` opens `Principal::Operator`,
  `OperatorSource::Key`, within the grant) or `Agent` on the local agent that speaks for the
  identity. Its expiry is atomic: `user.renewSession` moves it and `Session::over` follows it,
  so open sockets stay open. `Grants::revoke_key` ends a key's grants on the key-log cache's
  `VerdictChange` and on the 5-minute re-check, which reads the store whatever the cache's
  age, so a revocation the change missed ends its sessions within 5 minutes (it also ends
  grants whose key could not be read for an hour). A definitive invalid verdict of the re-check (the
  store's, or the cache's) goes through `revoke_key` too, so a grant made while the read was
  pending ends with it; outage grace and the selected-agent check end grants one by one.
  `checked_at` is the time recorded for the last successful read. Login stamps the admission
  verdict's `SessionKey::checked_at` (taken before the waits on the chains lock). A live
  renewal and a periodic re-check record the caller's `now`. A renewal the cache admits keeps
  the grant's existing `checked_at`. A renewal on the cached log checks the grace again at the commit,
  after its last wait (the agent's lookup included). The outage fallback of the re-check judges the grace the same way: after the agents' lookups, and in the same step as the end (`Grants::end_if`, under the lock `Grants::renew` publishes under): a renewal that races the end is refused (`NotFound`), never published on an ended grant. A failed clear of a pending write's note queues the op again and starts the retry loop. `user.logout` ends any grant. `user.endAllSessions` from a key session ends that identity's key sessions and needs no capability; ending a managed agent's password logins and approved apps needs `agent/UPDATE`. A grant `agent.generateJwt` mints on an approval a
  key-bound session made inherits that session's binding as it is at the redemption, delegated (`KeyBinding::delegated`,
  column `delegated`): `revoke_key` and `revoke_identity` reach it, but it is no key session —
  `Session::key_binding()`, `user.renewSession`, `end_all_sessions` and the renewal-challenge
  slot treat it as any other grant. An approval still waiting for its code is no grant yet, so
  it carries the approving session's binding and grant id (`pending::Approval`): `revoke_key`,
  `revoke_identity` and `revoke_agent_except` first drop the approvals they would end
  (`PendingRequests::drop_*`, same selection as the grants, `keep`/`before` on the approval's
  time), under the lock a redemption mints under: a redemption lands before (its grant is
  in the selection) or finds no request, or finds its approving grant ended. The selection takes
  expired grants too: a renewal writes its later expiry before it publishes it, so a grant
  whose old expiry passed is still ended, and the renewal then finds it ended. `generate_capability_token` also refuses an
  approval whose session's grant no longer holds. An approval from a session with no key binding (the admin credential) carries none and stays. An approval from a key-bound session, a key-login operator included, carries that binding and drops with the grant.
- **Web key login** (`identity/connect.rs`): a statement with `client: web` answers a one-time
  code (60 s, single use, bound to a PKCE S256 `codeChallenge`), and `user.redeemCode` gives the
  session for the verifier. A web login never holds the operator role; no app registry is read:
  `src/identity/AGENTS.md`.
- **Managed agents' wallet keys** are named by the DID (`KEY_NAME_MAIN` for the main agent):
  `AgentService::create_managed_agent_key` creates one under its DID,
  `AgentService::wallet_key_for_did` finds it (cached). A shared wallet cannot name keys, so there
  the key sits under the user's email and counts only if it derives the DID. No migration from
  email-named keys exists: data from before D16 is not supported.
- **Billing** is per agent: `billing::bill_compute(agent_did, ..)`, `compute_log.agent_did`,
  `payment_requests.agent_did`. Credits stay on the user's `users` row, reached by
  DID (`get_agent_credits`, `deduct_credits_and_log`).
- **Capabilities**: every WS method declares a guard where it registers (`api/guards.rs`); the
  dispatcher checks its capability (`agent/capabilities/defs.rs`) and ownership rule before the
  handler runs. A handler calls `ctx.require(&X_CAPABILITY)` only for a check its guard does not
  make; `Session::may` answers the same question as a `bool`. MCP tools check via
  `Ad4mMcpHandler::get_*_perspective`.
- **Per-agent objects**: a session reaches only its agent's; the operator reaches all.
  Perspectives are owned by DID (`owners`; none = the main agent), AI tasks by DID
  (`tasks.agent_did`; `NULL` = the main agent), grants and capability requests by their agent's
  DID. A WS method that names one declares `Guard::Owns` (`api/AGENTS.md`); missing and not
  yours are both 404. The capability check alone does not
  separate users: user tokens hold wildcard perspective, neighbourhood and AI capabilities.
- **Capability requests** (#1399, executor side): `agent.requestCapability(authInfo, agent?)`
  names a target agent (a managed agent's DID, or its user's email, resolved to the DID at once; absent = the main agent) and records a
  `PendingRequest` in memory only (`agent/capabilities/pending.rs`: never on disk, anonymous
  callers create them; 1024 at most, unapproved evicted first). The approval request event goes to
  the target agent's DID with `AGENT_PERMIT`. `agent.permitCapability` (the operator, or a
  session acting as the target managed agent) approves it, possibly with fewer capabilities, and
  gets a six-digit code (a `Secret`). `agent.generateJwt` redeems the code once, in one locked
  step: the grant is minted on the target agent with the approved capabilities capped at that
  agent's own (`grant_caps_for`); a failed mint leaves the request approved and redeemable. Five
  wrong codes delete a request; it lives 10 minutes (main agent) or 24 hours (managed agent),
  restarted at approval. No request is approved at the request: the app name and domain are
  whatever the (anonymous) caller declares, so they never grant anything. Only a six-digit code
  approves or redeems (`pending::is_code`); the empty code is refused before any comparison.
  The request flow is in `api/AGENTS.md`.
- **Secrets** (`secret.rs`): credentials are `Secret`s (no `Serialize`): the admin credential,
  AI provider keys (results carry `hasApiKey`), webhook credentials (`hasWebhookAuth`) and
  capability codes. `api/tests/secret_leak_tests.rs` calls every read method as each principal
  and fails if a seeded secret reaches a reply or an event; a new read method needing parameters
  gets them in its `params` table.
- **Notifications** post perspective data to any webhook URL. Their grant, update and delivery
  rules live in `runtime_service/notification_access.rs`: a notification fires only when granted
  and its owner may read the perspective. The owner is a DID (`owner_did`: a managed user's, or the
  main agent's), never an email; operator sessions act as the main agent. `runtime_ws.rs` refuses
  perspectives the owner cannot read; `events_ws.rs` sends `notification-triggered` only to sessions
  with the owner's DID that may query the notification's perspective. `Ad4mDb::migrate_notification_owners` (run at startup once the agent loads)
  moves rows of older executors from `user_email` to `owner_did`.
- **Keystore**: the `keystore` field of `agent.json` holds every local key, the main agent's and
  each managed user's (`wallet.rs`: Argon2id + XChaCha20-Poly1305, fresh salt and nonce per write).
  The first unlock of a legacy keystore rewrites the file and keeps `agent.json.legacy` until an
  unlock opens `agent.json` directly (`AgentService::unlock`). Meanwhile every save writes
  `keystoreFingerprint` (the saved keys) into `agent.json`, and the fallback to the backup runs
  only while the backup holds exactly those keys. Write the agent file only through
  `AgentService::save` / `try_save`.
- **Identity** (`identity/`): an agent's device key (the wallet key) may speak
  for a `did:scid` whose log lists it; the 12 words never reach the executor and the master key
  rests in none (apps hold them through `ad4m-identity-client`; a master key sealed to the
  desktop app's computer is sealed to its custody service's own key, which the custody service
  reads still sealed through `identity.inboxSealed`: the executor never opens it). The configured store's logs come through the
  agent language (`Capability::Identity*`, refused on any other language); a DID URL's foreign
  `src` is read by the executor itself (`identity/src_fetch.rs`, public addresses only at
  connect). The configured store's logs are kept after `fold` in `KelCache`; a foreign `src`
  log is folded in memory only, never stored, and a conflict it shows is reported in the
  resolution metadata (`coasys:skipped`), never recorded as a fork. A head counts only under a key of the
  config's `identity.storeKeys`, authorship reads a log only up to that head, and
  `identity.storeUrl` and `identity.storeKeys` become the agent language's `storeUrl` and
  `storeKeys` settings at every start (unset removes them; with neither set, the store and
  keys are the bootstrap seed's `identityStore` (the compiled-in `seeds/development.json` names
  `https://store-dev.coasys.app` and `"network": "development"`, the seed's JSON key for its universe; a staging release seals the
  default with `scripts/universe-seed.cjs staging`, a production release
  with `scripts/universe-seed.cjs production` to `store.coasys.id` and `production`,
  and a production executor refuses a store from config, and every executor a seed of another
  universe; a seed with no `network` key does not parse and is refused. Each universe has its own default data folder
  (`~/.ad4m` production, `~/.ad4m-staging`, `~/.ad4m-dev`, `~/.ad4m-local`: `utils::ad4m_data_directory`, from
  `Universe::folder_suffix`), so a hand-built executor never touches the installed apps'
  (`ad4m_ldk::universe::Universe`, checked by `runtime_service::check_seed`); every seed names
  its store, and without one there is no store; a
  `storeUrl` without `storeKeys` has no key; without a key the executor warns at start: no
  `did:scid` record verifies). A different event at a held seq that holds on the prefix
  records a fork, keeps the history and fires `identity-fork`; a store answering a shorter log
  is behind (or an unverified conflict), records nothing, and the cache answers.
  `ad4m-executor init --operator <did:scid>` records the operator (`operator_record`, never
  replaced by `init`); `identity.claimOffer` claims with the wallet key of the calling agent
  (the operator for the main agent, or a managed user) and refuses `already-linked` there, and
  `no-operator` / `first-link` for the main agent, inside `ClaimService::claim`. `agent.status` and `agent.get` gain `identity`; `did` stays the
  device `did:key`. `identity.resolve` (`identity/resolver.rs`) answers a DID Core resolution
  result for a `did:scid:coasys:1` DID URL or a device `did:key`; a URL's `src` must name a
  public HTTPS host unless `identity.allowPrivateSrc` is set. `identity.rekey` (local only, or
  `ad4m-executor rekey`) gives the main agent a new wallet key and moves the places that hold
  its DID (`identity/rekey.rs`); tokens signed with the old key stop working. A perspective
  that is not open at the time keeps the retired DID as owner until a later unlock moves it.
  `identity.custodyStatus`, `identity.inboxSealed` and `identity.signHolderFact` are the custody channel
  (`identity/custody.rs`): only the custody credential (a session with
  `Principal::Custody`) on a loopback listener opens it, never the admin credential,
  which an app's window may hold. The custody credential is no operator: off a loopback
  listener `Session::open` answers it as any wrong token, and it reaches only `custody::CUSTODY_METHODS`. With the
  channel on, `identity.inboxAck` is the custody service's alone too. The credential arrives as the first line of stdin
  (`config::read_custody_credential`, read by `ad4m-executor run` before anything else reads
  stdin; `--watch-stdin` then reads on from the same buffered `Stdin`), never from the
  environment or a flag: both are files another process, or the admin credential's host file
  reads, can open (`/proc/<pid>/environ`, `/proc/<pid>/cmdline`). `AD4M_CUSTODY_CREDENTIAL`
  (or `_FILE`) set refuses the start, exit 78. Do not add another way in. The device inbox (`identity/inbox.rs`): the main agent's joined
  inbox is read at start, unlock, binding and every 15 minutes; an executor with the custody
  channel keeps each message, unopened, for `identity.inboxSealed` (the device key's `enc` is
  the custody service's own key: a claim with `canKeepMaster` carries it, and only the custody
  credential passes it); every other executor deletes each message unopened. `identity.prepareDevice` (and `ad4m-executor link-code`) shows a device string and
  claims the ticket a holder pushes to its pre-join inbox (`link-ticket`); `identity.endPrepared`
  ends that read and cancels its claims here (Cancel on the code screen; the store is not
  told); the private record
  and the request box pass through `identity/record.rs`.

- **The SFU media loop has no tick** (`sfu/server.rs`, `SfuServer::event_loop`). A packet,
  a command, a due timer or written media drives only the peers it touches: the loop keeps a
  `to_poll` set, and polls each peer in it until str0m returns `Output::Timeout`
  (recorded in `PeerTimers`). A packet finds its peer through `PeerRoutes`, a
  `(local, remote)` address map that is only a hint: the peer it names must still `accepts`
  the packet, else the peers are searched. The loop sleeps until the earliest of the peers'
  str0m timeouts, `LayerSelector::next_wake`, and `SfuPeer::next_sweep_at` (offer resend,
  establishment window, disconnect grace); with none it waits for a packet or a command.
  New code that gives a peer's `Rtc` an input outside those paths must add the peer to
  `to_poll`. A wake for another peer does not poll it: its output waits for its own next
  input or recorded timeout, and with neither it waits forever. A new time-based sweep over
  peers needs its deadline in `next_sweep_at`.

## Do / don't

- Don't add to `perspective_instance.rs`, `db.rs`, `languages/mod.rs`, `ai_service/mod.rs`: they are
  being split (spec items 3, 4, 9). Put new code in a new file with its own `impl` block.
- New directory ⇒ add an `AGENTS.md` (≤ 40 lines: purpose, files, entry points, invariants,
  "do not"). No `CLAUDE.md` (see the root `AGENTS.md`).
- Mechanical moves and behaviour changes in separate commits.
- A transaction of `Ad4mDb` begins with `db::begin_write` (immediate), never `unchecked_transaction`:
  the key-log cache writes `ad4m_db.sqlite` through connections of its own, and a deferred
  read-then-write transaction fails at once with `database is locked` while one of them commits.

## Lib-test prerequisites and target dirs

- On a fresh checkout, lib tests do not compile until two build outputs exist,
  in this order. First run `pnpm build-dapp` at the repo root: it produces
  `rust-executor/dapp/dist`, which `dapp_server.rs` embeds with `include_dir!`.
  Then run `rust-executor/scripts/build-deno-snapshot.sh` (the same as
  `pnpm build` here): it compiles the executor lib, so it needs `dapp/dist`.
- A gate uses its own `CARGO_TARGET_DIR` per worktree. A shared one can run a
  stale test binary.
- `bootstrap-languages` builds ignore `CARGO_TARGET_DIR`. Run them with
  `env -u CARGO_TARGET_DIR`.
