# Executor data

The executor keeps all its state under one **app data path** (default `~/.ad4m`). It holds the agent file with the encrypted keystore, one SQLite database (`ad4m_db.sqlite`), one Oxigraph store per perspective, the installed languages, and the Holochain conductor's data. In **hosted mode** the wallet, and the users and perspective metadata that executors share, come from a **hosting service** over HTTP (`SharedWallet`, `SharedDb`); every other table stays in the executor's SQLite database, and the executor backs up perspective stores as snapshots.

**Why:** All state sits under one directory, so moving or backing up an executor is a copy of one folder. Hosted mode lets several executors of one hosting service share keys, users and perspective metadata.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

| Path (under app data path) | Content | Written by |
|---|---|---|
| `ad4m/agent.json` | `AgentStore` ([agent/mod.rs](../../../rust-executor/src/agent/mod.rs)): main DID, DID document, signing key id, encrypted keystore (all agents' keys on a local wallet; an empty string in hosted mode, where `SharedWallet` keeps the default `export` and the keys stay with the hosting service, [wallet.rs](../../../rust-executor/src/wallet.rs)), main profile | `AgentService::try_save` ([agent/mod.rs](../../../rust-executor/src/agent/mod.rs)) |
| `ad4m/agent.json.legacy` | backup of a legacy-format keystore, until the next direct unlock | `AgentService::unlock` |
| `ad4m/agentProfile.json` | main agent profile (read first if present) | `AgentService::store_agent_profile` |
| `ad4m/users/<email>/profile.json` | managed agent profile | `AgentService::store_managed_agent_profile` |
| `ad4m_db.sqlite` | `Ad4mDb`: perspective handles, diffs, users, grants, settings, trusted agents, friends, entanglement proofs, notifications, AI endpoints, models, tasks and sessions, billing, email codes, identity rows; and the key-log cache | `Ad4mDb`; the cache: `identity::cache` |
| `executor.lock` | the lock that lets one executor at a time use the folder | `exit::DataFolderLock` ([exit.rs](../../../rust-executor/src/exit.rs)) |
| `executor-port` | the cleartext API port the process bound, including when the configured port was 0 | `api::start_server` after the listener binds ([api/mod.rs](../../../rust-executor/src/api/mod.rs)); the UI launcher writes the same file |
| `perspectives/<uuid>/` | Oxigraph (RocksDB) store of one perspective | see [Oxigraph store](../../perspectives/links/oxigraph-store.md) |
| `ad4m/languages/` | installed language bundles and settings | see [Installing languages](../../languages/runtime/installing/README.md) |
| `ad4m/h/c` | Holochain conductor data (its `data_root_path`) | Holochain service |
| `mainnet_seed.seed` | bootstrap seed (system language addresses) | `ad4m-executor init` ([init.rs](../../../rust-executor/src/init.rs)) |

Some files sit under `<app_data>/ad4m/`, others directly under `<app_data>/`. Trusted agents, friends, known link languages, the outbox and entanglement proofs are executor-wide tables with no agent column ([db.rs](../../../rust-executor/src/db.rs)). They belong to the main agent; managed agents have none of these lists.

`ad4m-executor init --reset` empties the folder (`init::reset_data_folder`). The sequence:

1. The target is canonicalized before anything is created. A folder that does not exist yet resolves as its canonical existing ancestor plus the missing tail.
2. The folder's entries are checked for executor state and for symlinks at marker names.
3. `executor.lock` is taken (`exit::DataFolderLock`). It stays held through the wipe, the `init` and the operator record after it — a `run` never starts on a half-initialized folder.
4. The locked folder is re-canonicalized. It must still resolve to the checked target.
5. Every entry but `executor.lock` is removed. The folder itself and the lock file stay.
6. `init` writes `last-seen-version` and `mainnet_seed.seed`. The next `run` starts with no agent. A `--network-bootstrap-seed` is read before the wipe and staged at `mainnet_seed.seed` after it, so `init` consumes the captured bytes even when the seed's path was inside the folder.

The reset refuses:

- a target that does not exist yet and is spelled with a `..` component;
- a canonical target that is the filesystem root or a well-known parent directory (home, config, data);
- a canonical target that is not valid UTF-8 — `init` would get a lossy spelling of it;
- a non-empty folder that shows no executor state of its own — `executor.lock` alone does not count: a folder holding only it skips this check and resets; evidence is `ad4m_db.sqlite` or two of the files `init`/`run` write only at this root; a folder merely containing an `ad4m` child does not qualify;
- a marker name held by a symlink, `executor.lock` included;
- a folder whose lock another executor holds;
- a locked folder that re-canonicalizes to anything but the checked target;
- an `AD4M_HOSTING_SESSION` resolving inside the folder — the login cleanup after the wipe removes what the session names, its parent resolved before the wipe so a deleted link directory still reaches the real file; whatever resolves to the `executor.lock` the reset holds is skipped by file identity, never unlinked;
- an `AD4M_HOSTING_SESSION` that names no file — a trailing separator or a final `.`/`..` component is refused, never normalized.

A refusal before the lock is taken keeps no trace, not even an `executor.lock`; one at or past it can leave the file (a busy folder's lock is the running executor's own).

Hosted mode (`wallet_backend = "shared"`, `db_backend = "shared"`):

1. `SharedWallet` fetches key material from `wallet_backend_url` with `internal_api_token`.
2. `SharedDb` sends only the key-value methods (`get`, `list`, `upsert`, `delete`) to the hosting service: users and perspective metadata under the fixed namespace `shared:platform`. It runs every other method on the executor's SQLite database, as `LocalDb` does. A user created on one executor is imported on first login to another (`import_user_from_shared_db`). `perspective.all` loads the perspectives that other executors created (`rehydrate_perspective_from_backend`).
3. `perspective_snapshot` restores perspective stores at start and backs them up every `snapshot_interval_secs`.
4. `run()` panics if `internal_api_token` equals `admin_credential`.

Web executor (wasm32, in a page's dedicated Worker):

| Data | Where | Survives a reload |
|---|---|---|
| agent file, profiles (`rt::fs`) | an in-memory map, written through to the page's file store: IndexedDB database `ad4m-web` in a browser, a directory on Node | yes, when a store is given and after `await flush()`: a write not yet flushed can be lost |
| SQLite (`Ad4mDb`: settings, AI endpoints with API keys, perspective records, pending diffs; the KelCache is stubbed on wasm) | the backend recorded at `/ad4m-web/db-backend`, else the first that works: OPFS SAHPool, a snapshot file in the file store, `:memory:`. Unencrypted at rest, `ai_endpoints.api_key` included | yes, except `memory` |
| perspective links | SQLite `link` rows (the durable copy); in-memory Oxigraph is the index rebuilt from them at boot | yes, with SQLite |

1. Before `boot`, the Worker calls `restore_files(store)`: every stored file goes into `rt::fs`'s map, and the store is attached. The browser Worker reads the store once at start for `agent.peek` only; the restore loads it again after the storage lock is held, so it sees the previous owner's last flush.
2. `boot` reads a restored agent file in (`AgentService::load`). The agent is locked: its keystore opens only with `agent.unlock(passphrase)`.
3. Each `rt::fs::write` updates the map and starts the store's `put` at once, so the store sees writes in call order. Reads use only the map. `files.flush` (a worker op) waits until no put is unsettled and reports the first failed one. Only after `await flush()` resolves do the files survive a reload. On Node the directory is 0700 and its files 0600, as native.
4. The page asks `navigator.storage.persist()`; `startWebExecutor` returns the answer as `persistent`.
5. After the files and before `boot`, the Worker calls `open_storage(persist)` (`web::db`). It installs the chosen VFS as SQLite's default, so `Ad4mDb`'s own `Connection::open` uses it. OPFS commits are synchronous (~2 ms each: batch hot writes in one transaction). The file-store snapshot is written a second after a change and on `files.flush`, which waits for the store and fails if the put failed; a failed snapshot is written again. There is no IndexedDB VFS: `relaxed-idb` has no single-owner guard and no commit barrier. The first persistent choice is recorded in the file store, and later boots reopen it, so OPFS appearing later does not hide a file-store database.
6. One Worker owns the OPFS database. When the recorded OPFS is missing (a context without OPFS), `open_storage` fails at once and the boot ends: never a second copy in the file store, and never an empty `memory` database in its place. When OPFS exists but the pool does not install (another Worker still holds its handles), `open_storage` retries for 10 s and then fails, so the boot ends with that reason: never a second copy, and never an empty `memory` database that would serve and lose writes beside the real one. `startTabExecutor` (`web-executor/js/multitab.ts`) keeps that one owner across the tabs of an origin. Each tab asks for one exclusive Web Lock and holds it for its lifetime. Only the tab that holds the lock (the leader) starts the Worker and opens storage. The other tabs (followers) send their sockets' frames over a BroadcastChannel, and the leader opens one Worker connection for each follower socket. On a planned close (`tab.close()`, a `pagehide` that does not keep the page), the leader stops its Worker before it lets go of the lock: the stop flushes the database and the files, waits for the Worker's closed ack, and terminates it; each Worker also holds a storage lock until it is gone, so the next Worker cannot open the store early. That lock is never stolen: a new Worker waits up to 30 s for it, then its boot fails (the executor reports unavailable). A stop quiesces before its last flush: no new connection, frame or worker op is taken, every connection is closed and its in-flight calls answered, and only then is the store written. Past 5 s the writers still running are fenced: none reports success (its op replies an error, its connection closes and its frames are dropped), and the flush keeps what committed. Writers outside any call (a link language's sync) are not tracked; what they commit after the final flush is lost here and comes back from the network. There is one stop per Worker: a takeover's stepdown and the page's planned stop (`files.flush`, `worker.close`) join the same quiesce and flush, so the page terminates the Worker only after it. At `pagehide` the flush is best effort, and a crash or a killed tab lets go of the lock with no stop at all (the file-store snapshot then loses up to its last second). A leader kept in the bfcache or frozen keeps the lock but answers nothing: a follower pings the lock holder (`pingMs`), flags it `unresponsive` after `silentMs` of silence — what Connect's status panel shows — and takes it over after `takeoverMs` or on `tab.takeover()`: `stepdown` on the channel (the Worker's own BroadcastChannel listener makes even a frozen page's Worker flush and close, letting go of the storage lock) and the tab lock stolen (`locks.request` with `steal`). A tab whose lock is stolen while its Worker still boots aborts that Worker and never announces (a leadership generation, checked after every await of the boot). A leader that lost its lock learns it from the stolen request's rejection, or verifies the loss on `locks.query` when its page drains — a stale announce does not depose it — stops its Worker and follows. The next tab gets the lock, boots a Worker that restores from storage, and announces itself with the Worker's build (`version`, `commit`). The follower sockets close with 1012, `Ad4mClient` dials again and sends `events.watch` again, and calls that were in flight fail — a call that never went out is re-issued on the new leader. Live query subscriptions belong to one connection, so a client subscribes again in `onReconnect`.
7. `boot` opens the stored perspectives (`perspectives::open_at_start`), as native `run()` does. `storage.status` (a worker op; `storage` from the browser's `startWebExecutor`) reports the backend and why each earlier one was skipped.
8. Links (A3, `perspectives::link_rows`): after each store write that lands (`write_link_diff`, a peer's diff in `persist_remote_diff`), its links are written to SQLite's `link` table in one transaction, as the store kept them (`SparqlStore::kept_link`): the proof it accepted, the signed target bytes, the status, the `anchor`, and `own` (the write signed that proof; never downgraded while the proof stays). Rows are keyed on the target as Oxigraph normalises it (`target_key`). An import replaces the perspective's rows in one transaction (`link_rows::resync`), keeping `own`. A row write that fails fails the API call (a peer's diff has none) and is latched: the next `files.flush` (and so `terminate`) reports it once; the live store is then ahead of the rows until a restart, where the rows win. Each row also carries the verdict the store last kept for the proof, versioned with the judge that decided it (`VERIFIER_VERSION`), and when the store first received the proof (`received_at`, unix ms: the time a revoke's `since` is judged against). Opening a perspective at boot rebuilds its Oxigraph from the rows (`SparqlStore::reload_rows`): each row's receipt goes back first (`RowReceipt::At`); a legacy row with no stored receipt goes back as "received, time unknown" (`RowReceipt::Unknown`), never as the restart's clock — the judge then applies no `since` rule to it, so a row the store counted keeps `valid` under Rule 5's known order, and an uncounted one is judged on order alone. A row whose verdict this judge wrote is written back with `own` and not judged again at the rebuild, and a row with a missing or stale verdict is judged once more and its new verdict persisted with the row. The rebuilt verdict is not final: the judge's inputs (the signer's key log) change while the executor runs and between runs. The boot `Logged` sweep re-judges every link stored with a person on a refreshed log, then every `valid` link stored without one (the KEL cache starts empty, so their signers are discovered through the key index); the re-check's rewrites are mirrored back to the rows. Discovery is bounded (`DISCOVERY_PER_BATCH` unknown signers per page) and a lookup can fail; a counted `valid` row keeps its verdict meanwhile (never `cantCheck`), and its signer goes into the perspective's bounded undiscovered set (`perspectives::undiscovered`), from which each periodic `cantCheck` tick re-checks up to one batch of due signers, retrying a failed one with backoff (immediately twice, then 30 s doubling to 30 min) until it is attributed or answered "no log". The set is in memory; a restart re-derives it from the rows by the same boot sweep, and an overflow fails the sweep so it runs again. The rows are marked migrated so the old rusqlite→SPARQL migration does not read them again as peers' links. On native builds the mirror does nothing: RocksDB is its own durable copy.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/lib.rs](../../../rust-executor/src/lib.rs): data directories, backend choice, `Ad4mDb::init_global_instance`.
- [rust-executor/src/db.rs](../../../rust-executor/src/db.rs) and [db/](../../../rust-executor/src/db): every SQLite table and query (`Ad4mDb`); [db/tasks.rs](../../../rust-executor/src/db/tasks.rs): the owner of each AI task.
- [rust-executor/src/db_backend.rs](../../../rust-executor/src/db_backend.rs): `db_backend()`, the executor's database: executor code calls it, never `Ad4mDb` directly. `DbBackend` has one method per `Ad4mDb` method that executor code calls (`ad4m_db_methods!`) and the key-value methods; `LocalDb`, `SharedDb`. A database that is not open is an error; a lock poisoned by a panic still serves the database (`on_ad4m_db`).
- [rust-executor/src/wallet.rs](../../../rust-executor/src/wallet.rs): `LocalWallet`, `SharedWallet`.
- [rust-executor/src/perspective_snapshot.rs](../../../rust-executor/src/perspective_snapshot.rs): restore and periodic backup.
- [rust-executor/src/db/grants.rs](../../../rust-executor/src/db/grants.rs): the `grants` table ([App grants](../access/app-grants.md)).
- [rust-executor/src/utils.rs](../../../rust-executor/src/utils.rs): `ad4m_data_directory`, `languages_directory`.
- [rust-executor/src/web/fs.rs](../../../rust-executor/src/web/fs.rs): the web executor's files (`restore`, `write`, `flush`); [web-executor/js/file-store.ts](../../../web-executor/js/file-store.ts): the IndexedDB store; [web-executor/js/node-file-store.ts](../../../web-executor/js/node-file-store.ts): the directory store.
- [rust-executor/src/perspectives/link_rows.rs](../../../rust-executor/src/perspectives/link_rows.rs): the web executor's durable links (`mirror`, `resync`, `restore`).
- [web-executor/js/multitab.ts](../../../web-executor/js/multitab.ts): the leader election and the follower relay (`startTab`); `startTabExecutor` in [browser.ts](../../../web-executor/js/browser.ts).
- [rust-executor/src/web/db.rs](../../../rust-executor/src/web/db.rs): where the web executor's SQLite lives (`open_storage`, `open_database`, `flush`).
- [tests/web-executor/e2e/run.mjs](../../../tests/web-executor/e2e/run.mjs) ([scripts/web-executor/e2e.sh](../../../scripts/web-executor/e2e.sh)): the browser build in headless Chromium. A reload keeps the agent and the links on OPFS; a follower tab writes through the leader and takes over with OPFS when the leader closes; a frozen leader is flagged `unresponsive`, taken over, and follows the new leader once its page drains; a second browser context has its own executor.

</details>
