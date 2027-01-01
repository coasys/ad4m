# Executor data

The executor keeps all its state under one **app data path** (default `~/.ad4m`; `~/.ad4m-staging` for a staging build, `~/.ad4m-dev` for a development build: a build runs only its own universe's folder). It holds the agent file with the encrypted keystore, one SQLite database (`ad4m_db.sqlite`), one Oxigraph store per perspective, the installed languages, and the Holochain conductor's data. In **hosted mode** the wallet, and the users and perspective metadata that executors share, come from a **hosting service** over HTTP (`SharedWallet`, `SharedDb`); every other table stays in the executor's SQLite database, and the executor backs up perspective stores as snapshots.

**Why:** All state sits under one directory, so moving or backing up an executor is a copy of one folder. Hosted mode lets several executors of one hosting service share keys, users and perspective metadata.

**Parent:** [Executor](README.md)

<details><summary>How it works</summary>

| Path (under app data path) | Content | Written by |
|---|---|---|
| `ad4m/agent.json` | `AgentStore` ([agent/mod.rs](../../../rust-executor/src/agent/mod.rs)): main DID, DID document, signing key id, encrypted keystore (all agents' keys on a local wallet; an empty string in hosted mode, where `SharedWallet` keeps the default `export` and the keys stay with the hosting service, [wallet.rs](../../../rust-executor/src/wallet.rs)), main profile | `AgentService::try_save` ([agent/mod.rs](../../../rust-executor/src/agent/mod.rs)) |
| `ad4m/agent.json.legacy` | backup of a legacy-format keystore, until the next direct unlock | `AgentService::unlock` |
| `ad4m/agentProfile.json` | main agent profile (read first if present) | `AgentService::store_agent_profile` |
| `ad4m/users/<email>/profile.json` | managed agent profile | `AgentService::store_managed_agent_profile` |
| `ad4m_db.sqlite` | `Ad4mDb`: perspective handles, diffs, users, grants, settings, trusted agents, friends, entanglement proofs, notifications, AI endpoints, models, tasks and sessions, billing, email codes, identity rows, and a host's tenants, invites and policy ([Tenants](tenants.md)); and the key-log cache | `Ad4mDb`; the cache: `identity::cache` |
| `executor.lock` | the lock that lets one executor at a time use the folder | `exit::DataFolderLock` ([exit.rs](../../../rust-executor/src/exit.rs)) |
| `executor-port` | the cleartext API port the process bound, including when the configured port was 0 | `api::start_server` after the listener binds ([api/mod.rs](../../../rust-executor/src/api/mod.rs)); the UI launcher writes the same file. The Rust client's discovery reads this file in the data folder of each universe |
| `perspectives/<uuid>/` | Oxigraph (RocksDB) store of one perspective | see [Oxigraph store](../../perspectives/links/oxigraph-store.md) |
| `ad4m/languages/` | installed language bundles and settings | see [Installing languages](../../languages/runtime/installing/README.md) |
| `ad4m/h/c` | Holochain conductor data (its `data_root_path`) | Holochain service |
| `mainnet_seed.seed` | bootstrap seed (system language addresses); it also stamps the folder's universe, and a build of the other universe, or a folder whose stamp cannot be read, is refused before anything in the folder is changed or opened | `ad4m-executor init` ([init.rs](../../../rust-executor/src/init.rs)); `run` rewrites it when the origin record proves it a stale built-in seed |
| `mainnet_seed.origin` | the seed's provenance: `built-in <seed hash>` or `operator <seed hash>` (`init --bootstrap-seed`). `init` removes the old record before it writes the seed, and writes the new one after it. A stop in between leaves no record, or in `run`'s refresh one bound to an older seed — either proves nothing, and the stale-seed refresh keeps the seed | `ad4m-executor init`, and `run`'s refresh |
| `mainnet_seed.lock` | empty; locked while the seed and its record are written, so `run`'s refresh and an `init` do not overwrite each other | `ad4m-executor init`, and `run`'s refresh |

Some files sit under `<app_data>/ad4m/`, others directly under `<app_data>/`. Trusted agents, friends, known link languages, the outbox and entanglement proofs are executor-wide tables with no agent column ([db.rs](../../../rust-executor/src/db.rs)). They belong to the main agent; managed agents have none of these lists.

`ad4m-executor init --reset` empties the folder (`init::reset_data_folder`). The sequence:

1. The target is canonicalized before anything is created. A folder that does not exist yet resolves as its canonical existing ancestor plus the missing tail.
2. The folder's entries are checked for executor state and for symlinks at marker names.
3. `executor.lock` is taken (`exit::DataFolderLock`). It stays held through the wipe, the `init` and the operator record after it — a `run` never starts on a half-initialized folder.
4. The locked folder is re-canonicalized. It must still resolve to the checked target.
5. Every entry but `executor.lock` is removed. The folder itself and the lock file stay.
6. `init` writes `last-seen-version` and `mainnet_seed.seed`. The next `run` starts with no agent. A `--bootstrap-seed` is read before the wipe and staged at `mainnet_seed.seed` after it, so `init` consumes the captured bytes even when the seed's path was inside the folder.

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
3. `perspective_snapshot` restores perspective stores at start and backs them up every `snapshot_interval_secs`. Both name the snapshot by the DID of the wallet's main key, so a start on an empty folder finds its snapshot before the agent service exists. The snapshot also carries `ad4m/agent.json` and `ad4m/agentProfile.json` (no secret in hosted mode), so the restored folder holds the agent too: the agent service finds it initialised, with the same DID document and profile. An agent file the folder already has is not replaced. The wallet and snapshot requests use blocking HTTP clients: the start-up calls run through `rt::allow_blocking`.
4. `run()` panics if `internal_api_token` equals `admin_credential`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/lib.rs](../../../rust-executor/src/lib.rs): data directories, backend choice, `Ad4mDb::init_global_instance`.
- [rust-executor/src/db.rs](../../../rust-executor/src/db.rs) and [db/](../../../rust-executor/src/db): every SQLite table and query (`Ad4mDb`); [db/tasks.rs](../../../rust-executor/src/db/tasks.rs): the owner of each AI task.
- [rust-executor/src/db_backend.rs](../../../rust-executor/src/db_backend.rs): `db_backend()`, the executor's database: executor code calls it, never `Ad4mDb` directly. `DbBackend` has one method per `Ad4mDb` method that executor code calls (`ad4m_db_methods!`) and the key-value methods; `LocalDb`, `SharedDb`. A database that is not open is an error; a lock poisoned by a panic still serves the database (`on_ad4m_db`).
- [rust-executor/src/wallet.rs](../../../rust-executor/src/wallet.rs): `LocalWallet`, `SharedWallet`.
- [rust-executor/src/perspective_snapshot.rs](../../../rust-executor/src/perspective_snapshot.rs): restore and periodic backup.
- [rust-executor/src/db/grants.rs](../../../rust-executor/src/db/grants.rs): the `grants` table ([App grants](../access/app-grants.md)).
- [rust-executor/src/utils.rs](../../../rust-executor/src/utils.rs): `ad4m_data_directory`, `languages_directory`.

</details>
