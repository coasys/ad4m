# db/ — agent guide

Child modules of `db.rs` (`crate::db`). `db.rs` is being split: new SQL goes in a file here
with its own `impl Ad4mDb` block. Child modules can use the private `conn` field and
`Ad4mDb::new`.

## Files

| File | Content |
|---|---|
| `rekey.rs` | The rows `identity.rekey` moves to the main agent's new DID: notification owners, the flow bookkeeping (`flow_replica_state`, `flow_fired_mark`), the tasks, AI sessions, compute log and payment requests owned by DID (also a tenant's rejoin); and the claims the old key made, which it forgets |
| `grants.rs` | The `grants` table: one row per token the executor issued, read by `agent::grants`; plus `pending_grant_writes`, the durable notes of the end-of-grant journal (see `agent::grants`' module doc): one pending op per grant id, `delete` outranking `revoke` in the note and the in-memory map alike — a revoke never downgrades a pending delete (`note_pending_grant_writes`'s upsert keeps a `delete` over a `revoke`). A grant is ended in memory before any persistence attempt; each pass writes the note, then the grant's own change, then clears the note — the note is cleared only when that op or a stronger one landed (`clear_pending_grant_writes` takes the landed op, so a landed revoke drops no `delete` note), and the pass retries the note's insert as well as the write. `agent::grants::load` ends every grant with a note and drives the ops again. Only a crash between the in-memory end and the first landed note loses the end |
| `endpoints.rs` | The `ai_endpoints` table (AI model servers: URL, key, protocol, capabilities, health). A model (`models`: `id, name, type, endpoint_id, remote_model, native_tools`) names its endpoint; `add_model` refuses an endpoint that does not exist and gives the endpoint the model type's capability. `ai_service::endpoints` calls them through `db_backend()` |
| `model_migration.rs` | The one-time move of a `models` table with `api_*` / `local_*` columns: each API model gets the endpoint with its protocol, URL and key (one is created, named by the host), each local model is deleted with one warning line (and its default), the table is rebuilt, `model_status` dropped. An import of an old export goes through the same linking. Runs only inside `Ad4mDb` (startup, import) |
| `tasks.rs` | Owner-scoped reads of the `tasks` table: `get_task_owner`, `get_tasks_owned_by` |
| `commit_batches.rs` | A queued `perspective_diff` row committed in batches under a byte cap: `split_off_commit_batch` (removals first, re-exported as `crate::db::split_off_commit_batch`), `commit_batches` (all of a diff's batches in one pass: the fallback push, and the rows the attach after a publish queues), `replace_pending_diff` (the row keeps only the part not committed yet); and the test seam `execute_batch` |
| `link_rows.rs` | The `link_rows` table: the SQLite mirror of a perspective's live links the web executor restores into `SparqlStore` on boot (`perspectives::link_rows` drives it). `LinkRow`/`LinkRowKey` (row identity: author, timestamp, source, target, predicate normalised as the store keeps it), `add_many_links`, `apply_link_rows` (shared-diff rows), `replace_link_rows`, `get_link_rows`. All writes under `begin_write` |
| `identity.rs` | `operator_record`, `identity_agents`, `identity_joins` (created in `Ad4mDb::new`; its `accept` column, added to an older table on open, holds a claim for `identity.acceptJoin` and marks it cancelled; `add_join` writes a claim's row once and never replaces it, so a repeated claim keeps the decision), read by `identity/`. The operator record functions also take a bare connection for `ad4m-executor init --operator`, which runs before any executor. The key logs and `identity_heads`/`identity_fork_signers` are `identity::cache::KelCache`'s own connection to the same file |

Task CRUD (`add_task`, `get_task`, `get_tasks`, `update_task`, `remove_task`) still lives in
`db.rs`, and so do the migrations of the tables it creates. A table module may own the
migration of its table (`add_key_login_columns` in `db/grants.rs`): look there first for that
table, and add a new migration in the module that owns the table.

## Executor code reaches the database through `DbBackend`

`crate::db_backend::db_backend()` is the executor's database. Executor code calls its methods,
never `Ad4mDb` directly: `Ad4mDb::with_global_instance` is `#[cfg(test)]`.

- A new `Ad4mDb` method that executor code calls gets one line in `ad4m_db_methods!` in
  `db_backend.rs`, with the same name, arguments and result. `LocalDb` and `SharedDb` get it
  from that line.
- `SharedDb` (shared mode) runs every domain method on the executor's own SQLite database.
  Only the key-value methods (`get`, `list`, `upsert`, `delete`) reach the platform Worker:
  the users and perspective metadata that executors share, under `shared:platform`. A shared
  user is the record `users/<did>` plus the index `user_emails/<email>` -> `{did}` (an account
  with no email has no index entry).
- `users` is keyed by `did`; `email` and `password_hash` are nullable. A table keyed by the old
  `username` is rebuilt at open (`rebuild_users_keyed_by_did`): the username becomes the email,
  a row with no DID is dropped.
- A check that must hold under the same lock as a write (a flag read, then a write) is one
  trait method, which runs both in one `on_ad4m_db` call: see
  `record_flow_replica_pass_unless_torn_down`. Two trait calls take the lock twice.
- A database that is not open is an error from every domain method, not a panic.

## Invariants

- `tasks.agent_did` is the DID of the managed agent whose session created the task (D16).
  `NULL` is a task of the main agent: admin credential, app token on the main agent, the
  executor's own interpretation tasks, and rows from before the column existed.
- A session reaches only its agent's tasks (`Guard::Owns { owner: Task }` in
  `api/guards.rs`; `ai.tasks` lists them): a user its own, a grant on the main agent the
  operator tasks. The operator reaches every task. Another agent's task is 404.
- Executor code that looks a task up by name reads operator tasks only
  (`get_tasks_owned_by(None)`). Otherwise a user can create a task under that name first and
  have it used for every user.
- `update_task` never writes `agent_did`: a rewrite keeps the owner. Export and import carry
  it, so a restore keeps each task's owner.

## Do not

- Add a column without a migration: an `alter_add_column` in `Ad4mDb::new`, or the
  table module's own migration that appends the columns last in one transaction (as
  `add_key_login_columns` in `db/grants.rs` does), so `SELECT *` positions match on
  fresh and migrated tables.
- Make a `SharedDb` domain method fail because the Worker does not serve it. A shared-mode
  executor serves it from SQLite.
