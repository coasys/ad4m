use crate::secret::Secret;
use crate::types::{
    AIPromptExamples, AITask, AiCapability, DateTime, Expression, ExpressionProof, Link,
    LinkExpression, Model, ModelType, Notification, PerspectiveDiff, User, UserInfo,
    UserStatistics,
};
use crate::types::{
    EntanglementProof, ImportResult, LinkStatus, ModelInput, NotificationInput,
    PerspectiveExpression, PerspectiveHandle, PerspectiveState, SentMessage,
};
use anyhow::anyhow;
use anyhow::Error as AnyError;
use argon2::{
    password_hash::{rand_core::OsRng, PasswordHash, PasswordHasher, PasswordVerifier, SaltString},
    Argon2,
};
use rusqlite::{params, Connection, OptionalExtension};
use serde::{Deserialize, Serialize};
use serde_json::Value as JsonValue;
use uuid::Uuid;

mod ai_sessions;
mod commit_batches;
mod endpoints;
pub(crate) mod grants;
mod hosting;
mod identity;
mod model_migration;
mod payment_intents;
mod rekey;
mod tasks;
mod unyt_settlements;
pub use commit_batches::{commit_batches, split_off_commit_batch};
pub use endpoints::InvalidEndpoint;
pub use grants::{GrantKeyRow, GrantRow};
pub use hosting::{InviteRow, Promotion, TenantInsert, TenantRow};
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use identity::set_operator_record_if_empty_in;
#[cfg(test)]
pub(crate) use identity::{operator_record_in, FAIL_NEXT_JOIN_CANCEL};
pub use identity::{JoinAccept, JoinAdded, JoinCancel, JoinRow, OperatorRecordRow, OperatorSetBy};
pub use unyt_settlements::UnytSettlement;

#[derive(Serialize, Deserialize)]
struct LinkSchema {
    perspective: String,
    link_expression: JsonValue,
    source: String,
    predicate: String,
    target: String,
    author: String,
    timestamp: String,
    status: String,
}

/// What [`Ad4mDb::leave_perspective_owner`] did.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OwnerLeave {
    /// The perspective is gone or the agent does not own it: nothing changed.
    NotOwner,
    /// The agent was taken out of the owners; others remain.
    Left,
    /// The agent is the only owner: the owners are unchanged, and the caller deletes the
    /// perspective.
    Last,
}

/// The flow-bookkeeping rows of `perspective` on `conn`.
fn delete_flow_rows(conn: &Connection, perspective: &str) -> rusqlite::Result<()> {
    conn.execute(
        "DELETE FROM flow_replica_state WHERE perspective = ?1",
        [perspective],
    )?;
    conn.execute(
        "DELETE FROM flow_fired_mark WHERE perspective = ?1",
        [perspective],
    )?;
    Ok(())
}

/// Every row of perspective `uuid`: the links, the pending diffs, the flow bookkeeping and,
/// last, the handle.
fn delete_perspective_rows(conn: &Connection, uuid: &str) -> rusqlite::Result<()> {
    conn.execute("DELETE FROM link WHERE perspective = ?1", [uuid])?;
    conn.execute("DELETE FROM link_receipt WHERE perspective = ?1", [uuid])?;
    conn.execute(
        "DELETE FROM perspective_diff WHERE perspective = ?1",
        [uuid],
    )?;
    delete_flow_rows(conn, uuid)?;
    conn.execute("DELETE FROM perspective_handle WHERE uuid = ?1", [uuid])?;
    Ok(())
}

#[derive(Serialize, Deserialize)]
struct ExpressionSchema {
    url: String,
    data: JsonValue,
}

pub type Ad4mDbResult<T> = Result<T, AnyError>;

/// `set_default_model` was asked for a model that does not exist or has another type: the
/// caller's mistake, not a database failure, so the API can answer it as a bad request.
#[derive(Debug)]
pub struct InvalidDefaultModel(pub String);

impl std::fmt::Display for InvalidDefaultModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for InvalidDefaultModel {}

/// `add_model` / `update_model` was given a model that names no endpoint, or no model on
/// it: the caller's mistake, a bad request.
#[derive(Debug)]
pub struct InvalidModel(pub String);

impl std::fmt::Display for InvalidModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for InvalidModel {}

/// An update of an endpoint was asked to keep a stored provider key while moving
/// to another base URL. The key goes only to the endpoint it was set for, so the caller
/// sends it again (or an empty key) with the new URL. A caller's mistake: a bad request.
#[derive(Debug)]
pub struct ApiKeyNotResent;

impl std::fmt::Display for ApiKeyNotResent {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(
            "A stored API key goes only to the base URL it was set for, and the base URL \
             changed: send apiKey again (an empty string for none) with the new URL",
        )
    }
}

impl std::error::Error for ApiKeyNotResent {}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PaymentRequest {
    pub id: i64,
    /// The agent that asked to pay: the DID of a managed agent.
    pub agent_did: String,
    pub amount_hot: String,
    pub proposal_action_hash: Option<String>,
    pub status: String,
    pub created_at: String,
    pub completed_at: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ComputeLogEntry {
    pub id: i64,
    /// The agent the entry bills: the DID of a managed agent.
    pub agent_did: String,
    /// The email of the account that owns the agent, when it has one.
    pub email: Option<String>,
    pub timestamp: String,
    pub operation: String,
    pub summary: Option<String>,
    pub cost: f64,
    pub credits_after: f64,
}

/// The `perspective_diff` rows of one perspective, counted without parsing a row.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PendingDiffCounts {
    /// Rows the commit loop still sends.
    pub queued: u64,
    /// The stored length of the queued rows' additions and removals.
    pub queued_bytes: u64,
    /// Rows taken out of the queue after a refusal, never sent again.
    pub parked: u64,
}

/// One `flow_replica_state` row. `current_state` is `None` for a row seeded
/// at mint and not derived yet.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FlowReplicaStateRow {
    pub instance: String,
    pub current_state: Option<String>,
    pub derived_at: Option<String>,
}

/// One agent's `flow_replica_state` row for one instance: the whole primary
/// key, so a single index lookup.
const FLOW_REPLICA_ROW_SQL: &str =
    "SELECT instance, current_state, derived_at FROM flow_replica_state
     WHERE perspective = ?1 AND agent_did = ?2 AND instance = ?3";

/// One agent's rows on a perspective, ordered by instance: all of them
/// (`instances: None`), or the `n` instances bound as `?3…` (`Some(n)`, n > 0).
fn flow_replica_rows_sql(instances: Option<usize>) -> String {
    let narrow = match instances {
        None => String::new(),
        Some(n) => {
            let slots: Vec<String> = (3..3 + n).map(|i| format!("?{i}")).collect();
            format!(" AND instance IN ({})", slots.join(", "))
        }
    };
    format!(
        "SELECT instance, current_state, derived_at FROM flow_replica_state
         WHERE perspective = ?1 AND agent_did = ?2{narrow} ORDER BY instance"
    )
}

fn flow_replica_row(row: &rusqlite::Row) -> rusqlite::Result<FlowReplicaStateRow> {
    Ok(FlowReplicaStateRow {
        instance: row.get(0)?,
        current_state: row.get(1)?,
        derived_at: row.get(2)?,
    })
}

use std::collections::HashSet;
use std::sync::{Arc, Mutex};

/// The `models` columns [`model_from_row`] reads, in its order.
const MODEL_COLUMNS: &str = "id, name, type, endpoint_id, remote_model, native_tools";

/// A `models` row ([`MODEL_COLUMNS`]) as a [`Model`].
fn model_from_row(row: &rusqlite::Row) -> rusqlite::Result<Model> {
    let model_type: String = row.get(2)?;
    Ok(Model {
        id: row.get(0)?,
        name: row.get(1)?,
        model_type: serde_json::from_str(&model_type).map_err(|e| {
            rusqlite::Error::FromSqlConversionFailure(2, rusqlite::types::Type::Text, Box::new(e))
        })?,
        endpoint_id: row.get(3)?,
        remote_model: row.get(4)?,
        native_tools: row.get(5)?,
    })
}

/// A transaction on `conn` that takes the write lock when it begins. The executor's database
/// file is written by other connections too (the key-log cache's), and a deferred transaction
/// that reads first and writes later fails at once with `database is locked` when another
/// connection is about to commit: SQLite does not wait for a lock it could deadlock on. An
/// immediate transaction waits for the other writer up to the busy timeout.
pub(crate) fn begin_write(conn: &Connection) -> rusqlite::Result<rusqlite::Transaction<'_>> {
    rusqlite::Transaction::new_unchecked(conn, rusqlite::TransactionBehavior::Immediate)
}

lazy_static! {
    static ref AD4M_DB_INSTANCE: Arc<Mutex<Option<Ad4mDb>>> = Arc::new(Mutex::new(None));
}

/// Queued diffs, oldest first, as the one diff a receiver can apply in their place.
///
/// A receiver applies a diff's removals, then its additions, and a removal matches
/// one exact link expression ([`link_identity`]). Concatenating the rows would lose
/// their order: `+x` then `-x` would arrive as "remove x, add x" and leave x with
/// every peer. So only the last operation on each expression stays, in queue order
/// and, within a row, removals before additions as the receiver reads a single row:
/// an addition is dropped when a later operation adds or removes it, and a removal
/// (kept otherwise: peers may hold the link from before) when a later one adds or
/// removes it. The links that remain keep their order.
pub fn merge_pending_diffs(diffs: Vec<PerspectiveDiff>) -> PerspectiveDiff {
    let mut seen_later = HashSet::new();
    let mut additions = Vec::new();
    let mut removals = Vec::new();
    // Newest operation first, so each one knows what follows it.
    for diff in diffs.into_iter().rev() {
        for addition in diff.additions.into_iter().rev() {
            if seen_later.insert(link_identity(&addition)) {
                additions.push(addition);
            }
        }
        for removal in diff.removals.into_iter().rev() {
            if seen_later.insert(link_identity(&removal)) {
                removals.push(removal);
            }
        }
    }
    additions.reverse();
    removals.reverse();
    PerspectiveDiff {
        additions,
        removals,
    }
}

/// What a removal matches a link by: author, timestamp, source, predicate, target.
/// The predicate is normalised as the store keeps it: `Some("")` and `None` are
/// one link (`remove_link` matches both against `""`).
pub(crate) fn link_identity(
    link: &LinkExpression,
) -> (String, String, String, Option<String>, String) {
    (
        link.author.clone(),
        link.timestamp.clone(),
        link.data.source.clone(),
        Ad4mDb::normalize_predicate(link.data.predicate.clone()),
        link.data.target.clone(),
    )
}

/// Which link row (phase A3): the link's identity as Oxigraph keys it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkRowKey {
    pub source: String,
    pub predicate: String,
    /// The target as the store normalises it (`sparql_store::canonical_target`).
    pub target_key: String,
    pub author: String,
    pub timestamp: String,
}

/// The receipt time a removed link's proof kept (`link_receipt`): the statement is the
/// proof's `key` and `signature`, first received at `received_at` (unix ms).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkReceipt {
    pub key: String,
    pub signature: String,
    pub received_at: u64,
}

/// A link row (phase A3): the link as the store kept it (its proof, the signed target bytes
/// and its status), keyed on `target_key`, whether the write that stored it signed it, and
/// the verdict the store last kept for it (`<stored>@<verifier version>`, `None` on a row
/// written before verdicts were persisted — a reload judges those again), and when the store
/// first received the link's proof (`received_at`, unix ms; `None` on a row written before
/// rows kept it — a reload restores that as "time unknown", never as the restart's clock).
#[derive(Clone, Debug)]
pub struct LinkRow {
    pub link: LinkExpression,
    pub target_key: String,
    pub own: bool,
    pub verdict: Option<String>,
    pub received_at: Option<u64>,
}

impl LinkRow {
    pub fn key(&self) -> LinkRowKey {
        LinkRowKey {
            source: self.link.data.source.clone(),
            predicate: self.link.data.predicate.clone().unwrap_or_default(),
            target_key: self.target_key.clone(),
            author: self.link.author.clone(),
            timestamp: self.link.timestamp.clone(),
        }
    }
}

pub struct Ad4mDb {
    conn: Connection,
}

impl Ad4mDb {
    pub fn init_global_instance(db_path: &str) -> Ad4mDbResult<()> {
        let mut db_instance = AD4M_DB_INSTANCE.lock().unwrap();
        *db_instance = Some(Ad4mDb::new(db_path)?);
        Ok(())
    }

    pub fn global_instance() -> Arc<Mutex<Option<Ad4mDb>>> {
        AD4M_DB_INSTANCE.clone()
    }

    pub(crate) fn new(db_path: &str) -> Ad4mDbResult<Self> {
        Self::with_connection(Connection::open(db_path)?)
    }

    /// The web executor's database: the global instance on a connection `web::db` opened
    /// (an in-memory one restored from a snapshot, phase A2).
    #[cfg(target_arch = "wasm32")]
    pub(crate) fn init_global_instance_with(conn: Connection) -> Ad4mDbResult<()> {
        let db = Ad4mDb::with_connection(conn)?;
        *AD4M_DB_INSTANCE.lock().unwrap() = Some(db);
        Ok(())
    }

    /// The connection, for the web executor's snapshot (`web::db`) and its tests.
    #[cfg(target_arch = "wasm32")]
    pub fn connection(&self) -> &Connection {
        &self.conn
    }

    /// Creates or migrates the schema on `conn`.
    fn with_connection(conn: Connection) -> Ad4mDbResult<Self> {
        Self::refuse_data_from_before_did_keys(&conn)?;

        // Create tables if they don't exist

        conn.execute(
            "CREATE TABLE IF NOT EXISTS perspective_handle (
                uuid TEXT PRIMARY KEY,
                name TEXT,
                neighbourhood TEXT,
                shared_url TEXT,
                state TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS link (
                id INTEGER PRIMARY KEY,
                perspective TEXT NOT NULL,
                source TEXT NOT NULL,
                predicate TEXT NOT NULL,
                target TEXT NOT NULL,
                author TEXT NOT NULL,
                timestamp TEXT NOT NULL,
                signature TEXT NOT NULL,
                key TEXT NOT NULL,
                status TEXT NOT NULL
             )",
            [],
        )?;
        // Ensure we don't have duplicate link expressions and enforce uniqueness going forward
        conn.execute(
            "DELETE FROM link
             WHERE id NOT IN (
               SELECT MIN(id) FROM link
               GROUP BY perspective, source, predicate, target, author, timestamp
             )",
            [],
        )?;
        conn.execute(
            "CREATE UNIQUE INDEX IF NOT EXISTS link_unique_idx
             ON link (perspective, source, predicate, target, author, timestamp)",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS expression (
                id INTEGER PRIMARY KEY,
                url TEXT NOT NULL UNIQUE,
                data TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS perspective_diff (
                id INTEGER PRIMARY KEY,
                perspective TEXT NOT NULL,
                additions TEXT NOT NULL,
                removals TEXT NOT NULL,
                is_pending BOOLEAN NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS trusted_agent (
                id INTEGER PRIMARY KEY,
                agent TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS known_link_languages (
                id INTEGER PRIMARY KEY,
                language TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS friends (
                id INTEGER PRIMARY KEY,
                friend TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS perspective_link_migration (
                id INTEGER PRIMARY KEY,
                perspective_uuid TEXT NOT NULL UNIQUE,
                migrated_at TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS outbox (
                id INTEGER PRIMARY KEY,
                message TEXT NOT NULL,
                recipient TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS entanglement_proof (
                id INTEGER PRIMARY KEY,
                proof TEXT NOT NULL
             )",
            [],
        )?;

        // Start Generation Here
        conn.execute(
            "CREATE TABLE IF NOT EXISTS notifications (
                id TEXT PRIMARY KEY,
                granted BOOLEAN NOT NULL,
                description TEXT NOT NULL,
                appName TEXT NOT NULL,
                appUrl TEXT NOT NULL,
                appIconPath TEXT,
                trigger TEXT NOT NULL,
                perspective_ids TEXT NOT NULL,
                webhookUrl TEXT NOT NULL,
                webhookAuth TEXT NOT NULL,
                owner_did TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS tasks (
                id TEXT PRIMARY KEY,
                name TEXT NOT NULL,
                model_id TEXT NOT NULL,
                system_prompt TEXT NOT NULL,
                prompt_examples TEXT NOT NULL,
                metadata TEXT NULL,
                created_at TEXT NOT NULL,
                updated_at TEXT NOT NULL,
                agent_did TEXT
             )",
            [],
        )?;

        conn.execute(model_migration::CREATE_MODELS, [])?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS default_models (
                model_type TEXT PRIMARY KEY,
                model_id TEXT NOT NULL
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS users (
                did TEXT PRIMARY KEY,
                email TEXT UNIQUE,
                password_hash TEXT,
                last_seen INTEGER,
                remaining_credits REAL DEFAULT 0,
                hot_wallet_address TEXT,
                free_access BOOLEAN DEFAULT 0
             )",
            [],
        )?;

        conn.execute(
            "CREATE TABLE IF NOT EXISTS settings (
                key TEXT PRIMARY KEY,
                value TEXT NOT NULL
             )",
            [],
        )?;

        // The tokens the executor issued: see agent::grants.
        Self::create_grants_table(&conn)?;
        // The operator record and the identities local agents speak for: see identity::.
        Self::create_identity_tables(&conn)?;
        // The tenants, invites and AI-run counts of a host: see hosting::.
        hosting::create_hosting_tables(&conn)?;

        // Add owner_did column to existing perspective_handle table if it doesn't exist
        let _ = conn.execute(
            "ALTER TABLE perspective_handle ADD COLUMN owner_did TEXT",
            [],
        );

        // Add owners column for multi-user neighbourhood support
        let _ = conn.execute(
            "ALTER TABLE perspective_handle ADD COLUMN owners TEXT DEFAULT '[]'",
            [],
        );

        // Migrate existing owner_did values to owners array
        let _ = conn.execute(
            "UPDATE perspective_handle SET owners = json_array(owner_did) WHERE owner_did IS NOT NULL AND owners = '[]'",
            [],
        );

        // Helper to run ALTER TABLE ADD COLUMN migrations, ignoring "duplicate column name"
        // errors (column already exists from a previous migration) but propagating all others.
        let alter_add_column = |sql: &str| -> Result<(), AnyError> {
            match conn.execute(sql, []) {
                Ok(_) => Ok(()),
                Err(e) if e.to_string().contains("duplicate column name") => Ok(()),
                Err(e) => Err(e.into()),
            }
        };

        // Notifications used to name their owner by `user_email` (NULL for the main agent).
        // `migrate_notification_owners` moves them to `owner_did` once the agent's DID is known.
        alter_add_column("ALTER TABLE notifications ADD COLUMN owner_did TEXT")?;

        // Owner of each AI task: the DID of the managed agent whose session created it. NULL
        // marks a task of the main agent, which includes every row created before this
        // column (a v0.12.0 data folder). Appended last so its `SELECT *` position matches a
        // fresh table.
        alter_add_column("ALTER TABLE tasks ADD COLUMN agent_did TEXT")?;

        // The web executor's link rows (phase A3): Oxigraph is in memory on wasm32, so each
        // link write is also a row here and a booting executor rebuilds the store from them.
        // The signed anchor, whether the write signed it (`own`) and the verdict the store
        // kept (`verdict`, `<stored>@<verifier version>`) are what the reload needs to give
        // a link back the verdict it had without judging the proof again. Native builds
        // never write these.
        alter_add_column("ALTER TABLE link ADD COLUMN anchor INTEGER")?;
        alter_add_column("ALTER TABLE link ADD COLUMN own INTEGER NOT NULL DEFAULT 0")?;
        // The target as Oxigraph normalises it (`literal:` targets re-encoded): the row's key,
        // while `target` keeps the signed bytes. NULL on rows from before, which key on `target`.
        alter_add_column("ALTER TABLE link ADD COLUMN target_key TEXT")?;
        // The verdict the store kept for the row's proof, versioned with the judge that
        // wrote it (`identity::verdict::VERIFIER_VERSION`). NULL on rows from before; a
        // reload re-judges them once and writes the verdict back.
        alter_add_column("ALTER TABLE link ADD COLUMN verdict TEXT")?;
        // When the store first received the row's proof (unix ms): a revoke's `since` is
        // judged against it. NULL on rows from before; a reload restores those as "received,
        // time unknown" (`sparql_store::RowReceipt::Unknown`).
        alter_add_column("ALTER TABLE link ADD COLUMN received_at INTEGER")?;
        // The receipt times of removed links' proofs: a deleted row keeps its `received_at`
        // here, so a restart followed by the same proof again is judged against the first
        // receipt, not the restart's clock (`Ad4mDb::get_link_receipts`).
        conn.execute(
            "CREATE TABLE IF NOT EXISTS link_receipt (
                perspective TEXT NOT NULL,
                key TEXT NOT NULL,
                signature TEXT NOT NULL,
                received_at INTEGER NOT NULL,
                PRIMARY KEY (perspective, key, signature)
             )",
            [],
        )?;
        // The rows' identity as the canonical lookups (`LINK_ROW_OWN_SQL`,
        // `LINK_ROW_DELETE_SQL`) spell it, so a write finds its row by index instead of
        // scanning its source/predicate group (`link_unique_idx` keys the raw target).
        conn.execute(
            "CREATE INDEX IF NOT EXISTS link_key_idx
             ON link (perspective, source, predicate, author, timestamp, COALESCE(target_key, target))",
            [],
        )?;

        // A `users` table from before accounts were keyed by DID has `username` as its key.
        // Its hosting columns are added first so the rebuild reads them from every version.
        let legacy_users = Self::users_table_is_keyed_by_username(&conn)?;
        if legacy_users {
            alter_add_column("ALTER TABLE users ADD COLUMN remaining_credits REAL DEFAULT 0")?;
            alter_add_column("ALTER TABLE users ADD COLUMN hot_wallet_address TEXT")?;
            alter_add_column("ALTER TABLE users ADD COLUMN free_access BOOLEAN DEFAULT 0")?;
            Self::rebuild_users_keyed_by_did(&conn)?;
        }
        // Clear duplicate hot_wallet_address bindings (keep account row intact)
        conn.execute_batch(
            "UPDATE users SET hot_wallet_address = NULL WHERE rowid NOT IN (SELECT MIN(rowid) FROM users WHERE hot_wallet_address IS NOT NULL GROUP BY hot_wallet_address) AND hot_wallet_address IS NOT NULL",
        )?;
        conn.execute_batch(
            "CREATE UNIQUE INDEX IF NOT EXISTS idx_users_hot_wallet_address ON users(hot_wallet_address) WHERE hot_wallet_address IS NOT NULL",
        )?;

        endpoints::create_table(&conn)?;

        // Host rates table — stores per-item pricing used for credit deduction
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS host_rates (
                description TEXT PRIMARY KEY,
                price_in_hot REAL NOT NULL
            )",
        )?;

        // Payment requests table for tracking HoloFuel (HF) payment proposals
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS payment_requests (
                id INTEGER PRIMARY KEY AUTOINCREMENT,
                agent_did TEXT NOT NULL,
                amount_hot TEXT NOT NULL,
                proposal_action_hash TEXT NOT NULL UNIQUE,
                status TEXT NOT NULL DEFAULT 'pending',
                created_at TEXT NOT NULL DEFAULT (datetime('now')),
                completed_at TEXT
            )",
        )?;
        // The cell a hosting intent was dispatched on; no row means unbound
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS payment_intent_cells (
                intent TEXT PRIMARY KEY,
                cell TEXT NOT NULL
            )",
        )?;
        // Pending outgoing sends (proposals we created to send funds)
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS pending_sends (
                id INTEGER PRIMARY KEY AUTOINCREMENT,
                recipient TEXT NOT NULL,
                amount_hot TEXT NOT NULL,
                proposal_action_hash TEXT NOT NULL UNIQUE,
                status TEXT NOT NULL DEFAULT 'pending',
                created_at TEXT NOT NULL DEFAULT (datetime('now')),
                completed_at TEXT
            )",
        )?;
        // Dedup before creating unique index to handle legacy duplicate rows
        conn.execute_batch(
            "DELETE FROM pending_sends WHERE id NOT IN (SELECT MIN(id) FROM pending_sends WHERE proposal_action_hash IS NOT NULL GROUP BY proposal_action_hash) AND proposal_action_hash IS NOT NULL",
        )?;
        // Add unique index for existing databases that already created the table without UNIQUE
        conn.execute_batch(
            "CREATE UNIQUE INDEX IF NOT EXISTS idx_pending_sends_proposal_hash ON pending_sends(proposal_action_hash)",
        )?;

        // Unyt settlements (db/unyt_settlements.rs): every HoloFuel (HF) payment this executor
        // settles, pending until credited — the durable queue and dedup guard for the
        // one-shot Accept/Receipt signals.
        unyt_settlements::create_table(&conn)?;

        // Compute activity log — one row per billing event
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS compute_log (
                id INTEGER PRIMARY KEY AUTOINCREMENT,
                agent_did TEXT NOT NULL,
                timestamp TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
                operation TEXT NOT NULL,
                summary TEXT,
                cost REAL NOT NULL,
                credits_after REAL NOT NULL
            )",
        )?;

        conn.execute_batch(
            "CREATE INDEX IF NOT EXISTS idx_compute_log_agent_time ON compute_log(agent_did, timestamp)",
        )?;

        // The flow engine's per-replica bookkeeping (#1424): what each agent's
        // consensus pass last derived for an instance, and which proposals it
        // has already recorded as fired. Never synced, never links, never an
        // input to the fold — see `perspectives::flow_instance::replica_state`.
        //
        // `current_state` is NULL for a row seeded at mint ("minted by this
        // agent here, not derived yet"): the row's presence is what makes the
        // next pass an ordinary one rather than a silent catch-up.
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS flow_replica_state (
                perspective TEXT NOT NULL,
                agent_did TEXT NOT NULL,
                instance TEXT NOT NULL,
                current_state TEXT,
                derived_at TEXT,
                PRIMARY KEY (perspective, agent_did, instance)
            )",
        )?;
        // `instance` is not part of the key — a proposal belongs to exactly one
        // instance — but it lets `flowFired` list one instance's history
        // without walking the proposals' links.
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS flow_fired_mark (
                perspective TEXT NOT NULL,
                agent_did TEXT NOT NULL,
                proposal TEXT NOT NULL,
                instance TEXT NOT NULL,
                marked_at TEXT NOT NULL,
                PRIMARY KEY (perspective, agent_did, proposal)
            )",
        )?;
        conn.execute_batch(
            "CREATE INDEX IF NOT EXISTS idx_flow_fired_mark_instance
             ON flow_fired_mark(perspective, agent_did, instance)",
        )?;

        ai_sessions::create_ai_session_tables(&conn)?;

        let db = Self { conn };
        db.migrate_models_to_endpoints()?;
        Ok(db)
    }

    /// Whether `users` is the table of an executor from before accounts were keyed by DID:
    /// it has a `username` column.
    fn users_table_is_keyed_by_username(conn: &Connection) -> Ad4mDbResult<bool> {
        Ok(conn.query_row(
            "SELECT COUNT(*) > 0 FROM pragma_table_info('users') WHERE name = 'username'",
            [],
            |row| row.get(0),
        )?)
    }

    /// Rebuilds the `users` table keyed by `did`, with the old `username` as the optional
    /// `email`. A row without a DID has no agent and no account to address: it is dropped.
    fn rebuild_users_keyed_by_did(conn: &Connection) -> Ad4mDbResult<()> {
        conn.execute_batch(
            "BEGIN;
             ALTER TABLE users RENAME TO users_by_username;
             CREATE TABLE users (
                did TEXT PRIMARY KEY,
                email TEXT UNIQUE,
                password_hash TEXT,
                last_seen INTEGER,
                remaining_credits REAL DEFAULT 0,
                hot_wallet_address TEXT,
                free_access BOOLEAN DEFAULT 0
             );
             INSERT OR IGNORE INTO users
                (did, email, password_hash, last_seen, remaining_credits, hot_wallet_address, free_access)
                SELECT did, NULLIF(username, ''), NULLIF(password_hash, ''), last_seen,
                       COALESCE(remaining_credits, 0), hot_wallet_address, COALESCE(free_access, 0)
                FROM users_by_username WHERE did != '' ORDER BY rowid;
             DROP TABLE users_by_username;
             COMMIT;",
        )?;
        Ok(())
    }

    /// Refuses a database that a `dev` build wrote before agents were keyed by DID (D16):
    /// its billing tables name users by `user_email`. No migration exists, so it stops here
    /// with a message instead of failing later on a missing `agent_did` column.
    fn refuse_data_from_before_did_keys(conn: &Connection) -> Ad4mDbResult<()> {
        for table in ["compute_log", "payment_requests"] {
            let has_user_email: bool = conn.query_row(
                &format!(
                    "SELECT COUNT(*) > 0 FROM pragma_table_info('{table}') WHERE name = 'user_email'"
                ),
                [],
                |row| row.get(0),
            )?;
            if has_user_email {
                return Err(anyhow!(
                    "This data folder was written by a dev build from before agents were keyed \
                     by DID ({table}.user_email). It cannot be upgraded: start the executor with \
                     a fresh data folder."
                ));
            }
        }
        Ok(())
    }

    pub fn add_task(
        &self,
        name: String,
        model_id: String,
        system_prompt: String,
        prompt_examples: Vec<AIPromptExamples>,
        metadata: Option<String>,
        agent_did: Option<&str>,
    ) -> Result<String, rusqlite::Error> {
        let created_at = chrono::Utc::now().to_string();
        let updated_at = created_at.clone();
        let id = uuid::Uuid::new_v4().to_string();
        self.conn.execute(
            "INSERT INTO tasks (id, name, model_id, system_prompt, prompt_examples, metadata, created_at, updated_at, agent_did) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
            params![id, name, model_id, system_prompt, serde_json::to_string(&prompt_examples).unwrap(), metadata, created_at, updated_at, agent_did],
        )?;
        Ok(id)
    }

    pub fn remove_task(&self, id: String) -> Result<(), rusqlite::Error> {
        self.conn.execute("DELETE FROM tasks WHERE id = ?", [id])?;
        Ok(())
    }

    pub fn get_task(&self, id: String) -> Result<Option<AITask>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT * FROM tasks WHERE id = ?")?;
        let mut rows = stmt.query(params![id])?;

        if let Some(row) = rows.next()? {
            let prompt_examples: Vec<AIPromptExamples> =
                serde_json::from_str(&row.get::<_, String>(4)?).unwrap();
            Ok(Some(AITask {
                task_id: row.get(0)?,
                name: row.get(1)?,
                model_id: row.get(2)?,
                system_prompt: row.get(3)?,
                prompt_examples,
                meta_data: row.get(5)?,
                created_at: row.get(6)?,
                updated_at: row.get(7)?,
            }))
        } else {
            Ok(None)
        }
    }

    pub fn get_tasks(&self) -> Result<Vec<AITask>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT * FROM tasks")?;
        let task_iter = stmt.query_map([], |row| {
            let prompt_examples: Vec<AIPromptExamples> =
                serde_json::from_str(&row.get::<_, String>(4)?).unwrap();
            let task = AITask {
                task_id: row.get(0)?,
                name: row.get(1)?,
                model_id: row.get(2)?,
                system_prompt: row.get(3)?,
                prompt_examples,
                meta_data: row.get(5)?,
                created_at: row.get(6)?,
                updated_at: row.get(7)?,
            };
            Ok(task)
        })?;

        let mut tasks = Vec::new();
        for task in task_iter {
            tasks.push(task?);
        }
        Ok(tasks)
    }

    pub fn update_task(
        &self,
        id: String,
        name: String,
        model_id: String,
        system_prompt: String,
        prompt_examples: Vec<AIPromptExamples>,
        metadata: Option<String>,
    ) -> Result<bool, rusqlite::Error> {
        let updated_at = chrono::Utc::now().to_string();

        let result = self.conn.execute(
            "UPDATE tasks SET name = ?2, model_id = ?3, system_prompt = ?4, prompt_examples = ?5, metadata = ?6, updated_at = ?7 WHERE id = ?1",
            params![id, name, model_id, system_prompt, serde_json::to_string(&prompt_examples).unwrap(), metadata, updated_at],
        )?;
        Ok(result > 0)
    }

    /// Validates that a notification query is safe and well-formed
    fn validate_notification_query(query: &str) -> Result<(), String> {
        let query_trimmed = query.trim();
        let query_upper = query_trimmed.to_uppercase();

        // Check for empty query
        if query_trimmed.is_empty() {
            return Err("Query cannot be empty".to_string());
        }

        // Check query length (prevent extremely long queries)
        if query_trimmed.len() > 10000 {
            return Err("Query is too long (max 10000 characters)".to_string());
        }

        // Validate that query starts with SELECT, RETURN, LET, or WITH
        let first_word = query_upper.split_whitespace().next().unwrap_or("");
        if !matches!(first_word, "SELECT" | "RETURN" | "LET" | "WITH") {
            return Err(format!(
                "Query must start with SELECT, RETURN, LET, or WITH. Got: {}",
                first_word
            ));
        }

        // Check for mutating operations
        // Use a single pass that tracks string literals to avoid false positives
        let mutating_operations = [
            "INSERT", "UPDATE", "DELETE", "CREATE", "DROP", "REMOVE", "DEFINE", "ALTER", "RELATE",
            "BEGIN", "COMMIT", "CANCEL",
        ];

        let query_bytes = query_upper.as_bytes();

        for operation in &mutating_operations {
            let op_bytes = operation.as_bytes();
            let mut search_pos = 0;

            while let Some(pos) = query_upper[search_pos..].find(operation) {
                let absolute_pos = search_pos + pos;

                // Re-track string state up to this position
                let mut in_string = false;
                let mut escaped = false;
                let mut string_char: u8 = 0;

                for &byte in &query_bytes[..absolute_pos] {
                    match byte {
                        b'\\' if in_string => {
                            escaped = !escaped;
                        }
                        b'\'' | b'"' => {
                            if !escaped {
                                if in_string {
                                    if byte == string_char {
                                        in_string = false;
                                    }
                                } else {
                                    in_string = true;
                                    string_char = byte;
                                }
                            }
                            if escaped {
                                escaped = false;
                            }
                        }
                        _ => {
                            if escaped {
                                escaped = false;
                            }
                        }
                    }
                }

                // Skip if inside a string literal
                if in_string {
                    search_pos = absolute_pos + 1;
                    continue;
                }

                // Check what comes before (byte-based)
                let before_ok = if absolute_pos == 0 {
                    true
                } else {
                    let before_byte = query_bytes[absolute_pos - 1];
                    matches!(before_byte, b' ' | b'\t' | b'\n' | b'\r' | b';' | b'(')
                };

                // Check what comes after (byte-based)
                let after_pos = absolute_pos + op_bytes.len();
                let after_ok = if after_pos >= query_bytes.len() {
                    true
                } else {
                    let after_byte = query_bytes[after_pos];
                    matches!(after_byte, b' ' | b'\t' | b'\n' | b'\r' | b';' | b'(')
                };

                if before_ok && after_ok {
                    return Err(format!(
                        "Query contains mutating operation '{}' which is not allowed",
                        operation
                    ));
                }

                search_pos = absolute_pos + 1;
            }
        }

        // Basic syntax check - ensure balanced parentheses
        // Skip counting parentheses inside string literals
        let mut paren_count = 0;
        let mut in_string = false;
        let mut string_char = ' '; // Track which quote character started the string
        let mut escaped = false;

        for c in query_trimmed.chars() {
            match c {
                '\\' if in_string => {
                    // Toggle escaped state for backslashes inside strings
                    // If already escaped, this is a literal backslash (\\)
                    // If not escaped, next char will be escaped
                    escaped = !escaped;
                }
                '\'' | '"' => {
                    if !escaped {
                        if in_string {
                            // Check if this closes the current string
                            if c == string_char {
                                in_string = false;
                            }
                        } else {
                            // Start a new string
                            in_string = true;
                            string_char = c;
                        }
                    }
                    // Clear escaped state after processing
                    if escaped {
                        escaped = false;
                    }
                }
                '(' if !in_string => paren_count += 1,
                ')' if !in_string => paren_count -= 1,
                _ => {
                    // Any other character clears the escaped state
                    if escaped {
                        escaped = false;
                    }
                }
            }

            if paren_count < 0 {
                return Err("Unbalanced parentheses in query".to_string());
            }
        }
        if paren_count != 0 {
            return Err("Unbalanced parentheses in query".to_string());
        }

        Ok(())
    }

    pub fn add_notification(
        &self,
        notification: NotificationInput,
        owner_did: &str,
        granted: bool,
    ) -> Result<String, rusqlite::Error> {
        // Validate the trigger query before storing
        if let Err(e) = Self::validate_notification_query(&notification.trigger) {
            return Err(rusqlite::Error::InvalidParameterName(format!(
                "Invalid notification query: {}",
                e
            )));
        }

        let id = uuid::Uuid::new_v4().to_string();
        self.conn.execute(
            "INSERT INTO notifications (id, granted, description, appName, appUrl, appIconPath, trigger, perspective_ids, webhookUrl, webhookAuth, owner_did) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11)",
            params![
                id,
                granted,
                notification.description,
                notification.app_name,
                notification.app_url,
                notification.app_icon_path,
                notification.trigger,
                serde_json::to_string(&notification.perspective_ids).unwrap(),
                notification.webhook_url,
                // The database is where the executor keeps the credential.
                notification.webhook_auth.expose(),
                owner_did,
            ],
        )?;
        Ok(id)
    }

    /// Reads a row of `NOTIFICATION_COLUMNS`, in that order.
    fn notification_from_row(row: &rusqlite::Row) -> Result<Notification, rusqlite::Error> {
        Ok(Notification {
            id: row.get(0)?,
            granted: row.get(1)?,
            description: row.get(2)?,
            app_name: row.get(3)?,
            app_url: row.get(4)?,
            app_icon_path: row.get(5)?,
            trigger: row.get(6)?,
            perspective_ids: serde_json::from_str(&row.get::<_, String>(7)?).unwrap(),
            webhook_url: row.get(8)?,
            webhook_auth: Secret::new(row.get::<_, String>(9)?),
            owner_did: row.get(10)?,
        })
    }

    const NOTIFICATION_COLUMNS: &str = "id, granted, description, appName, appUrl, appIconPath, trigger, perspective_ids, webhookUrl, webhookAuth, owner_did";

    fn query_notifications(
        &self,
        filter: &str,
        params: impl rusqlite::Params,
    ) -> Result<Vec<Notification>, rusqlite::Error> {
        self.conn
            .prepare(&format!(
                "SELECT {} FROM notifications WHERE owner_did IS NOT NULL {filter}",
                Self::NOTIFICATION_COLUMNS
            ))?
            .query_map(params, Self::notification_from_row)?
            .collect()
    }

    pub fn get_notifications(&self) -> Result<Vec<Notification>, rusqlite::Error> {
        self.query_notifications("", [])
    }

    pub fn get_notifications_for_owner(
        &self,
        owner_did: &str,
    ) -> Result<Vec<Notification>, rusqlite::Error> {
        self.query_notifications("AND owner_did = ?1", params![owner_did])
    }

    pub fn get_notification(&self, id: String) -> Result<Option<Notification>, rusqlite::Error> {
        Ok(self
            .query_notifications("AND id = ?1", params![id])?
            .into_iter()
            .next())
    }

    /// Gives every notification of an older executor an `owner_did`: a managed
    /// user's DID from `users` for a `user_email`, else `main_agent_did`. Rows
    /// of a user who no longer exists go: nobody owns them. Needs the main
    /// agent's DID, so it runs once the agent has loaded. Until then
    /// `query_notifications` skips rows without an owner.
    pub fn migrate_notification_owners(&self, main_agent_did: &str) -> Result<(), AnyError> {
        let has_user_email: bool = self.conn.query_row(
            "SELECT COUNT(*) > 0 FROM pragma_table_info('notifications') WHERE name = 'user_email'",
            [],
            |row| row.get(0),
        )?;
        let tx = begin_write(&self.conn)?;
        if has_user_email {
            tx.execute(
                "UPDATE notifications SET owner_did = (SELECT NULLIF(did, '') FROM users WHERE email = user_email)
                 WHERE owner_did IS NULL AND user_email IS NOT NULL",
                [],
            )?;
            let ownerless: Vec<String> = tx
                .prepare(
                    "SELECT id FROM notifications WHERE owner_did IS NULL AND user_email IS NOT NULL",
                )?
                .query_map([], |row| row.get(0))?
                .collect::<Result<_, _>>()?;
            if !ownerless.is_empty() {
                log::warn!(
                    "Deleting {} notification(s) whose user no longer exists or has no DID: {:?}",
                    ownerless.len(),
                    ownerless
                );
            }
            tx.execute(
                "DELETE FROM notifications WHERE owner_did IS NULL AND user_email IS NOT NULL",
                [],
            )?;
        }
        // Rows of executors from before `user_email` belong to the main agent.
        tx.execute(
            "UPDATE notifications SET owner_did = ?1 WHERE owner_did IS NULL",
            params![main_agent_did],
        )?;
        if has_user_email {
            tx.execute("ALTER TABLE notifications DROP COLUMN user_email", [])?;
        }
        tx.commit()?;
        Ok(())
    }

    pub fn remove_notification(&self, id: String) -> Result<(), rusqlite::Error> {
        self.conn
            .execute("DELETE FROM notifications WHERE id = ?", [id])?;
        Ok(())
    }

    pub fn update_notification(
        &self,
        id: String,
        updated_notification: &Notification,
    ) -> Result<bool, rusqlite::Error> {
        // Validate the trigger query before updating
        if let Err(e) = Self::validate_notification_query(&updated_notification.trigger) {
            return Err(rusqlite::Error::InvalidParameterName(format!(
                "Invalid notification query: {}",
                e
            )));
        }

        // The owner stays as stored: only a re-key moves it (`move_notification_owner`), and an
        // update that read the owner before a re-key would otherwise write the retired DID back.
        let result = self.conn.execute(
            "UPDATE notifications SET description = ?2, appName = ?3, appUrl = ?4, appIconPath = ?5, trigger = ?6, perspective_ids = ?7, webhookUrl = ?8, webhookAuth = ?9, granted = ?10 WHERE id = ?1",
            params![
                id,
                updated_notification.description,
                updated_notification.app_name,
                updated_notification.app_url,
                updated_notification.app_icon_path,
                updated_notification.trigger,
                serde_json::to_string(&updated_notification.perspective_ids).unwrap(),
                updated_notification.webhook_url,
                // The database is where the executor keeps the credential.
                updated_notification.webhook_auth.expose(),
                updated_notification.granted,
            ],
        )?;
        Ok(result > 0)
    }

    pub fn add_entanglement_proofs(
        &self,
        proofs: Vec<EntanglementProof>,
    ) -> Result<(), rusqlite::Error> {
        for proof in proofs {
            let proof = serde_json::to_string(&proof).unwrap();
            self.conn
                .execute("INSERT INTO entanglement_proof (proof) VALUES (?)", [proof])?;
        }
        Ok(())
    }

    pub fn get_all_entanglement_proofs(&self) -> Result<Vec<EntanglementProof>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT proof FROM entanglement_proof")?;
        let proof_iter = stmt.query_map([], |row| {
            let proof_json: String = row.get(0)?;
            let proof: EntanglementProof = serde_json::from_str(&proof_json).unwrap();
            Ok(proof)
        })?;

        let mut proofs = Vec::new();
        for proof in proof_iter {
            proofs.push(proof?);
        }
        Ok(proofs)
    }

    pub fn remove_entanglement_proofs(
        &self,
        proofs: Vec<EntanglementProof>,
    ) -> Result<(), rusqlite::Error> {
        for proof in proofs {
            let proof_json = serde_json::to_string(&proof).unwrap();
            self.conn.execute(
                "DELETE FROM entanglement_proof WHERE proof = ?",
                [proof_json],
            )?;
        }
        Ok(())
    }

    pub fn add_to_outbox(
        &self,
        message: &PerspectiveExpression,
        recipient: String,
    ) -> Result<(), rusqlite::Error> {
        let message_json = serde_json::to_string(message).unwrap();
        self.conn.execute(
            "INSERT INTO outbox (message, recipient) VALUES (?, ?)",
            [message_json, recipient],
        )?;
        Ok(())
    }

    pub fn get_all_from_outbox(&self) -> Result<Vec<SentMessage>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT message, recipient FROM outbox")?;
        let outbox_iter = stmt.query_map([], |row| {
            let message_json: String = row.get(0)?;
            let message: PerspectiveExpression = serde_json::from_str(&message_json).unwrap();
            let recipient: String = row.get(1)?;
            Ok(SentMessage { message, recipient })
        })?;

        let mut outbox = Vec::new();
        for message in outbox_iter {
            outbox.push(message?);
        }
        Ok(outbox)
    }

    pub fn add_friends(&self, friends: Vec<String>) -> Result<(), rusqlite::Error> {
        for friend in friends {
            self.conn
                .execute("INSERT INTO friends (friend) VALUES (?)", [friend])?;
        }
        Ok(())
    }

    pub fn remove_friends(&self, friends: Vec<String>) -> Result<(), rusqlite::Error> {
        for friend in friends {
            self.conn
                .execute("DELETE FROM friends WHERE friend = ?", [friend])?;
        }
        Ok(())
    }

    pub fn get_all_friends(&self) -> Result<Vec<String>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT friend FROM friends")?;
        let friend_iter = stmt.query_map([], |row| row.get(0))?;

        let mut friends = Vec::new();
        for friend in friend_iter {
            friends.push(friend?);
        }

        friends.sort();

        friends.dedup();

        Ok(friends)
    }

    pub fn add_known_link_languages(&self, languages: Vec<String>) -> Result<(), rusqlite::Error> {
        for language in languages {
            self.conn.execute(
                "INSERT INTO known_link_languages (language) VALUES (?)",
                [language],
            )?;
        }
        Ok(())
    }

    pub fn remove_known_link_languages(
        &self,
        languages: Vec<String>,
    ) -> Result<(), rusqlite::Error> {
        for language in languages {
            self.conn.execute(
                "DELETE FROM known_link_languages WHERE language = ?",
                [language],
            )?;
        }
        Ok(())
    }

    pub fn get_all_known_link_languages(&self) -> Result<Vec<String>, rusqlite::Error> {
        let mut stmt = self
            .conn
            .prepare("SELECT language FROM known_link_languages")?;
        let language_iter = stmt.query_map([], |row| row.get(0))?;

        let mut languages = Vec::new();
        for language in language_iter {
            languages.push(language?);
        }

        languages.sort();

        languages.dedup();

        Ok(languages)
    }

    pub fn add_trusted_agents(&self, agents: Vec<String>) -> Result<(), rusqlite::Error> {
        for agent in agents {
            self.conn
                .execute("INSERT INTO trusted_agent (agent) VALUES (?)", [agent])?;
        }
        Ok(())
    }

    pub fn get_all_trusted_agents(&self) -> Result<Vec<String>, rusqlite::Error> {
        let mut stmt = self.conn.prepare("SELECT agent FROM trusted_agent")?;
        let agent_iter = stmt.query_map([], |row| row.get(0))?;

        let mut agents = Vec::new();
        for agent in agent_iter {
            agents.push(agent?);
        }
        Ok(agents)
    }

    pub fn remove_trusted_agents(&self, agents: Vec<String>) -> Result<(), rusqlite::Error> {
        for agent in agents {
            self.conn
                .execute("DELETE FROM trusted_agent WHERE agent = ?", [agent])?;
        }
        Ok(())
    }

    pub fn add_perspective(&self, perspective: &PerspectiveHandle) -> Ad4mDbResult<()> {
        let owners_json = serde_json::to_string(&perspective.owners.clone().unwrap_or_default())?;

        self.conn.execute(
            "INSERT INTO perspective_handle (name, uuid, neighbourhood, shared_url, state, owners)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
            params![
                perspective.name,
                perspective.uuid,
                perspective
                    .neighbourhood
                    .as_ref()
                    .and_then(|n| serde_json::to_string(n).ok()),
                perspective.shared_url,
                serde_json::to_string(&perspective.state)?,
                owners_json,
            ],
        )?;
        Ok(())
    }

    pub fn _get_perspective(&self, uuid: &str) -> Ad4mDbResult<Option<PerspectiveHandle>> {
        let mut stmt = self.conn.prepare(
            "SELECT name, uuid, neighbourhood, shared_url, state, owners FROM perspective_handle WHERE uuid = ?1",
        )?;

        let found_perspective = stmt
            .query_map([uuid], |row| {
                let owners_json: Option<String> = row.get(5)?;
                let owners = owners_json.and_then(|json| serde_json::from_str(&json).ok());

                let uuid: String = row.get(1)?;
                let neighbourhood = row
                    .get::<usize, Option<String>>(2)?
                    .and_then(|json| match serde_json::from_str(&json) {
                        Ok(nh) => Some(nh),
                        Err(e) => {
                            log::warn!(
                                "Stored neighbourhood of perspective {uuid} failed to deserialize ({e}); the handle reads it as absent"
                            );
                            None
                        }
                    });

                Ok(PerspectiveHandle {
                    name: row.get(0)?,
                    uuid,
                    neighbourhood,
                    shared_url: row.get(3)?,
                    state: serde_json::from_str(row.get::<usize, String>(4)?.as_str())
                        .expect("Could not deserialize perspective state from DB"),
                    owners,
                })
            })?
            .map(|p| p.ok())
            .next()
            .ok_or(anyhow!("No perspective found with given uuid"))?
            .clone();

        Ok(found_perspective)
    }

    pub fn get_all_perspectives(&self) -> Ad4mDbResult<Vec<PerspectiveHandle>> {
        let mut stmt = self.conn.prepare(
            "SELECT name, uuid, neighbourhood, shared_url, state, owners FROM perspective_handle",
        )?;
        let perspective_iter = stmt.query_map([], |row| {
            let owners_json: Option<String> = row.get(5)?;
            let owners = owners_json.and_then(|json| serde_json::from_str(&json).ok());

            let uuid: String = row.get(1)?;
            let neighbourhood = row
                .get::<usize, Option<String>>(2)?
                .and_then(|json| match serde_json::from_str(&json) {
                    Ok(nh) => Some(nh),
                    Err(e) => {
                        log::warn!(
                            "Stored neighbourhood of perspective {uuid} failed to deserialize ({e}); the handle reads it as absent"
                        );
                        None
                    }
                });

            Ok(PerspectiveHandle {
                name: row.get(0)?,
                uuid,
                neighbourhood,
                shared_url: row.get(3)?,
                state: serde_json::from_str(row.get::<usize, String>(4)?.as_str())
                    .expect("Could not deserialize perspective state from DB"),
                owners,
            })
        })?;

        let mut perspectives = Vec::new();
        for perspective in perspective_iter {
            perspectives.push(perspective?);
        }

        Ok(perspectives)
    }

    pub fn update_perspective(&self, perspective: &PerspectiveHandle) -> Ad4mDbResult<()> {
        let owners_json = serde_json::to_string(&perspective.owners.clone().unwrap_or_default())?;

        self.conn.execute(
            "UPDATE perspective_handle SET name = ?1, neighbourhood = ?2, shared_url = ?3, state = ?4, owners = ?5 WHERE uuid = ?6",
            params![
                perspective.name,
                perspective.neighbourhood.as_ref().and_then(|n| serde_json::to_string(n).ok()),
                perspective.shared_url,
                serde_json::to_string(&perspective.state)?,
                owners_json,
                perspective.uuid,
            ],
        )?;
        Ok(())
    }

    pub fn add_owner_to_neighbourhood(
        &self,
        neighbourhood_url: &str,
        user_did: &str,
    ) -> Ad4mDbResult<()> {
        // First verify the perspective exists
        let perspective_exists: bool = self
            .conn
            .prepare("SELECT EXISTS(SELECT 1 FROM perspective_handle WHERE shared_url = ?1)")?
            .query_row([neighbourhood_url], |row| row.get(0))
            .map_err(|e| anyhow!("Failed to check if perspective exists: {}", e))?;

        if !perspective_exists {
            return Err(anyhow!(
                "Perspective with shared_url '{}' not found",
                neighbourhood_url
            ));
        }

        // Get current owners - propagate query errors instead of using unwrap_or_default
        let current_owners: Vec<String> = self
            .conn
            .prepare("SELECT owners FROM perspective_handle WHERE shared_url = ?1")?
            .query_row([neighbourhood_url], |row| {
                let owners_json: String = row.get(0)?;
                serde_json::from_str(&owners_json).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        0,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })
            })
            .map_err(|e| match e {
                rusqlite::Error::QueryReturnedNoRows => {
                    anyhow!(
                        "Perspective with shared_url '{}' not found",
                        neighbourhood_url
                    )
                }
                e => anyhow!("Failed to fetch owners: {}", e),
            })?;

        // Add new owner if not already present
        let mut updated_owners = current_owners;
        if !updated_owners.contains(&user_did.to_string()) {
            updated_owners.push(user_did.to_string());
        }

        // Update database and check affected row count
        let owners_json = serde_json::to_string(&updated_owners)?;
        let affected_rows = self.conn.execute(
            "UPDATE perspective_handle SET owners = ?1 WHERE shared_url = ?2",
            params![owners_json, neighbourhood_url],
        )?;

        if affected_rows == 0 {
            return Err(anyhow!(
                "Failed to add owner: perspective with shared_url '{}' not found or could not be updated",
                neighbourhood_url
            ));
        }

        Ok(())
    }

    /// Register `user_did` as a member of the neighbourhood at
    /// `neighbourhood_url`.  Creates a synthetic perspective_handle if
    /// none with that `shared_url` exists yet (needed by test harnesses
    /// that use synthetic neighbourhood URLs).
    ///
    /// **Caller must enforce authorization.** This method trusts
    /// that the caller already verified the DID matches the
    /// authenticated identity (or holds admin privileges).
    /// The `sfu.ensureMembership` WS handler allows only the executor's
    /// operator (`RequestContext::is_operator`).
    pub fn ensure_neighbourhood_member(
        &self,
        neighbourhood_url: &str,
        user_did: &str,
    ) -> Ad4mDbResult<()> {
        let perspective_exists: bool = self
            .conn
            .prepare("SELECT EXISTS(SELECT 1 FROM perspective_handle WHERE shared_url = ?1)")?
            .query_row([neighbourhood_url], |row| row.get(0))
            .map_err(|e| anyhow!("Failed to check if perspective exists: {}", e))?;

        if !perspective_exists {
            let uuid = uuid::Uuid::new_v4().to_string();
            let owners_json = serde_json::to_string(&vec![user_did])?;
            self.conn.execute(
                "INSERT INTO perspective_handle (name, uuid, neighbourhood, shared_url, state, owners)
                 VALUES (?1, ?2, NULL, ?3, ?4, ?5)",
                params![
                    format!("sfu-membership-{}", neighbourhood_url),
                    uuid,
                    neighbourhood_url,
                    "\"Synced\"",
                    owners_json,
                ],
            )?;
            return Ok(());
        }

        self.add_owner_to_neighbourhood(neighbourhood_url, user_did)
    }

    pub fn get_neighbourhood_owners(&self, neighbourhood_url: &str) -> Ad4mDbResult<Vec<String>> {
        let owners: Vec<String> = self
            .conn
            .prepare("SELECT owners FROM perspective_handle WHERE shared_url = ?1")?
            .query_row([neighbourhood_url], |row| {
                let owners_json: String = row.get(0)?;
                Ok(serde_json::from_str(&owners_json).unwrap_or_default())
            })
            .unwrap_or_default();

        Ok(owners)
    }

    /// Deletes the perspective `uuid` with its links, pending diffs and flow bookkeeping, all or
    /// nothing: a failed delete leaves the handle row too, so a caller that looks for the handle
    /// finds the perspective is not gone.
    pub fn remove_perspective(&self, uuid: &str) -> Ad4mDbResult<()> {
        let tx = begin_write(&self.conn)?;
        delete_perspective_rows(&tx, uuid)?;
        tx.commit()?;
        Ok(())
    }

    /// Takes `did` out of the owners of perspective `uuid`, deciding and writing in one
    /// transaction on the owners as they are now. The last owner is not taken out: the caller
    /// deletes the perspective, and a delete that fails leaves the owner for the retry to find.
    pub fn leave_perspective_owner(&self, uuid: &str, did: &str) -> Ad4mDbResult<OwnerLeave> {
        let tx = begin_write(&self.conn)?;
        let owners_json: Option<String> = tx
            .query_row(
                "SELECT owners FROM perspective_handle WHERE uuid = ?1",
                [uuid],
                |row| row.get(0),
            )
            .optional()?;
        let Some(owners_json) = owners_json else {
            return Ok(OwnerLeave::NotOwner);
        };
        let mut owners: Vec<String> = serde_json::from_str(&owners_json).unwrap_or_default();
        if !owners.iter().any(|o| o == did) {
            return Ok(OwnerLeave::NotOwner);
        }
        if owners.iter().all(|o| o == did) {
            return Ok(OwnerLeave::Last);
        }
        owners.retain(|o| o != did);
        tx.execute(
            "UPDATE perspective_handle SET owners = ?2 WHERE uuid = ?1",
            params![uuid, serde_json::to_string(&owners)?],
        )?;
        tx.commit()?;
        Ok(OwnerLeave::Left)
    }

    /// Every flow-bookkeeping row of `perspective`, for every agent. Part of
    /// [`remove_perspective`](Self::remove_perspective); exposed for the flow
    /// service's own `remove_perspective`.
    pub fn remove_flow_replica_rows(&self, perspective: &str) -> Ad4mDbResult<()> {
        delete_flow_rows(&self.conn, perspective)?;
        Ok(())
    }

    /// `agent_did`'s rows on `perspective`, optionally narrowed to
    /// `instances`. A seeded row (minted here, not derived yet) comes back
    /// with `current_state: None`.
    ///
    /// The narrowing is in the query (`instance IN (…)`), so a read of a few
    /// instances costs a few key lookups, not a scan of every row the agent
    /// has here.
    pub fn get_flow_replica_states(
        &self,
        perspective: &str,
        agent_did: &str,
        instances: Option<&[String]>,
    ) -> Ad4mDbResult<Vec<FlowReplicaStateRow>> {
        if instances.is_some_and(<[String]>::is_empty) {
            return Ok(Vec::new());
        }
        let mut stmt = self
            .conn
            .prepare(&flow_replica_rows_sql(instances.map(<[String]>::len)))?;
        let keys = [perspective, agent_did]
            .into_iter()
            .chain(instances.unwrap_or_default().iter().map(String::as_str));
        let rows = stmt
            .query_map(rusqlite::params_from_iter(keys), flow_replica_row)?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// `agent_did`'s row for one instance — a primary-key lookup. `None`
    /// when there is no row; `current_state: None` for a seeded one.
    pub fn get_flow_replica_state(
        &self,
        perspective: &str,
        agent_did: &str,
        instance: &str,
    ) -> Ad4mDbResult<Option<FlowReplicaStateRow>> {
        Ok(self
            .conn
            .query_row(
                FLOW_REPLICA_ROW_SQL,
                params![perspective, agent_did, instance],
                flow_replica_row,
            )
            .optional()?)
    }

    /// Insert a NULL-state row unless one exists: "minted by this agent here".
    /// Returns whether a row was inserted.
    pub fn seed_flow_replica_state(
        &self,
        perspective: &str,
        agent_did: &str,
        instance: &str,
    ) -> Ad4mDbResult<bool> {
        let inserted = self.conn.execute(
            "INSERT OR IGNORE INTO flow_replica_state (perspective, agent_did, instance)
             VALUES (?1, ?2, ?3)",
            params![perspective, agent_did, instance],
        )?;
        Ok(inserted > 0)
    }

    /// Record one pass over one instance in a single transaction: set the
    /// state (when `state` is `Some`) and add the fired marks. Returns the
    /// row as it was before — `None` when there was no row at all — and the
    /// marks this call inserted, in `fired` order. A mark already present is
    /// not in that list: another pass recorded it first.
    ///
    /// One transaction, so a crash can never leave marks recorded with the
    /// state not advanced: the next pass would see the marks, find nothing
    /// new, and never report the edge.
    pub fn record_flow_replica_pass(
        &self,
        perspective: &str,
        agent_did: &str,
        instance: &str,
        state: Option<&str>,
        fired: &[String],
        at: &str,
    ) -> Ad4mDbResult<(Option<FlowReplicaStateRow>, Vec<String>)> {
        let tx = begin_write(&self.conn)?;
        let before = tx
            .query_row(
                FLOW_REPLICA_ROW_SQL,
                params![perspective, agent_did, instance],
                flow_replica_row,
            )
            .optional()?;
        if let Some(state) = state {
            tx.execute(
                "INSERT INTO flow_replica_state (perspective, agent_did, instance, current_state, derived_at)
                 VALUES (?1, ?2, ?3, ?4, ?5)
                 ON CONFLICT (perspective, agent_did, instance)
                 DO UPDATE SET current_state = excluded.current_state, derived_at = excluded.derived_at",
                params![perspective, agent_did, instance, state, at],
            )?;
        }
        let mut inserted = Vec::new();
        for proposal in fired {
            let added = tx.execute(
                "INSERT OR IGNORE INTO flow_fired_mark (perspective, agent_did, proposal, instance, marked_at)
                 VALUES (?1, ?2, ?3, ?4, ?5)",
                params![perspective, agent_did, proposal, instance, at],
            )?;
            if added > 0 {
                inserted.push(proposal.clone());
            }
        }
        tx.commit()?;
        Ok((before, inserted))
    }

    /// The subset of `proposals` that `agent_did` has marked fired on
    /// `perspective`.
    pub fn get_flow_fired_among(
        &self,
        perspective: &str,
        agent_did: &str,
        proposals: &[String],
    ) -> Ad4mDbResult<HashSet<String>> {
        let mut stmt = self.conn.prepare(
            "SELECT 1 FROM flow_fired_mark
             WHERE perspective = ?1 AND agent_did = ?2 AND proposal = ?3",
        )?;
        let mut fired = HashSet::new();
        for proposal in proposals {
            if stmt.exists(params![perspective, agent_did, proposal])? {
                fired.insert(proposal.clone());
            }
        }
        Ok(fired)
    }

    /// For each of `instances`, in order, every proposal `agent_did` has
    /// marked fired, sorted.
    pub fn get_flow_fired_for_instances(
        &self,
        perspective: &str,
        agent_did: &str,
        instances: &[String],
    ) -> Ad4mDbResult<Vec<Vec<String>>> {
        let mut stmt = self.conn.prepare(
            "SELECT proposal FROM flow_fired_mark
             WHERE perspective = ?1 AND agent_did = ?2 AND instance = ?3 ORDER BY proposal",
        )?;
        instances
            .iter()
            .map(|instance| {
                stmt.query_map(params![perspective, agent_did, instance], |row| row.get(0))?
                    .collect::<Result<Vec<String>, _>>()
                    .map_err(Into::into)
            })
            .collect()
    }

    /// Helper function to normalize predicate values from the database.
    /// Converts empty strings to None to maintain consistency with the Link type.
    ///
    /// In the database, None predicates are stored as empty strings ("").
    /// This function ensures that when reading from the database, empty strings
    /// are converted back to None, maintaining consistency across all link operations.
    fn normalize_predicate(predicate: Option<String>) -> Option<String> {
        match predicate.as_deref() {
            Some("") => None,
            _ => predicate,
        }
    }

    pub fn add_link(
        &self,
        perspective_uuid: &str,
        link: &LinkExpression,
        status: &LinkStatus,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT OR IGNORE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
            params![
                perspective_uuid,
                link.data.source,
                link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                link.data.target,
                link.author,
                link.timestamp,
                link.proof.signature,
                link.proof.key,
                serde_json::to_string(status)?,
            ],
        )?;
        Ok(())
    }

    pub fn add_many_links(
        &self,
        perspective_uuid: &str,
        links: Vec<LinkExpression>,
        status: &LinkStatus,
    ) -> Ad4mDbResult<()> {
        // One transaction: one commit for the batch. On OPFS (the web executor) each commit
        // is a synchronous write, ~2 ms; per-link autocommits would cost that per link.
        let tx = self.conn.unchecked_transaction()?;
        let status = serde_json::to_string(&status)?;
        for link in links.iter() {
            tx.execute(
                "INSERT OR IGNORE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
                params![
                    perspective_uuid,
                    link.data.source,
                    link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                    link.data.target,
                    link.author,
                    link.timestamp,
                    link.proof.signature,
                    link.proof.key,
                    status,
                ],
            )?;
        }
        tx.commit()?;
        Ok(())
    }

    /// One link write of the web executor as rows (phase A3): `removals` deleted, then
    /// `additions` written, each replacing the row of the same link. A row is keyed on the
    /// link's identity as Oxigraph keys it (author, source, predicate, timestamp and the
    /// normalised target, [`LinkRow::target_key`]), so a removal by another spelling of the
    /// same target finds it. `own` is never downgraded: a row stays `own` while its proof is
    /// the one that write signed. One transaction, so a write is one commit on OPFS.
    pub fn apply_link_rows(
        &self,
        perspective_uuid: &str,
        removals: &[LinkRowKey],
        additions: &[LinkRow],
    ) -> Ad4mDbResult<()> {
        let tx = self.conn.unchecked_transaction()?;
        for key in removals {
            Self::keep_link_receipt(&tx, perspective_uuid, key)?;
            Self::delete_link_row(&tx, perspective_uuid, key)?;
        }
        for row in additions {
            let own = row.own || Self::stored_own(&tx, perspective_uuid, row)?;
            // A canonical row of another proof this addition displaces keeps its receipt,
            // as a removal's does: that proof may arrive again after a restart.
            Self::keep_displaced_receipt(&tx, perspective_uuid, row)?;
            Self::delete_link_row(&tx, perspective_uuid, &row.key())?;
            Self::insert_link_row(&tx, perspective_uuid, row, own)?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Every row of a perspective replaced by `rows` (an import), in one transaction: a
    /// failure leaves the rows as they were. A link whose row was `own` with the same proof
    /// stays `own`.
    pub fn replace_link_rows(&self, perspective_uuid: &str, rows: &[LinkRow]) -> Ad4mDbResult<()> {
        let tx = self.conn.unchecked_transaction()?;
        let mut owned = Vec::with_capacity(rows.len());
        for row in rows {
            owned.push(row.own || Self::stored_own(&tx, perspective_uuid, row)?);
        }
        tx.execute(LINK_RECEIPT_KEEP_ALL_SQL, params![perspective_uuid])?;
        tx.execute(
            "DELETE FROM link WHERE perspective = ?1",
            params![perspective_uuid],
        )?;
        for (row, own) in rows.iter().zip(owned) {
            Self::insert_link_row(&tx, perspective_uuid, row, own)?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Whether the stored row of `row`'s link is `own` with the same proof.
    fn stored_own(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
    ) -> Ad4mDbResult<bool> {
        let key = row.key();
        let found: Option<bool> = tx
            .query_row(
                LINK_ROW_OWN_SQL,
                params![
                    perspective_uuid,
                    key.source,
                    key.predicate,
                    key.author,
                    key.timestamp,
                    key.target_key,
                    row.link.proof.signature,
                    row.link.proof.key,
                ],
                |r| r.get(0),
            )
            .optional()?;
        Ok(found.unwrap_or(false))
    }

    /// Keeps the receipt time of `key`'s row (if it has one) in `link_receipt` before the row
    /// is deleted: a receipt is set once and outlives the link.
    fn keep_link_receipt(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        key: &LinkRowKey,
    ) -> Ad4mDbResult<()> {
        tx.execute(
            LINK_RECEIPT_KEEP_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
            ],
        )?;
        Ok(())
    }

    /// Keeps the receipt time of the row `row` displaces (same link, another proof) in
    /// `link_receipt`, in the addition's transaction. The same proof stored again keeps its
    /// receipt on the row itself.
    fn keep_displaced_receipt(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
    ) -> Ad4mDbResult<()> {
        let key = row.key();
        tx.execute(
            LINK_RECEIPT_KEEP_DISPLACED_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
                row.link.proof.key,
                row.link.proof.signature,
            ],
        )?;
        Ok(())
    }

    /// The receipt times the perspective's removed (or displaced) links kept (`(proof key, signature,
    /// received_at)`); a live row's receipt is on the row itself.
    pub fn get_link_receipts(&self, perspective_uuid: &str) -> Ad4mDbResult<Vec<LinkReceipt>> {
        let mut stmt = self.conn.prepare(
            "SELECT key, signature, received_at FROM link_receipt WHERE perspective = ?1",
        )?;
        let rows = stmt.query_map(params![perspective_uuid], |row| {
            Ok(LinkReceipt {
                key: row.get(0)?,
                signature: row.get(1)?,
                received_at: row.get::<_, i64>(2)? as u64,
            })
        })?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    fn delete_link_row(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        key: &LinkRowKey,
    ) -> Ad4mDbResult<()> {
        tx.execute(
            LINK_ROW_DELETE_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
            ],
        )?;
        Ok(())
    }

    fn insert_link_row(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
        own: bool,
    ) -> Ad4mDbResult<()> {
        let link = &row.link;
        let status = serde_json::to_string(link.status.as_ref().unwrap_or(&LinkStatus::Shared))?;
        tx.execute(
            "INSERT OR REPLACE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status, anchor, own, target_key, verdict, received_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14)",
            params![
                perspective_uuid,
                link.data.source,
                link.data.predicate.as_deref().unwrap_or(""),
                link.data.target,
                link.author,
                link.timestamp,
                link.proof.signature,
                link.proof.key,
                status,
                link.proof.anchor.map(|a| a as i64),
                own,
                row.target_key,
                row.verdict,
                row.received_at.map(|t| t as i64),
            ],
        )?;
        Ok(())
    }

    /// The link rows of a perspective as [`Self::apply_link_rows`] wrote them: each link with
    /// its status and anchor, its `target_key`, whether its write signed it, and the verdict
    /// the store kept for it (`None` on a row from before verdicts were persisted).
    pub fn get_link_rows(&self, perspective_uuid: &str) -> Ad4mDbResult<Vec<LinkRow>> {
        let mut stmt = self.conn.prepare(
            "SELECT source, predicate, target, author, timestamp, signature, key, status, anchor, own, COALESCE(target_key, target), verdict, received_at FROM link WHERE perspective = ?1 ORDER BY id",
        )?;
        let rows = stmt.query_map(params![perspective_uuid], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(7)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        7,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            Ok(LinkRow {
                link: LinkExpression {
                    data: Link {
                        source: row.get(0)?,
                        predicate: Self::normalize_predicate(row.get(1)?),
                        target: row.get(2)?,
                    },
                    proof: ExpressionProof {
                        signature: row.get(5)?,
                        key: row.get(6)?,
                        anchor: row.get::<_, Option<i64>>(8)?.map(|a| a as u64),
                    },
                    author: row.get(3)?,
                    timestamp: row.get(4)?,
                    status: Some(status),
                },
                own: row.get(9)?,
                target_key: row.get(10)?,
                verdict: row.get(11)?,
                received_at: row.get::<_, Option<i64>>(12)?.map(|t| t as u64),
            })
        })?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    pub fn update_link(
        &self,
        perspective_uuid: &str,
        old_link: &LinkExpression,
        new_link: &LinkExpression,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE link SET source = ?1, predicate = ?2, target = ?3, author = ?4, timestamp = ?5, signature = ?6, key = ?7
             WHERE perspective = ?8 AND source = ?9 AND predicate = ?10 AND target = ?11 AND author = ?12 AND timestamp = ?13",
            params![
                new_link.data.source,
                new_link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                new_link.data.target,
                new_link.author,
                new_link.timestamp,
                new_link.proof.signature,
                new_link.proof.key,
                perspective_uuid,
                old_link.data.source,
                old_link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                old_link.data.target,
                old_link.author,
                old_link.timestamp,
            ],
        )?;
        Ok(())
    }

    pub fn remove_link(&self, perspective_uuid: &str, link: &LinkExpression) -> Ad4mDbResult<()> {
        self.conn.execute(
            "DELETE FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND target = ?4 AND author = ?5 AND timestamp = ?6",
            params![
                perspective_uuid,
                link.data.source,
                link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                link.data.target,
                link.author,
                link.timestamp,
            ],
        )?;
        Ok(())
    }

    pub fn get_link(
        &self,
        perspective_uuid: &str,
        link: &LinkExpression,
    ) -> Ad4mDbResult<Option<(LinkExpression, LinkStatus)>> {
        let mut stmt = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND target = ?4 AND author = ?5 AND timestamp = ?6",
        )?;
        let link_expression: Option<(LinkExpression, LinkStatus)> = stmt
            .query_row(
                params![
                    perspective_uuid,
                    link.data.source,
                    link.data.predicate.as_ref().unwrap_or(&"".to_string()),
                    link.data.target,
                    link.author,
                    link.timestamp
                ],
                |row| {
                    let status: LinkStatus = serde_json::from_str(&row.get::<_, String>(8)?)
                        .map_err(|e| {
                            rusqlite::Error::FromSqlConversionFailure(
                                8,
                                rusqlite::types::Type::Text,
                                Box::new(e),
                            )
                        })?;

                    let link = LinkExpression {
                        data: Link {
                            source: row.get(1)?,
                            predicate: Self::normalize_predicate(row.get(2)?),
                            target: row.get(3)?,
                        },
                        proof: ExpressionProof {
                            signature: row.get(6)?,
                            key: row.get(7)?,
                            anchor: None,
                        },
                        author: row.get(4)?,
                        timestamp: row.get(5)?,
                        status: Some(status.clone()),
                    };

                    Ok((link, status))
                },
            )
            .optional()?;
        Ok(link_expression)
    }

    pub fn get_all_links(
        &self,
        perspective_uuid: &str,
    ) -> Ad4mDbResult<Vec<(LinkExpression, LinkStatus)>> {
        let mut stmt = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link WHERE perspective = ?1 ORDER BY timestamp, source, predicate, target, author",
        )?;
        let link_iter = stmt.query_map(params![perspective_uuid], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(8)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        8,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            let link_expression = LinkExpression {
                data: Link {
                    source: row.get(1)?,
                    predicate: Self::normalize_predicate(row.get(2)?),
                    target: row.get(3)?,
                },
                proof: ExpressionProof {
                    signature: row.get(6)?,
                    key: row.get(7)?,
                    anchor: None,
                },
                author: row.get(4)?,
                timestamp: row.get(5)?,
                status: Some(status.clone()),
            };
            Ok((link_expression, status))
        })?;
        let links: Result<Vec<_>, _> = link_iter.collect();
        Ok(links?)
    }

    pub fn get_links_by_source(
        &self,
        perspective_uuid: &str,
        source: &str,
    ) -> Ad4mDbResult<Vec<(LinkExpression, LinkStatus)>> {
        let mut stmt = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link WHERE perspective = ?1 AND source = ?2 ORDER BY timestamp, predicate, target, author",
        )?;
        let link_iter = stmt.query_map(params![perspective_uuid, source], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(8)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        8,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            let link_expression = LinkExpression {
                data: Link {
                    source: row.get(1)?,
                    predicate: Self::normalize_predicate(row.get(2)?),
                    target: row.get(3)?,
                },
                proof: ExpressionProof {
                    signature: row.get(6)?,
                    key: row.get(7)?,
                    anchor: None,
                },
                author: row.get(4)?,
                timestamp: row.get(5)?,
                status: Some(status.clone()),
            };
            Ok((link_expression, status))
        })?;
        let links: Result<Vec<_>, _> = link_iter.collect();
        Ok(links?)
    }

    pub fn get_links_by_target(
        &self,
        perspective_uuid: &str,
        target: &str,
    ) -> Ad4mDbResult<Vec<(LinkExpression, LinkStatus)>> {
        let mut stmt = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link WHERE perspective = ?1 AND target = ?2 ORDER BY timestamp, source, predicate, author",
        )?;
        let link_iter = stmt.query_map(params![perspective_uuid, target], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(8)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        8,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            let link_expression = LinkExpression {
                data: Link {
                    source: row.get(1)?,
                    predicate: Self::normalize_predicate(row.get(2)?),
                    target: row.get(3)?,
                },
                proof: ExpressionProof {
                    signature: row.get(6)?,
                    key: row.get(7)?,
                    anchor: None,
                },
                author: row.get(4)?,
                timestamp: row.get(5)?,
                status: Some(status.clone()),
            };
            Ok((link_expression, status))
        })?;
        let links: Result<Vec<_>, _> = link_iter.collect();
        let result = links?;
        Ok(result)
    }

    pub fn get_links_by_predicate(
        &self,
        perspective_uuid: &str,
        predicate: &str,
    ) -> Ad4mDbResult<Vec<(LinkExpression, LinkStatus)>> {
        let mut stmt = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link WHERE perspective = ?1 AND predicate = ?2 ORDER BY timestamp, source, target, author",
        )?;
        let link_iter = stmt.query_map(params![perspective_uuid, predicate], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(8)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        8,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            let link_expression = LinkExpression {
                data: Link {
                    source: row.get(1)?,
                    predicate: Self::normalize_predicate(row.get(2)?),
                    target: row.get(3)?,
                },
                proof: ExpressionProof {
                    signature: row.get(6)?,
                    key: row.get(7)?,
                    anchor: None,
                },
                author: row.get(4)?,
                timestamp: row.get(5)?,
                status: Some(status.clone()),
            };
            Ok((link_expression, status))
        })?;
        let links: Result<Vec<_>, _> = link_iter.collect();
        Ok(links?)
    }

    /// Check if a perspective's links have been migrated from Rusqlite
    ///
    /// # Arguments
    /// * `perspective_uuid` - UUID of the perspective to check
    ///
    /// # Returns
    /// * `Ok(true)` if the perspective has been migrated
    /// * `Ok(false)` if the perspective has not been migrated yet
    pub fn is_perspective_migrated(&self, perspective_uuid: &str) -> Ad4mDbResult<bool> {
        let mut stmt = self.conn.prepare(
            "SELECT COUNT(*) FROM perspective_link_migration WHERE perspective_uuid = ?1",
        )?;
        let count: i64 = stmt.query_row(params![perspective_uuid], |row| row.get(0))?;
        Ok(count > 0)
    }

    /// Mark a perspective as having been migrated from Rusqlite
    ///
    /// This function is idempotent - calling it multiple times for the same perspective is safe.
    ///
    /// # Arguments
    /// * `perspective_uuid` - UUID of the perspective to mark as migrated
    pub fn mark_perspective_as_migrated(&self, perspective_uuid: &str) -> Ad4mDbResult<()> {
        let timestamp = chrono::Utc::now().to_rfc3339();
        self.conn.execute(
            "INSERT OR IGNORE INTO perspective_link_migration (perspective_uuid, migrated_at) VALUES (?1, ?2)",
            params![perspective_uuid, timestamp],
        )?;
        Ok(())
    }

    /// Delete all links for a perspective from Rusqlite storage
    ///
    /// This should only be called after successfully migrating links.
    ///
    /// # Arguments
    /// * `perspective_uuid` - UUID of the perspective whose links should be deleted
    ///
    /// # Returns
    /// The number of links that were deleted
    pub fn delete_all_links_for_perspective(&self, perspective_uuid: &str) -> Ad4mDbResult<usize> {
        let count = self.conn.execute(
            "DELETE FROM link WHERE perspective = ?1",
            params![perspective_uuid],
        )?;
        Ok(count)
    }

    pub fn add_pending_diff(
        &self,
        perspective_uuid: &str,
        diff: &PerspectiveDiff,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT INTO perspective_diff (perspective, additions, removals, is_pending)
             VALUES (?1, ?2, ?3, ?4)",
            params![
                perspective_uuid,
                serde_json::to_string(&diff.additions)?,
                serde_json::to_string(&diff.removals)?,
                true,
            ],
        )?;
        Ok(())
    }

    /// The oldest `max_count` queued diffs as one diff, and their row ids. See
    /// [`merge_pending_diffs`] for how the rows combine.
    pub fn get_pending_diffs(
        &self,
        perspective_uuid: &str,
        max_count: Option<usize>,
    ) -> Ad4mDbResult<(PerspectiveDiff, Vec<u64>)> {
        let (diffs, ids) = self
            .pending_diff_rows(perspective_uuid, max_count)?
            .into_iter()
            .unzip();
        Ok((merge_pending_diffs(diffs), ids))
    }

    /// The ids of the oldest `max_count` queued rows, oldest first; no row is parsed.
    pub fn pending_diff_ids(
        &self,
        perspective_uuid: &str,
        max_count: usize,
    ) -> Ad4mDbResult<Vec<u64>> {
        let mut stmt = self.conn.prepare(
            "SELECT id FROM perspective_diff WHERE perspective = ?1 AND is_pending = ?2 ORDER BY id LIMIT ?3",
        )?;
        let ids = stmt
            .query_map(params![perspective_uuid, true, max_count as i64], |row| {
                row.get::<_, u64>(0)
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(ids)
    }

    /// The queued rows among `ids`, merged oldest first as in `get_pending_diffs`.
    pub fn get_pending_diffs_among(
        &self,
        perspective_uuid: &str,
        ids: &[u64],
    ) -> Ad4mDbResult<PerspectiveDiff> {
        if ids.is_empty() {
            return Ok(merge_pending_diffs(Vec::new()));
        }
        let placeholders = vec!["?"; ids.len()].join(", ");
        let mut stmt = self.conn.prepare(&format!(
            "SELECT additions, removals, id FROM perspective_diff WHERE perspective = ? AND is_pending = ? AND id IN ({placeholders}) ORDER BY id"
        ))?;
        let mut values: Vec<&dyn rusqlite::ToSql> = vec![&perspective_uuid, &true];
        values.extend(ids.iter().map(|id| id as &dyn rusqlite::ToSql));
        let diffs = stmt
            .query_map(values.as_slice(), Self::pending_diff_row)?
            .map(|row| row.map(|(diff, _)| diff))
            .collect::<Result<Vec<_>, _>>()?;
        Ok(merge_pending_diffs(diffs))
    }

    /// The oldest `max_count` queued rows, oldest first.
    fn pending_diff_rows(
        &self,
        perspective_uuid: &str,
        max_count: Option<usize>,
    ) -> Ad4mDbResult<Vec<(PerspectiveDiff, u64)>> {
        let mut stmt = self.conn.prepare(
            "SELECT additions, removals, id FROM perspective_diff WHERE perspective = ?1 AND is_pending = ?2 ORDER BY id",
        )?;
        let diffs_iter = stmt.query_map(params![perspective_uuid, true], Self::pending_diff_row)?;
        let mut rows = Vec::new();
        for (count, diff_result) in diffs_iter.enumerate() {
            rows.push(diff_result?);
            if max_count.map(|max| count >= max - 1).unwrap_or(false) {
                break;
            }
        }
        Ok(rows)
    }

    /// One `perspective_diff` row selected as `additions, removals, id`.
    fn pending_diff_row(row: &rusqlite::Row) -> rusqlite::Result<(PerspectiveDiff, u64)> {
        let additions: Vec<LinkExpression> =
            serde_json::from_str(&row.get::<_, String>(0).unwrap()).unwrap();
        let removals: Vec<LinkExpression> =
            serde_json::from_str(&row.get::<_, String>(1).unwrap()).unwrap();
        let id = row.get::<_, u64>(2).unwrap();
        Ok((
            PerspectiveDiff {
                additions,
                removals,
            },
            id,
        ))
    }

    /// The oldest queued rows (at most `initial_count`, 100 by default) whose merged diff
    /// serializes to at most `max_bytes`, merged as in `get_pending_diffs`; the oldest row
    /// alone when it does not fit. The rows are chosen by their stored length, so only the
    /// chosen rows are parsed: a long queue of large rows is not read on every commit.
    pub fn get_pending_diffs_by_size(
        &self,
        perspective_uuid: &str,
        max_bytes: usize,
        initial_count: Option<usize>,
    ) -> Ad4mDbResult<(PerspectiveDiff, Vec<u64>)> {
        let mut stmt = self.conn.prepare(
            "SELECT id, length(CAST(additions AS BLOB)) + length(CAST(removals AS BLOB)) FROM perspective_diff WHERE perspective = ?1 AND is_pending = ?2 ORDER BY id LIMIT ?3",
        )?;
        let rows = stmt
            .query_map(
                params![perspective_uuid, true, initial_count.unwrap_or(100) as i64],
                |row| Ok((row.get::<_, u64>(0)?, row.get::<_, usize>(1)?)),
            )?
            .collect::<Result<Vec<_>, _>>()?;
        let mut ids = Vec::new();
        let mut bytes = 0;
        for (id, length) in rows {
            bytes += length;
            if bytes > max_bytes && !ids.is_empty() {
                break;
            }
            ids.push(id);
        }
        // The stored lengths only estimate the merged diff's: drop the newest row
        // until it fits.
        loop {
            let diff = self.get_pending_diffs_among(perspective_uuid, &ids)?;
            if ids.len() <= 1 || serde_json::to_string(&diff)?.len() <= max_bytes {
                return Ok((diff, ids));
            }
            ids.pop();
        }
    }

    pub fn clear_pending_diffs(&self, perspective_uuid: &str, ids: Vec<u64>) -> Ad4mDbResult<()> {
        let id_list = ids
            .iter()
            .map(|id| id.to_string())
            .collect::<Vec<String>>()
            .join(",");

        self.conn.execute(
            &format!(
                "DELETE FROM perspective_diff WHERE perspective = ?1 AND id IN ({})",
                id_list
            ),
            params![perspective_uuid],
        )?;
        Ok(())
    }

    /// How many rows of the perspective are queued, their stored bytes, and how many are
    /// parked. One aggregate over the perspective's rows; none is parsed.
    pub fn pending_diff_counts(&self, perspective_uuid: &str) -> Ad4mDbResult<PendingDiffCounts> {
        let counts = self.conn.query_row(
            "SELECT
                COALESCE(SUM(is_pending = 1), 0),
                COALESCE(SUM(CASE WHEN is_pending = 1
                    THEN length(CAST(additions AS BLOB)) + length(CAST(removals AS BLOB))
                    ELSE 0 END), 0),
                COALESCE(SUM(is_pending = 0), 0)
             FROM perspective_diff WHERE perspective = ?1",
            params![perspective_uuid],
            |row| {
                Ok(PendingDiffCounts {
                    queued: row.get(0)?,
                    queued_bytes: row.get(1)?,
                    parked: row.get(2)?,
                })
            },
        )?;
        Ok(counts)
    }

    /// Take diffs out of the pending queue without deleting them: the commit
    /// loop no longer sends them, and the rows stay for inspection, export and
    /// recovery.
    pub fn park_pending_diffs(&self, perspective_uuid: &str, ids: Vec<u64>) -> Ad4mDbResult<()> {
        let id_list = ids
            .iter()
            .map(|id| id.to_string())
            .collect::<Vec<String>>()
            .join(",");

        self.conn.execute(
            &format!(
                "UPDATE perspective_diff SET is_pending = ?2 WHERE perspective = ?1 AND id IN ({})",
                id_list
            ),
            params![perspective_uuid, false],
        )?;
        Ok(())
    }

    /// The additions of every diff of the perspective still in `perspective_diff`: queued
    /// (`is_pending = 1`, the commit loop sends them) or parked (`is_pending = 0`, never
    /// sent again). A sent diff's row is deleted. Their links stay in the store as
    /// Shared, but the fallback sync must not send them: the queue owns them.
    ///
    /// An imported row is stored without a shape check. A row whose additions do not
    /// read as links is skipped with a warning naming its id: failing the whole read
    /// would stop the fallback sync on every attempt.
    pub fn get_unsent_additions(
        &self,
        perspective_uuid: &str,
    ) -> Ad4mDbResult<Vec<LinkExpression>> {
        let mut stmt = self.conn.prepare(
            "SELECT id, additions FROM perspective_diff WHERE perspective = ?1 ORDER BY id",
        )?;
        let rows = stmt.query_map(params![perspective_uuid], |row| {
            Ok((row.get::<_, i64>(0)?, row.get::<_, String>(1)))
        })?;
        let mut additions = Vec::new();
        for row in rows {
            let (id, raw) = row?;
            // Each addition on its own: one malformed entry must not take the row's
            // readable links out of the exclusion set.
            let elements = raw
                .map_err(AnyError::from)
                .and_then(|raw| Ok(serde_json::from_str::<Vec<serde_json::Value>>(&raw)?));
            let elements = match elements {
                Ok(elements) => elements,
                Err(e) => {
                    log::warn!(
                        "perspective {}: skipping diff {}, its additions are not a list: {}",
                        perspective_uuid,
                        id,
                        e
                    );
                    continue;
                }
            };
            for element in elements {
                match serde_json::from_value::<LinkExpression>(element) {
                    Ok(link) => additions.push(link),
                    Err(e) => log::warn!(
                        "perspective {}: skipping an addition of diff {} that does not read as a link: {}",
                        perspective_uuid,
                        id,
                        e
                    ),
                }
            }
        }
        Ok(additions)
    }

    // Expression Methods

    pub fn _add_expression<T: Serialize>(
        &self,
        url: &str,
        expression: &Expression<T>,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT INTO expression (url, data)
             VALUES (?1, ?2)",
            params![url, serde_json::to_string(expression)?,],
        )?;
        Ok(())
    }

    pub fn _get_expression(
        &self,
        url: &str,
    ) -> Ad4mDbResult<Option<Expression<serde_json::Value>>> {
        let mut stmt = self
            .conn
            .prepare("SELECT data FROM expression WHERE url = ?1")?;
        let expression: Option<String> =
            stmt.query_row(params![url], |row| row.get(0)).optional()?;
        Ok(expression.map(|e| serde_json::from_str(&e).unwrap()))
    }

    /// Refuses `model` unless its endpoint exists, and gives the endpoint the capability
    /// the model's type needs when it lacks it: registering the model says the endpoint
    /// serves it.
    fn check_model_endpoint(&self, model: &ModelInput) -> Ad4mDbResult<()> {
        let endpoint = self.get_endpoint(&model.endpoint_id)?.ok_or_else(|| {
            InvalidModel(format!(
                "Model {:?}: no AI endpoint has id {}",
                model.name, model.endpoint_id
            ))
        })?;
        if model.remote_model.trim().is_empty() {
            return Err(InvalidModel(format!(
                "Model {:?}: remoteModel names the model on its endpoint and cannot be empty",
                model.name
            ))
            .into());
        }
        self.add_endpoint_capability(&endpoint, AiCapability::from(&model.model_type))
    }

    pub fn add_model(&self, model: &ModelInput) -> Ad4mDbResult<String> {
        self.check_model_endpoint(model)?;
        let id = uuid::Uuid::new_v4().to_string();
        self.conn.execute(
            &format!("INSERT INTO models ({MODEL_COLUMNS}) VALUES (?1, ?2, ?3, ?4, ?5, ?6)"),
            params![
                id,
                model.name,
                serde_json::to_string(&model.model_type)?,
                model.endpoint_id,
                model.remote_model,
                model.native_tools,
            ],
        )?;
        Ok(id)
    }

    pub fn get_model(&self, model_id: String) -> Ad4mDbResult<Option<Model>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {MODEL_COLUMNS} FROM models WHERE id = ?1"),
                params![model_id],
                model_from_row,
            )
            .optional()?)
    }

    pub fn get_models(&self) -> Ad4mDbResult<Vec<Model>> {
        let mut stmt = self
            .conn
            .prepare(&format!("SELECT {MODEL_COLUMNS} FROM models"))?;
        let models = stmt.query_map([], model_from_row)?;
        Ok(models.collect::<Result<_, _>>()?)
    }

    /// Replaces the model's settings with `model`.
    pub fn update_model(&self, id: &str, model: &ModelInput) -> Ad4mDbResult<()> {
        self.check_model_endpoint(model)?;
        self.conn.execute(
            "UPDATE models SET name = ?2, type = ?3, endpoint_id = ?4, remote_model = ?5,
                native_tools = ?6
             WHERE id = ?1",
            params![
                id,
                model.name,
                serde_json::to_string(&model.model_type)?,
                model.endpoint_id,
                model.remote_model,
                model.native_tools,
            ],
        )?;
        Ok(())
    }

    pub fn remove_model(&self, id: &str) -> Ad4mDbResult<()> {
        self.conn
            .execute("DELETE FROM models WHERE id = ?1", params![id])?;
        // A default left pointing at a removed model would name a model nobody can use.
        self.conn.execute(
            "DELETE FROM default_models WHERE model_id = ?1",
            params![id],
        )?;
        Ok(())
    }

    /// Make `model_id` the default for `model_type`. Refused unless the model exists and has
    /// that type, so an LLM cannot become the default embedding model.
    pub fn set_default_model(&self, model_type: ModelType, model_id: &str) -> Ad4mDbResult<()> {
        let model = self.get_model(model_id.to_string())?.ok_or_else(|| {
            InvalidDefaultModel(format!(
                "Cannot set default {:?} model: no model with id {}",
                model_type, model_id
            ))
        })?;
        if model.model_type != model_type {
            return Err(InvalidDefaultModel(format!(
                "Cannot set default {:?} model: model {} is a {:?} model",
                model_type, model_id, model.model_type
            ))
            .into());
        }
        self.conn.execute(
            "INSERT INTO default_models (model_type, model_id) 
             VALUES (?1, ?2)
             ON CONFLICT(model_type) DO UPDATE SET
             model_id = excluded.model_id",
            params![serde_json::to_string(&model_type).unwrap(), model_id],
        )?;
        Ok(())
    }

    pub fn get_default_model(&self, model_type: ModelType) -> Ad4mDbResult<Option<String>> {
        let mut stmt = self
            .conn
            .prepare("SELECT model_id FROM default_models WHERE model_type = ?1")?;
        let mut rows = stmt.query(params![serde_json::to_string(&model_type).unwrap()])?;

        if let Some(row) = rows.next()? {
            Ok(Some(row.get(0)?))
        } else {
            Ok(None)
        }
    }

    /// Runs `func` on the global instance. Tests only: executor code reaches the database
    /// through `crate::db_backend::db_backend()`, so a shared-mode executor serves it too.
    #[cfg(test)]
    pub fn with_global_instance<F, R>(func: F) -> R
    where
        F: FnOnce(&Ad4mDb) -> R,
    {
        let global_instance_arc = Ad4mDb::global_instance();
        let lock_result = global_instance_arc.lock();
        let ad4m_db_lock = lock_result.expect("Couldn't get lock on Ad4mDb");
        let ad4m_db_ref = ad4m_db_lock.as_ref().expect("Ad4mDb not initialized");
        func(ad4m_db_ref)
    }

    pub fn export_all_to_json(&self) -> Ad4mDbResult<serde_json::Value> {
        let mut export_data = serde_json::Map::new();

        // Export perspectives
        let perspectives: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT uuid, name, neighbourhood, shared_url, state, owners FROM perspective_handle")?
            .query_map([], |row| {
                let owners_json: Option<String> = row.get(5)?;
                let owners: Vec<String> = owners_json
                    .and_then(|json| serde_json::from_str(&json).ok())
                    .unwrap_or_default();
                Ok(serde_json::json!({
                    "uuid": row.get::<_, String>(0)?,
                    "name": row.get::<_, Option<String>>(1)?,
                    "neighbourhood": row.get::<_, Option<String>>(2)?,
                    "shared_url": row.get::<_, Option<String>>(3)?,
                    "state": row.get::<_, String>(4)?,
                    "owners": owners
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "perspectives".to_string(),
            serde_json::to_value(perspectives)?,
        );

        // Export links
        let links: Vec<(LinkSchema, String, String)> = self.conn.prepare(
            "SELECT perspective, source, predicate, target, author, timestamp, signature, key, status FROM link"
        )?.query_map([], |row| {
            Ok((
                LinkSchema {
                    perspective: row.get(0)?,
                    link_expression: serde_json::Value::Null, // Will be constructed from fields
                    source: row.get(1)?,
                    predicate: row.get(2)?,
                    target: row.get(3)?,
                    author: row.get(4)?,
                    timestamp: row.get(5)?,
                    status: row.get(8)?,
                },
                row.get::<_, String>(6)?, // signature
                row.get::<_, String>(7)?, // key
            ))
        })?.collect::<Result<Vec<_>, _>>()?;

        export_data.insert("links".to_string(), serde_json::to_value(links)?);

        // Export expressions
        let expressions: Vec<ExpressionSchema> = self
            .conn
            .prepare("SELECT url, data FROM expression")?
            .query_map([], |row| {
                Ok(ExpressionSchema {
                    url: row.get(0)?,
                    data: serde_json::from_str(&row.get::<_, String>(1)?)
                        .unwrap_or(serde_json::Value::Null),
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "expressions".to_string(),
            serde_json::to_value(expressions)?,
        );

        // Export perspective_diffs
        let diffs: Vec<serde_json::Value> = self.conn.prepare(
            "SELECT perspective, additions, removals, is_pending FROM perspective_diff"
        )?.query_map([], |row| {
            Ok(serde_json::json!({
                "perspective": row.get::<_, String>(0)?,
                "additions": serde_json::from_str::<serde_json::Value>(&row.get::<_, String>(1)?).unwrap_or(serde_json::Value::Null),
                "removals": serde_json::from_str::<serde_json::Value>(&row.get::<_, String>(2)?).unwrap_or(serde_json::Value::Null),
                "is_pending": row.get::<_, bool>(3)?
            }))
        })?.collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "perspective_diffs".to_string(),
            serde_json::to_value(diffs)?,
        );

        // Export notifications
        let notifications: Vec<serde_json::Value> = self.conn.prepare(
            "SELECT id, description, appName, appUrl, appIconPath, trigger, perspective_ids, webhookUrl, webhookAuth, granted, owner_did FROM notifications"
        )?.query_map([], |row| {
            Ok(serde_json::json!({
                "id": row.get::<_, String>(0)?,
                "description": row.get::<_, String>(1)?,
                "app_name": row.get::<_, String>(2)?,
                "app_url": row.get::<_, String>(3)?,
                "app_icon_path": row.get::<_, String>(4)?,
                "trigger": row.get::<_, String>(5)?,
                "perspective_ids": row.get::<_, String>(6)?,
                "webhook_url": row.get::<_, String>(7)?,
                "webhook_auth": row.get::<_, String>(8)?,
                "granted": row.get::<_, bool>(9)?,
                "owner_did": row.get::<_, String>(10)?
            }))
        })?.collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "notifications".to_string(),
            serde_json::to_value(notifications)?,
        );

        // Export tasks
        let tasks: Vec<serde_json::Value> = self.conn.prepare(
            "SELECT id, name, model_id, system_prompt, prompt_examples, metadata, created_at, updated_at, agent_did FROM tasks"
        )?.query_map([], |row| {
            Ok(serde_json::json!({
                "id": row.get::<_, String>(0)?,
                "name": row.get::<_, String>(1)?,
                "model_id": row.get::<_, String>(2)?,
                "system_prompt": row.get::<_, String>(3)?,
                "prompt_examples": serde_json::from_str::<serde_json::Value>(&row.get::<_, String>(4)?).unwrap_or(serde_json::Value::Null),
                "metadata": row.get::<_, Option<String>>(5)?,
                "created_at": row.get::<_, String>(6)?,
                "updated_at": row.get::<_, String>(7)?,
                "agent_did": row.get::<_, Option<String>>(8)?
            }))
        })?.collect::<Result<Vec<_>, _>>()?;
        export_data.insert("tasks".to_string(), serde_json::to_value(tasks)?);

        // Export AI endpoints, keys included as the database holds them.
        export_data.insert("ai_endpoints".to_string(), self.export_endpoints()?.into());

        // Export models
        let models: Vec<serde_json::Value> = self
            .get_models()?
            .iter()
            .map(|model| {
                serde_json::json!({
                    "id": model.id,
                    "name": model.name,
                    "model_type": serde_json::to_string(&model.model_type).unwrap_or_default(),
                    "endpoint_id": model.endpoint_id,
                    "remote_model": model.remote_model,
                    "native_tools": model.native_tools,
                })
            })
            .collect();
        export_data.insert("models".to_string(), serde_json::to_value(models)?);

        // Export default_models
        let default_models: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT model_type, model_id FROM default_models")?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "model_type": row.get::<_, String>(0)?,
                    "model_id": row.get::<_, String>(1)?
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "default_models".to_string(),
            serde_json::to_value(default_models)?,
        );

        // Export users
        let users: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT email, did, password_hash, last_seen, remaining_credits, hot_wallet_address, free_access FROM users")?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "email": row.get::<_, Option<String>>(0)?,
                    "did": row.get::<_, String>(1)?,
                    "password_hash": row.get::<_, Option<String>>(2)?,
                    "last_seen": row.get::<_, Option<i64>>(3)?,
                    "remaining_credits": row.get::<_, Option<f64>>(4)?,
                    "hot_wallet_address": row.get::<_, Option<String>>(5)?,
                    "free_access": row.get::<_, Option<bool>>(6)?
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert("users".to_string(), serde_json::to_value(users)?);

        // Export friends
        let mut stmt = self.conn.prepare("SELECT friend FROM friends")?;
        let friends: Vec<String> = stmt
            .query_map([], |row| row.get(0))?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert("friends".to_string(), serde_json::to_value(friends)?);

        // Export trusted agents
        let mut stmt = self.conn.prepare("SELECT agent FROM trusted_agent")?;
        let agents: Vec<String> = stmt
            .query_map([], |row| row.get(0))?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert("trusted_agents".to_string(), serde_json::to_value(agents)?);

        // Export known link languages
        let mut stmt = self
            .conn
            .prepare("SELECT language FROM known_link_languages")?;
        let languages: Vec<String> = stmt
            .query_map([], |row| row.get(0))?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "known_link_languages".to_string(),
            serde_json::to_value(languages)?,
        );

        // Export host_rates
        let host_rates: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT description, price_in_hot FROM host_rates")?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "description": row.get::<_, String>(0)?,
                    "price_in_hot": row.get::<_, f64>(1)?
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert("host_rates".to_string(), serde_json::to_value(host_rates)?);

        // Export payment_requests
        let payment_requests: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT id, agent_did, amount_hot, proposal_action_hash, status, created_at, completed_at FROM payment_requests")?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "id": row.get::<_, i64>(0)?,
                    "agent_did": row.get::<_, String>(1)?,
                    "amount_hot": row.get::<_, String>(2)?,
                    "proposal_action_hash": row.get::<_, String>(3)?,
                    "status": row.get::<_, String>(4)?,
                    "created_at": row.get::<_, String>(5)?,
                    "completed_at": row.get::<_, Option<String>>(6)?
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "payment_requests".to_string(),
            serde_json::to_value(payment_requests)?,
        );

        // Export pending_sends
        let pending_sends: Vec<serde_json::Value> = self
            .conn
            .prepare("SELECT id, recipient, amount_hot, proposal_action_hash, status, created_at, completed_at FROM pending_sends")?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "id": row.get::<_, i64>(0)?,
                    "recipient": row.get::<_, String>(1)?,
                    "amount_hot": row.get::<_, String>(2)?,
                    "proposal_action_hash": row.get::<_, String>(3)?,
                    "status": row.get::<_, String>(4)?,
                    "created_at": row.get::<_, String>(5)?,
                    "completed_at": row.get::<_, Option<String>>(6)?
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        export_data.insert(
            "pending_sends".to_string(),
            serde_json::to_value(pending_sends)?,
        );

        // Export unyt_settlements
        export_data.insert(
            "unyt_settlements".to_string(),
            serde_json::to_value(self.export_unyt_settlements()?)?,
        );

        Ok(serde_json::Value::Object(export_data))
    }

    /// The billing half of [`Ad4mDb::import_from_json`]: users (with balances), the
    /// settlement ledger and the tracked payment requests. The caller runs it inside one
    /// transaction; every error returns, so the caller drops the transaction and nothing
    /// of the three is changed.
    fn import_billing(
        &self,
        data: &serde_json::Map<String, serde_json::Value>,
        result: &mut ImportResult,
    ) -> Ad4mDbResult<()> {
        // A missing ledger is not an empty one. An export from before the table existed
        // carries balances and no dedup rows: replacing the ledger with nothing would let a
        // redelivered signal credit a payment the restored balance already contains. Only
        // an explicit array replaces payment history, and an empty one is an empty ledger.
        let settlements = data
            .get("unyt_settlements")
            .filter(|rows| rows.is_array())
            .ok_or_else(|| {
                anyhow::anyhow!(
                    "Import without an unyt_settlements ledger: the balances and the \
                     settlement records must come from the same snapshot"
                )
            })?;
        let users = match data.get("users") {
            None => None,
            Some(users) => Some(
                serde_json::from_value::<Vec<serde_json::Value>>(users.clone())
                    .map_err(|e| anyhow::anyhow!("Failed to parse users: {}", e))?,
            ),
        };
        self.refuse_target_only_billing_users(users.as_deref())?;
        if let Some(users) = users {
            result.users.total = users.len() as i32;
            log::debug!("Importing {} users", users.len());
            for user in users {
                let did = user["did"]
                    .as_str()
                    .filter(|did| !did.is_empty())
                    .ok_or_else(|| anyhow::anyhow!("User without a did in import"))?;
                // Exports from before accounts were keyed by DID name the email `username`.
                let email = user["email"]
                    .as_str()
                    .or_else(|| user["username"].as_str())
                    .filter(|email| !email.is_empty());
                // A balance is a number or null (no balance yet); anything else is a
                // corrupt snapshot and fails the whole import, never a silent NULL.
                let remaining_credits = match &user["remaining_credits"] {
                    serde_json::Value::Null => None,
                    serde_json::Value::Number(n) => Some(n.as_f64().ok_or_else(|| {
                        anyhow::anyhow!("User {} has an invalid remaining_credits", did)
                    })?),
                    other => {
                        return Err(anyhow::anyhow!(
                            "User {} has a non-numeric remaining_credits {} in import",
                            did,
                            other
                        ))
                    }
                };
                self.conn
                    .execute(
                        "INSERT OR REPLACE INTO users (email, did, password_hash, last_seen, remaining_credits, hot_wallet_address, free_access)
                            VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)",
                        params![
                            email,
                            did,
                            user["password_hash"].as_str().filter(|hash| !hash.is_empty()),
                            user["last_seen"].as_i64(),
                            remaining_credits,
                            user["hot_wallet_address"].as_str(),
                            user["free_access"].as_bool()
                        ],
                    )
                    .map_err(|e| anyhow::anyhow!("Failed to import user {}: {}", did, e))?;
                result.users.imported += 1;
            }
        }
        self.replace_unyt_settlements(settlements)?;
        self.replace_payment_requests(data.get("payment_requests"))?;
        Ok(())
    }

    /// Fails closed, before any billing write: the restore replaces the whole settlement
    /// ledger and request history, so a target user that is not in the snapshot would keep
    /// state that depended on the replaced history. Settlement rows do not name their user
    /// (ad-hoc settlements and their dedup history are global), so per-user detection of
    /// "has history" is impossible: a zero-balance user with no tracked request can still
    /// own a pending ad-hoc settlement or a spent ad-hoc dedup row. Therefore ANY target
    /// user not named in the snapshot's `users` refuses the import, whatever their
    /// balance. A missing or empty `users` section names nobody, so it is refused whenever
    /// the target has users. The executor's main agent is not a `users` row, so it never
    /// blocks a restore.
    fn refuse_target_only_billing_users(
        &self,
        snapshot_users: Option<&[serde_json::Value]>,
    ) -> Ad4mDbResult<()> {
        let named: std::collections::HashSet<&str> = snapshot_users
            .unwrap_or(&[])
            .iter()
            .filter_map(|u| u.get("did").and_then(|n| n.as_str()))
            .collect();
        let mut stmt = self
            .conn
            .prepare("SELECT COALESCE(email, did), did FROM users ORDER BY did")?;
        let missing: Vec<String> = stmt
            .query_map([], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
            })?
            .collect::<Result<Vec<_>, _>>()?
            .into_iter()
            .filter(|(_, did)| !named.contains(did.as_str()))
            .map(|(name, _)| name)
            .collect();
        if !missing.is_empty() {
            return Err(anyhow::anyhow!(
                "Import refused: the snapshot replaces the whole billing history but does not \
                 contain these users of this executor: {}. Settlement history is not per \
                 user, so every user must be in the snapshot. Restore a snapshot that \
                 includes them; nothing was changed",
                missing.join(", ")
            ));
        }
        Ok(())
    }

    /// Replaces every tracked payment request with the snapshot's rows (`None`: none).
    /// Part of the billing restore, so a request's status always matches the balance and
    /// the settlement ledger it was exported with. A row that cannot be stored fails the
    /// restore.
    fn replace_payment_requests(&self, rows: Option<&serde_json::Value>) -> Ad4mDbResult<()> {
        let rows: Vec<serde_json::Value> = match rows {
            None | Some(serde_json::Value::Null) => Vec::new(),
            Some(rows) => serde_json::from_value(rows.clone())
                .map_err(|e| anyhow::anyhow!("Invalid payment_requests in import: {}", e))?,
        };
        self.conn.execute("DELETE FROM payment_requests", [])?;
        self.conn.execute("DELETE FROM payment_intent_cells", [])?;
        log::debug!("Importing {} payment_requests", rows.len());
        for req in rows {
            let field = |name: &str| {
                req[name]
                    .as_str()
                    .ok_or_else(|| anyhow::anyhow!("payment_request without {} in import", name))
            };
            let status = field("status")?;
            if !matches!(status, "pending" | "completed" | "rejected") {
                return Err(anyhow::anyhow!(
                    "payment_request has unknown status {:?} in import",
                    status
                ));
            }
            self.conn.execute(
                "INSERT INTO payment_requests (agent_did, amount_hot, proposal_action_hash, status, created_at, completed_at)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
                params![
                    field("agent_did")?,
                    field("amount_hot")?,
                    field("proposal_action_hash")?,
                    status,
                    field("created_at")?,
                    req["completed_at"].as_str()
                ],
            )?;
        }
        Ok(())
    }

    pub fn import_from_json(
        &self,
        data: serde_json::Value,
        main_agent_did: Option<&str>,
    ) -> Ad4mDbResult<ImportResult> {
        log::info!("Importing DB data from JSON");
        let data = data
            .as_object()
            .ok_or_else(|| anyhow::anyhow!("Invalid JSON data"))?;

        let mut result = ImportResult::new();

        // Billing restore policy (first, before any other section writes, so a failed
        // billing restore leaves the whole database untouched): the users' balances, the `unyt_settlements` dedup
        // ledger and the tracked `payment_requests` come from the same snapshot, in one
        // transaction. A snapshot that carries any of them replaces all three: the
        // existing settlement and request rows are deleted and the snapshot's rows are
        // inserted. Mixing a restored balance with the target's own rows loses or doubles
        // credits: a local `settled` row or a local `completed` request over an older
        // balance blocks the missing credit, and a local `pending` row under a balance
        // that already includes the payment credits it twice. Any failure in this block (a
        // snapshot without a settlement ledger, a user row that cannot be parsed or stored,
        // a bad settlement or request row) fails the import and rolls all three back.
        let restores_billing = data.contains_key("users")
            || data.contains_key("unyt_settlements")
            || data.contains_key("payment_requests");
        if restores_billing {
            let tx = begin_write(&self.conn)?;
            self.import_billing(data, &mut result)?;
            tx.commit()?;
        }

        // Import perspectives first since other items may depend on them
        if let Some(perspectives) = data.get("perspectives") {
            match serde_json::from_value::<Vec<serde_json::Value>>(perspectives.clone()) {
                Ok(perspectives) => {
                    result.perspectives.total = perspectives.len() as i32;
                    log::info!("Importing {} perspectives", perspectives.len());
                    for perspective in perspectives {
                        let name = perspective
                            .get("name")
                            .and_then(|n| n.as_str())
                            .unwrap_or("<unknown>");
                        let uuid = perspective
                            .get("uuid")
                            .and_then(|u| u.as_str())
                            .unwrap_or("<unknown>");
                        let result_status = {
                            let state = if perspective.get("shared_url").is_some() {
                                serde_json::to_string(
                                    &PerspectiveState::NeighbourhoodCreationInitiated,
                                )
                            } else {
                                serde_json::to_string(&PerspectiveState::Private)
                            }
                            .expect("to serialize PerspectiveState");

                            let owners_json =
                                match perspective.get("owners").and_then(|o| o.as_array()) {
                                    Some(arr) => {
                                        let owners: Vec<String> = arr
                                            .iter()
                                            .filter_map(|v| v.as_str().map(|s| s.to_string()))
                                            .collect();
                                        serde_json::to_string(&owners)
                                            .unwrap_or_else(|_| "[]".to_string())
                                    }
                                    None => "[]".to_string(),
                                };

                            self.conn.execute(
                                "INSERT INTO perspective_handle (uuid, name, neighbourhood, shared_url, state, owners) VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
                                params![
                                    perspective["uuid"].as_str().unwrap_or(Uuid::new_v4().to_string().as_str()),
                                    perspective["name"].as_str(),
                                    perspective.get("neighbourhood").and_then(|n| n.as_str()),
                                    perspective["shared_url"].as_str(),
                                    perspective["state"].as_str().unwrap_or(state.as_str()),
                                    owners_json
                                ],
                            )
                        };

                        match result_status {
                            Ok(_) => {
                                result.perspectives.imported += 1;
                                log::info!("Successfully imported perspective: {} ({})", name, uuid)
                            }
                            Err(e) => {
                                result.perspectives.failed += 1;
                                result.perspectives.errors.push(format!(
                                    "Failed to import perspective {} ({}): {}",
                                    name, uuid, e
                                ));
                                log::warn!(
                                    "Failed to import perspective {} ({}): {}",
                                    name,
                                    uuid,
                                    e
                                )
                            }
                        }
                    }
                }
                Err(e) => {
                    result.perspectives.failed = 1;
                    result
                        .perspectives
                        .errors
                        .push(format!("Failed to parse perspectives: {}", e));
                    log::warn!("Failed to parse perspectives: {}", e)
                }
            }
        }

        // Import links
        if let Some(links) = data.get("links") {
            match serde_json::from_value::<Vec<(LinkSchema, String, String)>>(links.clone()) {
                Ok(links) => {
                    result.links.total = links.len() as i32;
                    log::debug!("Importing {} links", links.len());
                    for (link, signature, key) in links {
                        match self.conn.execute(
                            "INSERT OR IGNORE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status) VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
                            params![
                                link.perspective,
                                link.source,
                                link.predicate,
                                link.target,
                                link.author,
                                link.timestamp,
                                signature,
                                key,
                                link.status
                            ],
                        ) {
                            Ok(_) => result.links.imported += 1,
                            Err(e) => {
                                result.links.failed += 1;
                                result.links.errors.push(format!("Failed to import link: {}", e));
                                log::warn!("Failed to import link: {}", e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.links.failed = 1;
                    result
                        .links
                        .errors
                        .push(format!("Failed to parse links: {}", e));
                    log::warn!("Failed to parse links: {}", e)
                }
            }
        }

        // Import expressions
        if let Some(expressions) = data.get("expressions") {
            match serde_json::from_value::<Vec<ExpressionSchema>>(expressions.clone()) {
                Ok(expressions) => {
                    result.expressions.total = expressions.len() as i32;
                    log::debug!("Importing {} expressions", expressions.len());
                    for expr in expressions {
                        match self.conn.execute(
                            "INSERT INTO expression (url, data) VALUES (?1, ?2)",
                            params![expr.url, expr.data.to_string()],
                        ) {
                            Ok(_) => result.expressions.imported += 1,
                            Err(e) => {
                                result.expressions.failed += 1;
                                result.expressions.errors.push(format!(
                                    "Failed to import expression {}: {}",
                                    expr.url, e
                                ));
                                log::warn!("Failed to import expression {}: {}", expr.url, e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.expressions.failed = 1;
                    result
                        .expressions
                        .errors
                        .push(format!("Failed to parse expressions: {}", e));
                    log::warn!("Failed to parse expressions: {}", e)
                }
            }
        }

        // Import perspective_diffs
        if let Some(diffs) = data.get("perspective_diffs") {
            match serde_json::from_value::<Vec<serde_json::Value>>(diffs.clone()) {
                Ok(diffs) => {
                    result.perspective_diffs.total = diffs.len() as i32;
                    log::debug!("Importing {} perspective_diffs", diffs.len());
                    for diff in diffs {
                        let perspective_id = diff["perspective"].as_str().unwrap_or("");

                        // Check if perspective exists
                        let perspective_exists = self
                            .conn
                            .query_row(
                                "SELECT 1 FROM perspective_handle WHERE uuid = ?1",
                                params![perspective_id],
                                |_| Ok(true),
                            )
                            .optional()
                            .unwrap_or(Some(false))
                            .unwrap_or(false);

                        if !perspective_exists {
                            result.perspective_diffs.omitted += 1;
                            log::info!("Omitting perspective diff import because perspective {} does not exist", perspective_id);
                            continue;
                        }

                        match self.conn.execute(
                            "INSERT INTO perspective_diff (perspective, additions, removals, is_pending) VALUES (?1, ?2, ?3, ?4)",
                            params![
                                perspective_id,
                                diff["additions"].to_string(),
                                diff["removals"].to_string(),
                                diff["is_pending"].as_bool().unwrap_or(false)
                            ],
                        ) {
                            Ok(_) => result.perspective_diffs.imported += 1,
                            Err(e) => {
                                result.perspective_diffs.failed += 1;
                                result.perspective_diffs.errors.push(format!("Failed to import perspective diff: {}", e));
                                log::warn!("Failed to import perspective diff: {}", e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.perspective_diffs.failed = 1;
                    result
                        .perspective_diffs
                        .errors
                        .push(format!("Failed to parse perspective diffs: {}", e));
                    log::warn!("Failed to parse perspective diffs: {}", e)
                }
            }
        }

        // Import AI endpoints, before the models that name them
        if let Some(endpoints) = data.get("ai_endpoints") {
            match serde_json::from_value::<Vec<serde_json::Value>>(endpoints.clone()) {
                Ok(endpoints) => {
                    result.ai_endpoints.total = endpoints.len() as i32;
                    for endpoint in endpoints {
                        let name = endpoint["name"].as_str().unwrap_or("<unknown>").to_string();
                        if let Err(e) = self.import_endpoint(&endpoint) {
                            result.ai_endpoints.failed += 1;
                            result
                                .ai_endpoints
                                .errors
                                .push(format!("Failed to import AI endpoint {name}: {e}"));
                            log::warn!("Failed to import AI endpoint {name}: {e}");
                        } else {
                            result.ai_endpoints.imported += 1;
                        }
                    }
                }
                Err(e) => {
                    result.ai_endpoints.failed = 1;
                    result
                        .ai_endpoints
                        .errors
                        .push(format!("Failed to parse AI endpoints: {e}"));
                    log::warn!("Failed to parse AI endpoints: {e}")
                }
            }
        }

        // Import models
        if let Some(models) = data.get("models") {
            match serde_json::from_value::<Vec<serde_json::Value>>(models.clone()) {
                Ok(models) => {
                    result.models.total = models.len() as i32;
                    log::debug!("Importing {} models", models.len());
                    for model in models {
                        let name = model["name"].as_str().unwrap_or("<unknown>").to_string();
                        match self.import_model(&model) {
                            Ok(true) => result.models.imported += 1,
                            Ok(false) => result.models.omitted += 1,
                            Err(e) => {
                                result.models.failed += 1;
                                result
                                    .models
                                    .errors
                                    .push(format!("Failed to import model {name}: {e}"));
                                log::warn!("Failed to import model {name}: {e}")
                            }
                        }
                    }
                }
                Err(e) => {
                    result.models.failed = 1;
                    result
                        .models
                        .errors
                        .push(format!("Failed to parse models: {}", e));
                    log::warn!("Failed to parse models: {}", e)
                }
            }
        }

        // Import default_models
        if let Some(default_models) = data.get("default_models") {
            match serde_json::from_value::<Vec<serde_json::Value>>(default_models.clone()) {
                Ok(default_models) => {
                    result.default_models.total = default_models.len() as i32;
                    log::debug!("Importing {} default model mappings", default_models.len());
                    for default_model in default_models {
                        let model_type =
                            default_model["model_type"].as_str().unwrap_or("<unknown>");
                        // Only a default whose model is here: a local model is left out.
                        match self.conn.execute(
                            "INSERT INTO default_models (model_type, model_id)
                             SELECT ?1, ?2 WHERE EXISTS (SELECT 1 FROM models WHERE id = ?2)",
                            params![
                                default_model["model_type"].as_str().unwrap_or(""),
                                default_model["model_id"].as_str().unwrap_or("")
                            ],
                        ) {
                            Ok(0) => {
                                result.default_models.omitted += 1;
                                log::warn!(
                                    "Default {model_type} model of the import is not on this \
                                     executor: it is left out"
                                )
                            }
                            Ok(_) => result.default_models.imported += 1,
                            Err(e) => {
                                result.default_models.failed += 1;
                                result.default_models.errors.push(format!(
                                    "Failed to import default model mapping for type {}: {}",
                                    model_type, e
                                ));
                                log::warn!(
                                    "Failed to import default model mapping for type {}: {}",
                                    model_type,
                                    e
                                )
                            }
                        }
                    }
                }
                Err(e) => {
                    result.default_models.failed = 1;
                    result
                        .default_models
                        .errors
                        .push(format!("Failed to parse default models: {}", e));
                    log::warn!("Failed to parse default models: {}", e)
                }
            }
        }

        // Import tasks
        if let Some(tasks) = data.get("tasks") {
            match serde_json::from_value::<Vec<serde_json::Value>>(tasks.clone()) {
                Ok(tasks) => {
                    result.tasks.total = tasks.len() as i32;
                    log::debug!("Importing {} tasks", tasks.len());
                    for task in tasks {
                        let name = task
                            .get("name")
                            .and_then(|n| n.as_str())
                            .unwrap_or("<unknown>");
                        match self.conn.execute(
                            "INSERT OR REPLACE INTO tasks (id, name, model_id, system_prompt, prompt_examples, metadata, created_at, updated_at, agent_did)
                                VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9)",
                            params![
                                task["id"].as_str().unwrap_or(""),
                                task["name"].as_str().unwrap_or(""),
                                task["model_id"].as_str().unwrap_or(""),
                                task["system_prompt"].as_str().unwrap_or(""),
                                task["prompt_examples"].to_string(),
                                task["metadata"].as_str(),
                                task["created_at"].as_str().unwrap_or(""),
                                task["updated_at"].as_str().unwrap_or(""),
                                task["agent_did"].as_str()
                            ],
                        ) {
                            Ok(_) => result.tasks.imported += 1,
                            Err(e) => {
                                result.tasks.failed += 1;
                                result.tasks.errors.push(format!("Failed to import task {}: {}", name, e));
                                log::warn!("Failed to import task {}: {}", name, e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.tasks.failed = 1;
                    result
                        .tasks
                        .errors
                        .push(format!("Failed to parse tasks: {}", e));
                    log::warn!("Failed to parse tasks: {}", e)
                }
            }
        }

        // Don't need model_status, see above in export
        // if let Some(model_status) = data.get("model_status") {
        //     let model_status: Vec<serde_json::Value> =
        //         serde_json::from_value(model_status.clone())?;
        //     log::debug!("Importing {} model_status", model_status.len());
        //     for status in model_status {
        //         self.conn.execute(
        //             "INSERT INTO model_status (model, progress, status, downloaded, loaded) VALUES (?1, ?2, ?3, ?4, ?5)",
        //             params![
        //                 status["model"].as_str().unwrap_or(""),
        //                 status["progress"].as_f64().unwrap_or(0.0),
        //                 status["status"].as_str().unwrap_or(""),
        //                 status["downloaded"].as_bool().unwrap_or(false),
        //                 status["loaded"].as_bool().unwrap_or(false)
        //             ],
        //         )?;
        //     }
        // }

        // Import notifications (after users: older exports name their owner by email)
        if let Some(notifications) = data.get("notifications") {
            match serde_json::from_value::<Vec<serde_json::Value>>(notifications.clone()) {
                Ok(notifications) => {
                    result.notifications.total = notifications.len() as i32;
                    log::debug!("Importing {} notifications", notifications.len());
                    for notification in notifications {
                        let id = notification
                            .get("id")
                            .and_then(|id| id.as_str())
                            .unwrap_or("<unknown>");
                        // Exports of older executors name the owner by email (null: the main agent).
                        let owner = match (
                            notification["owner_did"].as_str(),
                            notification["user_email"].as_str(),
                        ) {
                            (Some(did), _) => Some(did.to_string()),
                            (None, Some(email)) => self
                                .get_user(email)
                                .ok()
                                .map(|u| u.did)
                                .filter(|d| !d.is_empty()),
                            (None, None) => main_agent_did.map(str::to_string),
                        };
                        let Some(owner) = owner else {
                            result.notifications.failed += 1;
                            let error = format!("Failed to import notification {}: no owner", id);
                            log::warn!("{}", error);
                            result.notifications.errors.push(error);
                            continue;
                        };
                        match self.conn.execute(
                            "INSERT INTO notifications (id, description, appName, appUrl, appIconPath, trigger, perspective_ids, webhookUrl, webhookAuth, granted, owner_did)
                             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11)",
                            params![
                                notification["id"].as_str().unwrap_or(""),
                                notification["description"].as_str().unwrap_or(""),
                                notification["app_name"].as_str().unwrap_or(""),
                                notification["app_url"].as_str().unwrap_or(""),
                                notification["app_icon_path"].as_str().unwrap_or(""),
                                notification["trigger"].as_str().unwrap_or(""),
                                notification["perspective_ids"].as_str().unwrap_or(""),
                                notification["webhook_url"].as_str().unwrap_or(""),
                                notification["webhook_auth"].as_str().unwrap_or(""),
                                notification["granted"].as_bool().unwrap_or(false),
                                owner,
                            ],
                        ) {
                            Ok(_) => result.notifications.imported += 1,
                            Err(e) => {
                                result.notifications.failed += 1;
                                result.notifications.errors.push(format!("Failed to import notification {}: {}", id, e));
                                log::warn!("Failed to import notification {}: {}", id, e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.notifications.failed = 1;
                    result
                        .notifications
                        .errors
                        .push(format!("Failed to parse notifications: {}", e));
                    log::warn!("Failed to parse notifications: {}", e)
                }
            }
        }

        // Import friends
        if let Some(friends) = data.get("friends") {
            match serde_json::from_value::<Vec<String>>(friends.clone()) {
                Ok(friends) => {
                    result.friends.total = friends.len() as i32;
                    log::debug!("Importing {} friends", friends.len());
                    for friend in friends {
                        match self
                            .conn
                            .execute("INSERT INTO friends (friend) VALUES (?1)", params![friend])
                        {
                            Ok(_) => result.friends.imported += 1,
                            Err(e) => {
                                result.friends.failed += 1;
                                result
                                    .friends
                                    .errors
                                    .push(format!("Failed to import friend {}: {}", friend, e));
                                log::warn!("Failed to import friend {}: {}", friend, e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.friends.failed = 1;
                    result
                        .friends
                        .errors
                        .push(format!("Failed to parse friends: {}", e));
                    log::warn!("Failed to parse friends: {}", e)
                }
            }
        }

        // Import trusted agents
        if let Some(agents) = data.get("trusted_agents") {
            match serde_json::from_value::<Vec<String>>(agents.clone()) {
                Ok(agents) => {
                    result.trusted_agents.total = agents.len() as i32;
                    log::debug!("Importing {} trusted agents", agents.len());
                    for agent in agents {
                        match self.conn.execute(
                            "INSERT INTO trusted_agent (agent) VALUES (?1)",
                            params![agent],
                        ) {
                            Ok(_) => result.trusted_agents.imported += 1,
                            Err(e) => {
                                result.trusted_agents.failed += 1;
                                result.trusted_agents.errors.push(format!(
                                    "Failed to import trusted agent {}: {}",
                                    agent, e
                                ));
                                log::warn!("Failed to import trusted agent {}: {}", agent, e)
                            }
                        }
                    }
                }
                Err(e) => {
                    result.trusted_agents.failed = 1;
                    result
                        .trusted_agents
                        .errors
                        .push(format!("Failed to parse trusted agents: {}", e));
                    log::warn!("Failed to parse trusted agents: {}", e)
                }
            }
        }

        // Import known link languages
        if let Some(languages) = data.get("known_link_languages") {
            match serde_json::from_value::<Vec<String>>(languages.clone()) {
                Ok(languages) => {
                    result.known_link_languages.total = languages.len() as i32;
                    log::debug!("Importing {} known link languages", languages.len());
                    for language in languages {
                        match self.conn.execute(
                            "INSERT INTO known_link_languages (language) VALUES (?1)",
                            params![language],
                        ) {
                            Ok(_) => result.known_link_languages.imported += 1,
                            Err(e) => {
                                result.known_link_languages.failed += 1;
                                result.known_link_languages.errors.push(format!(
                                    "Failed to import known link language {}: {}",
                                    language, e
                                ));
                                log::warn!(
                                    "Failed to import known link language {}: {}",
                                    language,
                                    e
                                )
                            }
                        }
                    }
                }
                Err(e) => {
                    result.known_link_languages.failed = 1;
                    result
                        .known_link_languages
                        .errors
                        .push(format!("Failed to parse known link languages: {}", e));
                    log::warn!("Failed to parse known link languages: {}", e)
                }
            }
        }

        // Import host_rates
        if let Some(host_rates) = data.get("host_rates") {
            if let Ok(rates) = serde_json::from_value::<Vec<serde_json::Value>>(host_rates.clone())
            {
                log::debug!("Importing {} host_rates", rates.len());
                for rate in rates {
                    if let Err(e) = self.conn.execute(
                        "INSERT OR REPLACE INTO host_rates (description, price_in_hot) VALUES (?1, ?2)",
                        params![
                            rate["description"].as_str().unwrap_or(""),
                            rate["price_in_hot"].as_f64().unwrap_or(0.0)
                        ],
                    ) {
                        log::warn!("Failed to import host_rate: {}", e);
                    }
                }
            }
        }

        // Import pending_sends
        if let Some(pending_sends) = data.get("pending_sends") {
            if let Ok(sends) =
                serde_json::from_value::<Vec<serde_json::Value>>(pending_sends.clone())
            {
                log::debug!("Importing {} pending_sends", sends.len());
                for send in sends {
                    if let Err(e) = self.conn.execute(
                        "INSERT OR IGNORE INTO pending_sends (recipient, amount_hot, proposal_action_hash, status, created_at, completed_at) VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
                        params![
                            send["recipient"].as_str().unwrap_or(""),
                            send["amount_hot"].as_str().unwrap_or("0"),
                            send["proposal_action_hash"].as_str().unwrap_or(""),
                            send["status"].as_str().unwrap_or("pending"),
                            send["created_at"].as_str().unwrap_or(""),
                            send["completed_at"].as_str()
                        ],
                    ) {
                        log::warn!("Failed to import pending_send: {}", e);
                    }
                }
            }
        }

        Ok(result)
    }

    // Password hashing and verification helpers
    pub(crate) fn hash_password(password: &str) -> Ad4mDbResult<String> {
        let salt = SaltString::generate(&mut OsRng);
        let argon2 = Argon2::default();
        let password_hash = argon2
            .hash_password(password.as_bytes(), &salt)
            .map_err(|e| anyhow!("Failed to hash password: {}", e))?
            .to_string();
        Ok(password_hash)
    }

    pub(crate) fn verify_password(password: &str, password_hash: &str) -> Ad4mDbResult<bool> {
        let parsed_hash = PasswordHash::new(password_hash)
            .map_err(|e| anyhow!("Failed to parse password hash: {}", e))?;
        let argon2 = Argon2::default();
        Ok(argon2
            .verify_password(password.as_bytes(), &parsed_hash)
            .is_ok())
    }

    /// Adds the account of the managed agent `did`. `email` and `password` are optional: an
    /// account made by a key has neither.
    pub fn add_user(
        &self,
        did: &str,
        email: Option<&str>,
        password: Option<&str>,
    ) -> Ad4mDbResult<()> {
        let password_hash = password.map(Self::hash_password).transpose()?;
        self.conn.execute(
            "INSERT INTO users (did, email, password_hash) VALUES (?1, ?2, ?3)",
            params![did, email, password_hash],
        )?;
        Ok(())
    }

    /// Add a user with a pre-computed password hash (for shared DB sync). An account that
    /// exists already, by DID or by email, stays as it is.
    pub fn add_user_prehashed(
        &self,
        did: &str,
        email: Option<&str>,
        password_hash: Option<&str>,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT OR IGNORE INTO users (did, email, password_hash) VALUES (?1, ?2, ?3)",
            params![did, email, password_hash],
        )?;
        Ok(())
    }

    // Internal function to get the password hash of the user with `email`: only for internal
    // use. A user without a password has none.
    fn get_user_internal(&self, email: &str) -> Ad4mDbResult<User> {
        let mut stmt = self
            .conn
            .prepare("SELECT email, did, password_hash, last_seen FROM users WHERE email = ?1")?;
        let user = stmt.query_row([email], |row| {
            Ok(User {
                email: row.get(0)?,
                did: row.get(1)?,
                password_hash: row.get(2)?,
                last_seen: row.get(3).ok(),
            })
        })?;
        Ok(user)
    }

    /// The account with `email`, without its password hash: the login name's lookup.
    pub fn get_user(&self, email: &str) -> Ad4mDbResult<UserInfo> {
        let mut stmt = self
            .conn
            .prepare("SELECT email, did, last_seen FROM users WHERE email = ?1")?;
        let user = stmt.query_row([email], |row| {
            Ok(UserInfo {
                email: row.get(0)?,
                did: row.get(1)?,
                last_seen: row.get(2).ok(),
            })
        })?;
        Ok(user)
    }

    /// The email of the account that owns the managed agent `did`: `None` when no account
    /// owns it or the account has no email.
    pub fn get_email_by_did(&self, did: &str) -> Ad4mDbResult<Option<String>> {
        Ok(self
            .conn
            .query_row("SELECT email FROM users WHERE did = ?1", [did], |row| {
                row.get::<_, Option<String>>(0)
            })
            .optional()?
            .flatten())
    }

    /// Gives the user with `email` the agent `did` (tests build stale or mismatched rows).
    #[cfg(test)]
    pub fn set_user_did(&self, email: &str, did: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE users SET did = ?2 WHERE email = ?1",
            params![email, did],
        )?;
        Ok(())
    }

    /// Re-keys the account of the agent `old_did` to `new_did`, keeping its email, password,
    /// credits, free access and wallet (a tenant's rejoin gives its account a new key). `false`
    /// when no account has the key `old_did`.
    pub fn rekey_user(&self, old_did: &str, new_did: &str) -> Ad4mDbResult<bool> {
        Ok(self.conn.execute(
            "UPDATE users SET did = ?2 WHERE did = ?1",
            params![old_did, new_did],
        )? > 0)
    }

    pub fn update_user_last_seen(&self, email: &str) -> Ad4mDbResult<()> {
        let timestamp = chrono::Utc::now().timestamp();
        self.conn.execute(
            "UPDATE users SET last_seen = ?1 WHERE email = ?2",
            params![timestamp, email],
        )?;
        Ok(())
    }

    /// Records that the managed agent `agent_did` was just active (its account's last_seen).
    pub fn update_agent_last_seen(&self, agent_did: &str) -> Ad4mDbResult<()> {
        let timestamp = chrono::Utc::now().timestamp();
        self.conn.execute(
            "UPDATE users SET last_seen = ?1 WHERE did = ?2",
            params![timestamp, agent_did],
        )?;
        Ok(())
    }

    /// The account that owns the managed agent `agent_did`.
    pub fn get_user_by_did(&self, agent_did: &str) -> Ad4mDbResult<Option<UserInfo>> {
        Ok(self
            .conn
            .query_row(
                "SELECT email, did, last_seen FROM users WHERE did = ?1",
                [agent_did],
                |row| {
                    Ok(UserInfo {
                        email: row.get(0)?,
                        did: row.get(1)?,
                        last_seen: row.get(2).ok(),
                    })
                },
            )
            .optional()?)
    }

    pub fn list_users(&self) -> Ad4mDbResult<Vec<UserInfo>> {
        let mut stmt = self.conn.prepare(
            "SELECT email, did, last_seen FROM users ORDER BY last_seen DESC NULLS LAST",
        )?;

        let users = stmt
            .query_map([], |row| {
                Ok(UserInfo {
                    email: row.get(0)?,
                    did: row.get(1)?,
                    last_seen: row.get(2).ok(),
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;

        Ok(users)
    }

    pub fn list_user_statistics(&self) -> Ad4mDbResult<Vec<UserStatistics>> {
        use chrono::TimeZone;

        let perspectives = self.get_all_perspectives()?;
        let mut stmt = self.conn.prepare(
            "SELECT email, did, last_seen, remaining_credits, hot_wallet_address, free_access
             FROM users
             ORDER BY last_seen DESC NULLS LAST",
        )?;

        let users = stmt
            .query_map([], |row| {
                let email: Option<String> = row.get(0)?;
                let did: String = row.get(1)?;
                let last_seen_ts: Option<i64> = row.get(2)?;
                let remaining_credits: Option<f64> = row.get(3)?;
                let hot_wallet_address: Option<String> = row.get(4)?;
                let free_access: Option<bool> = row.get(5)?;

                let perspective_count = perspectives
                    .iter()
                    .filter(|perspective| {
                        perspective
                            .owners
                            .as_ref()
                            .map(|owners| owners.contains(&did))
                            .unwrap_or(false)
                    })
                    .count() as i32;

                Ok(UserStatistics {
                    email,
                    did,
                    last_seen: last_seen_ts
                        .and_then(|ts| chrono::Utc.timestamp_opt(ts, 0).single())
                        .map(DateTime::from),
                    perspective_count,
                    remaining_credits: remaining_credits.unwrap_or(0.0).to_string(),
                    free_access: free_access.unwrap_or(false),
                    hot_wallet_address,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;

        Ok(users)
    }

    // Verify user password against stored hash
    // Uses internal function to access password_hash
    pub fn verify_user_password(&self, email: &str, password: &str) -> Ad4mDbResult<bool> {
        let user = self.get_user_internal(email)?;
        match user.password_hash {
            Some(hash) => Self::verify_password(password, &hash),
            // A key account has no password: nothing a password can match.
            None => Ok(false),
        }
    }

    // Hosting credit & access functions

    /// Validate that a credit amount is finite and non-negative.
    fn validate_credit_amount(amount: f64) -> Ad4mDbResult<()> {
        if amount.is_nan() || amount.is_infinite() {
            return Err(anyhow!("Invalid credit amount: must be a finite number"));
        }
        if amount < 0.0 {
            return Err(anyhow!("Invalid credit amount: must be non-negative"));
        }
        Ok(())
    }

    /// Require that an UPDATE affected at least one row, otherwise the user was not found.
    fn require_user_row(rows: usize, agent_did: &str) -> Ad4mDbResult<()> {
        if rows == 0 {
            return Err(anyhow!("User not found: {}", agent_did));
        }
        Ok(())
    }

    pub fn set_agent_credits(&self, agent_did: &str, amount: f64) -> Ad4mDbResult<()> {
        Self::validate_credit_amount(amount)?;
        let rows = self.conn.execute(
            "UPDATE users SET remaining_credits = ?1 WHERE did = ?2",
            params![amount, agent_did],
        )?;
        Self::require_user_row(rows, agent_did)
    }

    /// Adds credits to the account of the agent `agent_did` on `conn`, for
    /// [`Ad4mDb::settle_incoming_payment`]'s transaction (which validates the amount).
    fn add_agent_credits_on(conn: &Connection, agent_did: &str, amount: f64) -> Ad4mDbResult<()> {
        let rows = conn.execute(
            "UPDATE users SET remaining_credits = COALESCE(remaining_credits, 0) + ?1 WHERE did = ?2",
            params![amount, agent_did],
        )?;
        Self::require_user_row(rows, agent_did)
    }

    pub fn deduct_agent_credits(&self, agent_did: &str, amount: f64) -> Ad4mDbResult<()> {
        Self::validate_credit_amount(amount)?;
        let rows = self.conn.execute(
            "UPDATE users SET remaining_credits = MAX(0, COALESCE(remaining_credits, 0) - ?1) WHERE did = ?2",
            params![amount, agent_did],
        )?;
        Self::require_user_row(rows, agent_did)
    }

    /// Atomically check that the account of the agent `agent_did` has sufficient credits and
    /// deduct them. Returns Err if credits are insufficient or no account owns the agent.
    pub fn deduct_agent_credits_if_available(
        &self,
        agent_did: &str,
        amount: f64,
    ) -> Ad4mDbResult<()> {
        Self::validate_credit_amount(amount)?;
        let rows = self.conn.execute(
            "UPDATE users SET remaining_credits = remaining_credits - ?1 WHERE did = ?2 AND COALESCE(remaining_credits, 0) >= ?1",
            params![amount, agent_did],
        )?;
        if rows == 0 {
            // Distinguish user-not-found from insufficient credits
            let exists: bool = self.conn.query_row(
                "SELECT EXISTS(SELECT 1 FROM users WHERE did = ?1)",
                [agent_did],
                |row| row.get(0),
            )?;
            if !exists {
                return Err(anyhow!("User not found: {}", agent_did));
            }
            return Err(anyhow!("Insufficient compute credits"));
        }
        Ok(())
    }

    /// Atomically deduct credits from the account that owns the agent `agent_did` AND insert a
    /// compute log entry for the agent, in a single transaction.
    /// Returns the log row id and the credits left.
    pub fn deduct_credits_and_log(
        &self,
        agent_did: &str,
        amount: f64,
        operation: &str,
        summary: Option<&str>,
    ) -> Ad4mDbResult<(i64, f64)> {
        Self::validate_credit_amount(amount)?;
        let tx = begin_write(&self.conn)?;

        // Deduct credits, clamped to 0 (never negative).
        // Any user with credits > 0 is charged; the balance floors at 0.
        let rows = tx.execute(
            "UPDATE users SET remaining_credits = MAX(remaining_credits - ?1, 0) WHERE did = ?2 AND COALESCE(remaining_credits, 0) > 0",
            params![amount, agent_did],
        )?;
        if rows == 0 {
            let exists: bool = tx.query_row(
                "SELECT EXISTS(SELECT 1 FROM users WHERE did = ?1)",
                [agent_did],
                |row| row.get(0),
            )?;
            // tx is dropped here → auto-rollback
            if !exists {
                return Err(anyhow!("User not found: {}", agent_did));
            }
            return Err(anyhow!("Insufficient compute credits"));
        }

        // Read the resulting balance within the same transaction
        let credits_after: f64 = tx.query_row(
            "SELECT COALESCE(remaining_credits, 0) FROM users WHERE did = ?1",
            [agent_did],
            |row| row.get(0),
        )?;

        // Insert the audit log entry
        tx.execute(
            "INSERT INTO compute_log (agent_did, operation, summary, cost, credits_after) VALUES (?1, ?2, ?3, ?4, ?5)",
            params![agent_did, operation, summary, amount, credits_after],
        )?;
        let row_id = tx.last_insert_rowid();

        tx.commit()?;
        Ok((row_id, credits_after))
    }

    /// The credits of the account that owns the agent `agent_did`.
    pub fn get_agent_credits(&self, agent_did: &str) -> Ad4mDbResult<f64> {
        Ok(self.conn.query_row(
            "SELECT COALESCE(remaining_credits, 0) FROM users WHERE did = ?1",
            [agent_did],
            |row| row.get(0),
        )?)
    }

    /// Whether the account that owns the agent `agent_did` computes for free.
    pub fn get_agent_free_access(&self, agent_did: &str) -> Ad4mDbResult<bool> {
        Ok(self.conn.query_row(
            "SELECT COALESCE(free_access, 0) FROM users WHERE did = ?1",
            [agent_did],
            |row| row.get(0),
        )?)
    }

    // ── Compute activity log ────────────────────────────────────────────

    /// Insert a compute log entry after a billing event of the agent `agent_did`.
    pub fn insert_compute_log(
        &self,
        agent_did: &str,
        operation: &str,
        summary: Option<&str>,
        cost: f64,
        credits_after: f64,
    ) -> Ad4mDbResult<i64> {
        self.conn.execute(
            "INSERT INTO compute_log (agent_did, operation, summary, cost, credits_after) VALUES (?1, ?2, ?3, ?4, ?5)",
            params![agent_did, operation, summary, cost, credits_after],
        )?;
        Ok(self.conn.last_insert_rowid())
    }

    /// The columns of a `ComputeLogEntry`. `email` is the account's, for display, and `None`
    /// when the account has none; the row itself names the agent by DID.
    const COMPUTE_LOG_SELECT: &'static str = "SELECT c.id, c.agent_did, u.email, c.timestamp, c.operation, c.summary, c.cost, c.credits_after FROM compute_log c LEFT JOIN users u ON u.did = c.agent_did";

    fn compute_log_entry(row: &rusqlite::Row) -> rusqlite::Result<ComputeLogEntry> {
        Ok(ComputeLogEntry {
            id: row.get(0)?,
            agent_did: row.get(1)?,
            email: row.get(2)?,
            timestamp: row.get(3)?,
            operation: row.get(4)?,
            summary: row.get(5)?,
            cost: row.get(6)?,
            credits_after: row.get(7)?,
        })
    }

    /// Query compute log entries of the agent `agent_did`, ordered newest-first.
    /// If `since` is provided (ISO 8601), only entries after that timestamp are returned.
    pub fn get_compute_log(
        &self,
        agent_did: &str,
        since: Option<&str>,
        limit: i64,
    ) -> Ad4mDbResult<Vec<ComputeLogEntry>> {
        let mut stmt = self.conn.prepare(&format!(
            "{} WHERE c.agent_did = ?1 AND (?2 IS NULL OR c.timestamp > ?2) ORDER BY c.id DESC LIMIT ?3",
            Self::COMPUTE_LOG_SELECT
        ))?;
        let entries = stmt
            .query_map(params![agent_did, since, limit], Self::compute_log_entry)?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(entries)
    }

    /// Query compute log entries for ALL users (admin). Newest-first.
    pub fn get_compute_log_all(
        &self,
        since: Option<&str>,
        limit: i64,
    ) -> Ad4mDbResult<Vec<ComputeLogEntry>> {
        let mut stmt = self.conn.prepare(&format!(
            "{} WHERE (?1 IS NULL OR c.timestamp > ?1) ORDER BY c.id DESC LIMIT ?2",
            Self::COMPUTE_LOG_SELECT
        ))?;
        let entries = stmt
            .query_map(params![since, limit], Self::compute_log_entry)?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(entries)
    }

    /// Delete log entries older than the given ISO 8601 timestamp.
    pub fn cleanup_compute_log(&self, before: &str) -> Ad4mDbResult<usize> {
        let rows = self.conn.execute(
            "DELETE FROM compute_log WHERE timestamp < ?1",
            params![before],
        )?;
        Ok(rows)
    }

    /// The HoloFuel wallet address of the account that owns the agent `agent_did`.
    pub fn get_agent_hot_wallet(&self, agent_did: &str) -> Ad4mDbResult<Option<String>> {
        let result: Option<Option<String>> = self
            .conn
            .query_row(
                "SELECT hot_wallet_address FROM users WHERE did = ?1",
                [agent_did],
                |row| row.get(0),
            )
            .optional()?;
        Ok(result.flatten())
    }

    pub fn set_agent_hot_wallet(&self, agent_did: &str, address: &str) -> Ad4mDbResult<()> {
        match self.conn.execute(
            "UPDATE users SET hot_wallet_address = ?1 WHERE did = ?2",
            params![address, agent_did],
        ) {
            Ok(rows) => Self::require_user_row(rows, agent_did),
            Err(rusqlite::Error::SqliteFailure(err, _))
                if err.code == rusqlite::ErrorCode::ConstraintViolation =>
            {
                Err(anyhow!(
                    "Wallet address {} is already associated with another user",
                    address
                ))
            }
            Err(e) => Err(e.into()),
        }
    }

    pub fn set_agent_free_access(&self, agent_did: &str, enabled: bool) -> Ad4mDbResult<()> {
        let rows = self.conn.execute(
            "UPDATE users SET free_access = ?1 WHERE did = ?2",
            params![enabled, agent_did],
        )?;
        Self::require_user_row(rows, agent_did)
    }

    // Host rates management functions

    pub fn set_host_rates(&self, rates: &[(String, f64)]) -> Ad4mDbResult<()> {
        let tx = begin_write(&self.conn)?;
        tx.execute("DELETE FROM host_rates", [])?;
        let mut stmt =
            tx.prepare("INSERT INTO host_rates (description, price_in_hot) VALUES (?1, ?2)")?;
        for (desc, price) in rates {
            stmt.execute(params![desc, price])?;
        }
        drop(stmt);
        tx.commit()?;
        Ok(())
    }

    pub fn get_host_rates(&self) -> Ad4mDbResult<Vec<(String, f64)>> {
        let mut stmt = self
            .conn
            .prepare("SELECT description, price_in_hot FROM host_rates")?;
        let rates = stmt
            .query_map([], |row| Ok((row.get(0)?, row.get(1)?)))?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rates)
    }

    pub fn get_host_rate(&self, description: &str) -> Ad4mDbResult<Option<f64>> {
        let result = self.conn.query_row(
            "SELECT price_in_hot FROM host_rates WHERE description = ?1",
            [description],
            |row| row.get(0),
        );
        match result {
            Ok(price) => Ok(Some(price)),
            Err(rusqlite::Error::QueryReturnedNoRows) => Ok(None),
            Err(e) => Err(e.into()),
        }
    }

    // Payment request management functions

    pub fn create_payment_request(
        &self,
        agent_did: &str,
        amount_hot: &str,
        action_hash: &str,
    ) -> Ad4mDbResult<i64> {
        let rows = self.conn.execute(
            "INSERT OR IGNORE INTO payment_requests (agent_did, amount_hot, proposal_action_hash) VALUES (?1, ?2, ?3)",
            params![agent_did, amount_hot, action_hash],
        )?;
        if rows > 0 {
            Ok(self.conn.last_insert_rowid())
        } else {
            let id: i64 = self.conn.query_row(
                "SELECT id FROM payment_requests WHERE proposal_action_hash = ?1",
                params![action_hash],
                |row| row.get(0),
            )?;
            Ok(id)
        }
    }

    pub fn complete_payment_request(&self, action_hash: &str) -> Ad4mDbResult<()> {
        Self::complete_payment_request_on(&self.conn, action_hash)
    }

    /// Completes a payment request on `conn` — the same write for
    /// [`Ad4mDb::settle_incoming_payment`]'s transaction.
    fn complete_payment_request_on(conn: &Connection, action_hash: &str) -> Ad4mDbResult<()> {
        conn.execute(
            "UPDATE payment_requests SET status = 'completed', completed_at = datetime('now') WHERE proposal_action_hash = ?1 AND status = 'pending'",
            params![action_hash],
        )?;
        Ok(())
    }

    pub fn reject_payment_request(&self, action_hash: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE payment_requests SET status = 'rejected', completed_at = datetime('now') WHERE proposal_action_hash = ?1 AND status = 'pending'",
            params![action_hash],
        )?;
        self.conn.execute(
            "DELETE FROM payment_intent_cells WHERE intent = ?1",
            params![action_hash],
        )?;
        Ok(())
    }

    pub fn get_payment_request_by_hash(
        &self,
        action_hash: &str,
    ) -> Ad4mDbResult<Option<PaymentRequest>> {
        let mut stmt = self.conn.prepare(
            "SELECT id, agent_did, amount_hot, proposal_action_hash, status, created_at, completed_at FROM payment_requests WHERE proposal_action_hash = ?1",
        )?;
        let mut requests = stmt
            .query_map(params![action_hash], |row| {
                Ok(PaymentRequest {
                    id: row.get(0)?,
                    agent_did: row.get(1)?,
                    amount_hot: row.get(2)?,
                    proposal_action_hash: row.get(3)?,
                    status: row.get(4)?,
                    created_at: row.get(5)?,
                    completed_at: row.get(6)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(requests.pop())
    }

    pub fn get_pending_payment_requests(&self) -> Ad4mDbResult<Vec<PaymentRequest>> {
        let mut stmt = self.conn.prepare(
            "SELECT id, agent_did, amount_hot, proposal_action_hash, status, created_at, completed_at FROM payment_requests WHERE status = 'pending'",
        )?;
        let requests = stmt
            .query_map([], |row| {
                Ok(PaymentRequest {
                    id: row.get(0)?,
                    agent_did: row.get(1)?,
                    amount_hot: row.get(2)?,
                    proposal_action_hash: row.get(3)?,
                    status: row.get(4)?,
                    created_at: row.get(5)?,
                    completed_at: row.get(6)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(requests)
    }

    pub fn create_pending_send(
        &self,
        recipient: &str,
        amount_hot: &str,
        proposal_hash: &str,
    ) -> Ad4mDbResult<i64> {
        let rows = self.conn.execute(
            "INSERT OR IGNORE INTO pending_sends (recipient, amount_hot, proposal_action_hash) VALUES (?1, ?2, ?3)",
            params![recipient, amount_hot, proposal_hash],
        )?;
        if rows > 0 {
            Ok(self.conn.last_insert_rowid())
        } else {
            let id: i64 = self.conn.query_row(
                "SELECT id FROM pending_sends WHERE proposal_action_hash = ?1",
                params![proposal_hash],
                |row| row.get(0),
            )?;
            Ok(id)
        }
    }

    pub fn complete_pending_send(&self, proposal_hash: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE pending_sends SET status = 'completed', completed_at = datetime('now') WHERE proposal_action_hash = ?1 AND status = 'pending'",
            params![proposal_hash],
        )?;
        Ok(())
    }

    pub fn reject_pending_send(&self, proposal_hash: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE pending_sends SET status = 'rejected', completed_at = datetime('now') WHERE proposal_action_hash = ?1 AND status = 'pending'",
            params![proposal_hash],
        )?;
        Ok(())
    }

    pub fn get_pending_send_by_hash(
        &self,
        proposal_hash: &str,
    ) -> Ad4mDbResult<Option<(String, String, String)>> {
        let mut stmt = self.conn.prepare(
            "SELECT recipient, amount_hot, proposal_action_hash FROM pending_sends WHERE proposal_action_hash = ?1",
        )?;
        let mut rows = stmt.query_map(params![proposal_hash], |row| {
            Ok((row.get(0)?, row.get(1)?, row.get(2)?))
        })?;
        match rows.next() {
            Some(Ok(row)) => Ok(Some(row)),
            Some(Err(e)) => Err(e.into()),
            None => Ok(None),
        }
    }

    pub fn get_pending_sends(&self) -> Ad4mDbResult<Vec<(String, String, String)>> {
        let mut stmt = self.conn.prepare(
            "SELECT recipient, amount_hot, proposal_action_hash FROM pending_sends WHERE status = 'pending'",
        )?;
        let sends = stmt
            .query_map([], |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)))?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(sends)
    }

    /// Get all sends (for transaction history display)
    pub fn get_all_sends(&self) -> Ad4mDbResult<Vec<(String, String, String, String)>> {
        let mut stmt = self.conn.prepare(
            "SELECT recipient, amount_hot, status, created_at FROM pending_sends ORDER BY created_at DESC",
        )?;
        let sends = stmt
            .query_map([], |row| {
                Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(sends)
    }

    /// Get all payment requests (for transaction history display)
    pub fn get_all_payment_requests(&self) -> Ad4mDbResult<Vec<(String, String, String, String)>> {
        let mut stmt = self.conn.prepare(
            "SELECT agent_did, amount_hot, status, created_at FROM payment_requests ORDER BY created_at DESC",
        )?;
        let requests = stmt
            .query_map([], |row| {
                Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(requests)
    }

    /// The DID of the agent whose account has the HoloFuel wallet `address`.
    pub fn get_agent_by_hot_wallet_address(&self, address: &str) -> Ad4mDbResult<Option<String>> {
        Ok(self
            .conn
            .query_row(
                "SELECT did FROM users WHERE hot_wallet_address = ?1",
                [address],
                |row| row.get(0),
            )
            .optional()?)
    }

    // Settings management functions
    pub fn get_setting(&self, key: &str) -> Ad4mDbResult<Option<String>> {
        let result = self
            .conn
            .query_row("SELECT value FROM settings WHERE key = ?1", [key], |row| {
                row.get(0)
            })
            .optional()?;
        Ok(result)
    }

    pub fn set_setting(&self, key: &str, value: &str) -> Ad4mDbResult<()> {
        Self::set_setting_on(&self.conn, key, value)
    }

    fn set_setting_on(conn: &Connection, key: &str, value: &str) -> Ad4mDbResult<()> {
        conn.execute(
            "INSERT INTO settings (key, value) VALUES (?1, ?2)
             ON CONFLICT(key) DO UPDATE SET value = excluded.value",
            params![key, value],
        )?;
        Ok(())
    }

    pub fn delete_setting(&self, key: &str) -> Ad4mDbResult<()> {
        Self::delete_setting_on(&self.conn, key)
    }

    fn delete_setting_on(conn: &Connection, key: &str) -> Ad4mDbResult<()> {
        conn.execute("DELETE FROM settings WHERE key = ?1", [key])?;
        Ok(())
    }

    /// Delete `remove` and upsert `write` in one transaction: a failure part-way
    /// leaves no half-written settings.
    pub fn replace_settings(&self, remove: &[&str], write: &[(&str, &str)]) -> Ad4mDbResult<()> {
        let tx = begin_write(&self.conn)?;
        for key in remove {
            Self::delete_setting_on(&tx, key)?;
        }
        for (key, value) in write {
            Self::set_setting_on(&tx, key, value)?;
        }
        tx.commit()?;
        Ok(())
    }

    pub fn get_multi_user_enabled(&self) -> Ad4mDbResult<bool> {
        match self.get_setting("multi_user_enabled")? {
            Some(value) => Ok(value == "true"),
            None => Ok(false), // Default to disabled
        }
    }

    pub fn set_multi_user_enabled(&self, enabled: bool) -> Ad4mDbResult<()> {
        self.set_setting("multi_user_enabled", if enabled { "true" } else { "false" })
    }

    pub fn get_free_hosting_enabled(&self) -> Ad4mDbResult<bool> {
        match self.get_setting("free_hosting_enabled")? {
            Some(value) => Ok(value == "true"),
            None => Ok(true), // Default to free hosting
        }
    }

    pub fn set_free_hosting_enabled(&self, enabled: bool) -> Ad4mDbResult<()> {
        self.set_setting(
            "free_hosting_enabled",
            if enabled { "true" } else { "false" },
        )
    }
}

/// Whether a link's row is `own` with a given proof; keyed as `link_key_idx` indexes rows.
const LINK_ROW_OWN_SQL: &str = "SELECT own FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND author = ?4 AND timestamp = ?5
   AND COALESCE(target_key, target) = ?6 AND signature = ?7 AND key = ?8 AND own = 1 LIMIT 1";
/// Copy a link row's receipt time into `link_receipt` before the row is deleted; the row is
/// found as [`LINK_ROW_DELETE_SQL`] finds it. A receipt already kept stays (set once).
const LINK_RECEIPT_KEEP_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3
   AND author = ?4 AND timestamp = ?5 AND COALESCE(target_key, target) = ?6 AND received_at IS NOT NULL";
/// [`LINK_RECEIPT_KEEP_SQL`] for a row an addition displaces: only when its proof (`?7` key,
/// `?8` signature) differs from the addition's.
const LINK_RECEIPT_KEEP_DISPLACED_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3
   AND author = ?4 AND timestamp = ?5 AND COALESCE(target_key, target) = ?6 AND received_at IS NOT NULL
   AND (key IS NOT ?7 OR signature IS NOT ?8)";
/// [`LINK_RECEIPT_KEEP_SQL`] for every row of a perspective (an import replaces them all).
const LINK_RECEIPT_KEEP_ALL_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND received_at IS NOT NULL";
/// Delete a link's row by its canonical identity; keyed as `link_key_idx` indexes rows.
const LINK_ROW_DELETE_SQL: &str = "DELETE FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND author = ?4 AND timestamp = ?5
   AND COALESCE(target_key, target) = ?6";

#[cfg(test)]
mod tests {

    /// Lal round 2 (#2092): the canonical row lookups use an index, not a scan of the
    /// source/predicate group.
    #[test]
    fn link_row_lookups_use_the_canonical_key_index() {
        let db = Ad4mDb::new(":memory:").unwrap();
        for sql in [LINK_ROW_OWN_SQL, LINK_ROW_DELETE_SQL] {
            let mut stmt = db
                .conn
                .prepare(&format!("EXPLAIN QUERY PLAN {sql}"))
                .unwrap();
            let plan: Vec<String> = stmt
                .query_map(
                    rusqlite::params_from_iter(
                        ["p", "s", "pr", "a", "t", "k", "sig", "key"]
                            .iter()
                            .take(stmt.parameter_count()),
                    ),
                    |r| r.get::<_, String>(3),
                )
                .unwrap()
                .map(|r| r.unwrap())
                .collect();
            let plan = plan.join(" | ");
            assert!(
                plan.contains("USING INDEX link_key_idx") && plan.contains("<expr>=?"),
                "{sql}: {plan}"
            );
        }
    }
    use super::*;
    use crate::types::{Endpoint, EndpointKind, ExpressionProof, Link, LinkExpression, ModelType};
    use crate::types::{PerspectiveHandle, PerspectiveState};
    use chrono::Utc;
    use fake::{Fake, Faker};
    use uuid::Uuid;

    pub(super) fn construct_dummy_link_expression(status: LinkStatus) -> LinkExpression {
        LinkExpression {
            data: Link {
                source: Faker.fake::<String>(),
                target: Faker.fake::<String>(),
                predicate: Some(Faker.fake::<String>()),
            },
            proof: ExpressionProof {
                signature: "signature".to_string(),
                key: "key".to_string(),
                anchor: None,
            },
            author: "did:test:key".to_string(),
            timestamp: Utc::now().to_rfc3339(),
            status: Some(status),
        }
    }

    /// A link row keeps the verdict it was written with — `<stored>@<verifier version>` —
    /// so the web executor's rebuild can tell a verdict this judge wrote from a missing or
    /// stale one and judge only those again.
    ///
    /// Turns red on: `insert_link_row` not writing `verdict` (reads back `None`) or
    /// `get_link_rows` not selecting it.
    #[test]
    fn a_link_row_reads_back_the_verdict_it_was_written_with() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let write = |verdict: Option<&str>| LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: true,
            verdict: verdict.map(str::to_string),
            received_at: None,
        };
        db.apply_link_rows("p1", &[], &[write(Some("valid@1"))])
            .unwrap();
        assert_eq!(
            db.get_link_rows("p1").unwrap()[0].verdict.as_deref(),
            Some("valid@1")
        );
        // A row rewritten without a verdict keeps none (not the stale one).
        db.apply_link_rows("p1", &[], &[write(None)]).unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].verdict, None);
    }

    /// A link row keeps when the store first received its proof, so the web executor's
    /// rebuild restores that time instead of the restart's; a row written without one reads
    /// back `None` (not a stale time).
    ///
    /// Turns red on: `insert_link_row` not writing `received_at` or `get_link_rows` not
    /// selecting it.
    #[test]
    fn a_link_row_reads_back_the_receipt_time_it_was_written_with() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let write = |received_at: Option<u64>| LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at,
        };
        db.apply_link_rows("p1", &[], &[write(Some(1_234))])
            .unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].received_at, Some(1_234));
        db.apply_link_rows("p1", &[], &[write(None)]).unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].received_at, None);
    }

    /// A removed link's row takes its receipt time along into `link_receipt`, so a restart
    /// that later receives the same proof again judges it against the first receipt; an
    /// import keeps them too, and removing the perspective drops them.
    ///
    /// Turns red on: deleting a row (or replacing all rows) losing its `received_at`.
    #[test]
    fn a_removed_link_row_keeps_its_receipt_time() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let row = LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at: Some(1_234),
        };
        db.apply_link_rows("p1", &[], std::slice::from_ref(&row))
            .unwrap();
        db.apply_link_rows("p1", &[row.key()], &[]).unwrap();
        assert!(db.get_link_rows("p1").unwrap().is_empty());
        let kept = LinkReceipt {
            key: link.proof.key.clone(),
            signature: link.proof.signature.clone(),
            received_at: 1_234,
        };
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept.clone()]);
        // Set once: the same proof stored and removed again keeps the first time.
        let later = LinkRow {
            received_at: Some(9_999),
            ..row.clone()
        };
        db.apply_link_rows("p1", &[], &[later]).unwrap();
        db.replace_link_rows("p1", &[]).unwrap();
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept]);
        assert!(db.get_link_receipts("p2").unwrap().is_empty());
        db.remove_perspective("p1").unwrap();
        assert!(db.get_link_receipts("p1").unwrap().is_empty());
    }

    /// Proof A is stored, proof B of the same link displaces its row; after a restart A
    /// arrives again and must be judged against its first receipt, so the displacing write
    /// keeps A's receipt in `link_receipt`. B's own receipt stays on its row.
    ///
    /// Turns red on: an addition replacing the canonical row dropping the displaced proof's
    /// `received_at`.
    #[test]
    fn a_displaced_proof_keeps_its_receipt_time() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let a = LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at: Some(1_234),
        };
        let mut b_link = link.clone();
        b_link.proof.signature = format!("{}-b", link.proof.signature);
        let b = LinkRow {
            link: b_link.clone(),
            received_at: Some(5_678),
            ..a.clone()
        };
        db.apply_link_rows("p1", &[], std::slice::from_ref(&a))
            .unwrap();
        // The same proof written again is no displacement.
        db.apply_link_rows("p1", &[], std::slice::from_ref(&a))
            .unwrap();
        assert!(db.get_link_receipts("p1").unwrap().is_empty());
        db.apply_link_rows("p1", &[], std::slice::from_ref(&b))
            .unwrap();
        let kept_a = LinkReceipt {
            key: link.proof.key.clone(),
            signature: link.proof.signature.clone(),
            received_at: 1_234,
        };
        // "Restart": what a reload reads back.
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept_a.clone()]);
        let rows = db.get_link_rows("p1").unwrap();
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].link.proof.signature, b_link.proof.signature);
        assert_eq!(rows[0].received_at, Some(5_678));
        // A arrives again (a later clock): its first receipt stays kept, set once.
        let a_again = LinkRow {
            received_at: Some(9_999),
            ..a.clone()
        };
        db.apply_link_rows("p1", &[], &[a_again]).unwrap();
        let receipts = db.get_link_receipts("p1").unwrap();
        assert!(receipts.contains(&kept_a), "{receipts:?}");
        assert!(!receipts
            .iter()
            .any(|r| r.signature == link.proof.signature && r.received_at != 1_234));
    }

    #[test]
    fn test_export_import_all_tables() {
        use crate::types::domain::{Neighbourhood, Perspective};
        use crate::types::DecoratedExpressionProof;
        use crate::types::{DecoratedNeighbourhoodExpression, PerspectiveState};

        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // 1. Add test data to all tables
        // Add trusted agents
        db.add_trusted_agents(vec!["test-agent-1".to_string(), "test-agent-2".to_string()])
            .unwrap();

        // Add friends
        db.add_friends(vec![
            "test-friend-1".to_string(),
            "test-friend-2".to_string(),
        ])
        .unwrap();

        // Add known link languages
        db.add_known_link_languages(vec!["test-lang-1".to_string(), "test-lang-2".to_string()])
            .unwrap();

        // Create a test neighbourhood expression
        let test_neighbourhood = DecoratedNeighbourhoodExpression {
            author: "test-author".to_string(),
            timestamp: "test-timestamp".to_string(),
            data: Neighbourhood {
                link_language: "test-link-language".to_string(),
                meta: Perspective::default(),
            },
            proof: DecoratedExpressionProof {
                signature: "test-signature".to_string(),
                key: "test-key".to_string(),
                valid: None,
                invalid: None,
                anchor: None,
            },
        };

        // Add perspectives with links
        let perspective1 = PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("Test Perspective 1".to_string()),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        };
        let perspective2 = PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("Test Perspective 2".to_string()),
            neighbourhood: Some(test_neighbourhood),
            shared_url: Some("test-shared-url".to_string()),
            state: PerspectiveState::Synced,
            owners: None,
        };

        db.add_perspective(&perspective1).unwrap();
        db.add_perspective(&perspective2).unwrap();

        // Add some links to the perspectives
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        let link2 = construct_dummy_link_expression(LinkStatus::Local);

        db.add_link(&perspective1.uuid, &link1, &LinkStatus::Shared)
            .unwrap();
        db.add_link(&perspective2.uuid, &link2, &LinkStatus::Local)
            .unwrap();

        // Add notifications
        let notification = NotificationInput {
            description: "Test Description".to_string(),
            app_name: "Test App".to_string(),
            app_url: "http://test.app".to_string(),
            app_icon_path: "/test/icon.png".to_string(),
            trigger: "SELECT * FROM link WHERE predicate = 'test://trigger'".to_string(),
            perspective_ids: vec![perspective1.uuid.clone()],
            webhook_url: "http://test.webhook".to_string(),
            webhook_auth: "test-auth".into(),
        };
        let notification_id = db
            .add_notification(notification, "did:key:main", false)
            .unwrap();

        // Add tasks
        let task = AIPromptExamples {
            input: "test input".to_string(),
            output: "test output".to_string(),
        };
        let task_id = db
            .add_task(
                "Test Task".to_string(),
                "test-model".to_string(),
                "test system prompt".to_string(),
                vec![task],
                Some("test metadata".to_string()),
                Some("did:key:task-owner"),
            )
            .unwrap();

        // An endpoint with a key and a non-default ceiling, and a model on it: the export
        // carries both, the key and the ceiling with the endpoint.
        let mut ollama = Endpoint::for_test(
            "ollama",
            EndpointKind::Ollama,
            "http://localhost:11434",
            "test-key",
        );
        ollama.max_num_ctx = Some(16_384);
        db.insert_endpoint(&ollama).unwrap();
        let model_input = ModelInput {
            name: "Test Model".to_string(),
            model_type: ModelType::Llm,
            endpoint_id: ollama.id.clone(),
            remote_model: "qwen3:32b".to_string(),
            native_tools: Some(true),
        };
        let model_id = db.add_model(&model_input).unwrap();

        // Set default model
        db.set_default_model(ModelType::Llm, &model_id).unwrap();

        // 2. Export all data
        let exported_data = db.export_all_to_json().unwrap();

        //println!("exported_data: {}", serde_json::to_string_pretty(&exported_data).unwrap());

        // 3. Create a new database for import
        let import_db = Ad4mDb::new(":memory:").unwrap();

        // 4. Import the data
        import_db.import_from_json(exported_data, None).unwrap();

        // 5. Verify imported data
        // Verify trusted agents
        let trusted_agents = import_db.get_all_trusted_agents().unwrap();
        assert_eq!(trusted_agents, vec!["test-agent-1", "test-agent-2"]);

        // Verify friends
        let friends = import_db.get_all_friends().unwrap();
        assert_eq!(friends, vec!["test-friend-1", "test-friend-2"]);

        // Verify known link languages
        let languages = import_db.get_all_known_link_languages().unwrap();
        assert_eq!(languages, vec!["test-lang-1", "test-lang-2"]);

        // Verify notifications
        let notifications = import_db.get_notifications().unwrap();
        assert_eq!(notifications.len(), 1);
        let imported_notification = notifications.first().unwrap();
        assert_eq!(imported_notification.id, notification_id);
        assert_eq!(imported_notification.app_name, "Test App");

        // Verify tasks
        let tasks = import_db.get_tasks().unwrap();
        assert_eq!(tasks.len(), 1);
        let imported_task = tasks.first().unwrap();
        assert_eq!(imported_task.task_id, task_id);
        assert_eq!(imported_task.name, "Test Task");
        // Without the owner, a restore would hand the user's task to the operator.
        assert_eq!(
            import_db.get_task_owner(&task_id).unwrap(),
            Some(Some("did:key:task-owner".to_string()))
        );

        // Verify models
        let models = import_db.get_models().unwrap();
        assert_eq!(models.len(), 1);
        let imported_model = models.first().unwrap();
        assert_eq!(imported_model.id, model_id);
        assert_eq!(imported_model.name, "Test Model");
        assert_eq!(imported_model.endpoint_id, ollama.id);
        assert_eq!(imported_model.remote_model, "qwen3:32b");
        assert_eq!(imported_model.native_tools, Some(true));
        let imported_endpoint = import_db.get_endpoint(&ollama.id).unwrap().unwrap();
        assert_eq!(imported_endpoint.kind, EndpointKind::Ollama);
        assert_eq!(imported_endpoint.max_num_ctx, Some(16_384));
        assert!(imported_endpoint.api_key.expose_for_compare("test-key"));

        // Verify default model mapping was imported
        let imported_default_model = import_db.get_default_model(ModelType::Llm).unwrap();
        assert_eq!(imported_default_model, Some(model_id));

        // Verify perspectives
        let imported_perspectives = import_db.get_all_perspectives().unwrap();
        assert_eq!(imported_perspectives.len(), 2);

        // Find and verify first perspective
        let imported_perspective1 = imported_perspectives
            .iter()
            .find(|p| p.name == Some("Test Perspective 1".to_string()))
            .unwrap();
        assert_eq!(imported_perspective1.uuid, perspective1.uuid);
        assert_eq!(imported_perspective1.shared_url, None);
        assert_eq!(imported_perspective1.state, PerspectiveState::Private);

        // Find and verify second perspective
        let imported_perspective2 = imported_perspectives
            .iter()
            .find(|p| p.name == Some("Test Perspective 2".to_string()))
            .unwrap();
        assert_eq!(imported_perspective2.uuid, perspective2.uuid);
        assert_eq!(
            imported_perspective2
                .neighbourhood
                .as_ref()
                .unwrap()
                .data
                .link_language,
            "test-link-language"
        );
        assert_eq!(
            imported_perspective2.shared_url,
            Some("test-shared-url".to_string())
        );
        assert_eq!(imported_perspective2.state, PerspectiveState::Synced);

        // Verify perspective links
        let imported_links1 = import_db.get_all_links(&perspective1.uuid).unwrap();
        assert_eq!(imported_links1.len(), 1);
        assert_eq!(imported_links1[0], (link1, LinkStatus::Shared));

        let imported_links2 = import_db.get_all_links(&perspective2.uuid).unwrap();
        assert_eq!(imported_links2.len(), 1);
        assert_eq!(imported_links2[0], (link2, LinkStatus::Local));
    }

    // An export written before endpoints: its API models get an endpoint as the migration
    // gives one, its local models and the defaults that name them are left out.
    #[test]
    fn an_export_from_before_endpoints_imports_its_api_models_onto_endpoints() {
        let data = serde_json::json!({
            "models": [
                {
                    "id": "m1", "name": "qwen", "model_type": "\"LLM\"",
                    "api_type": "\"OLLAMA\"", "api_key": "", "api_base_url": "http://localhost:11434",
                    "model": "qwen3:8b", "api_max_num_ctx": 8192
                },
                {
                    "id": "m2", "name": "bert", "model_type": "\"EMBEDDING\"",
                    "local_file_name": "bert"
                }
            ],
            "default_models": [
                { "model_type": "\"LLM\"", "model_id": "m1" },
                { "model_type": "\"EMBEDDING\"", "model_id": "m2" }
            ]
        });
        let db = Ad4mDb::new(":memory:").unwrap();
        let result = db.import_from_json(data, None).unwrap();
        assert_eq!(
            (
                result.models.imported,
                result.models.omitted,
                result.models.failed
            ),
            (1, 1, 0)
        );
        let models = db.get_models().unwrap();
        assert_eq!(models.len(), 1);
        assert_eq!(models[0].remote_model, "qwen3:8b");
        let endpoint = db.get_endpoint(&models[0].endpoint_id).unwrap().unwrap();
        assert_eq!(endpoint.kind, EndpointKind::Ollama);
        assert_eq!(endpoint.max_num_ctx, Some(8192));
        assert_eq!(
            db.get_default_model(ModelType::Llm).unwrap().as_deref(),
            Some("m1")
        );
        // The default that named the left-out local model is left out with it.
        assert_eq!(db.get_default_model(ModelType::Embedding).unwrap(), None);
        assert_eq!(
            (
                result.default_models.imported,
                result.default_models.omitted
            ),
            (1, 1)
        );
    }

    #[test]
    fn can_store_and_retrieve_links() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link, &LinkStatus::Shared).unwrap();

        let result: Option<(LinkExpression, LinkStatus)> = db.get_link(&p_uuid, &link).unwrap();
        assert!(result.is_some());
        assert_eq!(result.unwrap(), (link, LinkStatus::Shared));
    }

    #[test]
    fn can_store_and_get_link_with_missing_predicate() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let mut link = construct_dummy_link_expression(LinkStatus::Shared);
        link.data.predicate = None;
        db.add_link(&p_uuid, &link, &LinkStatus::Shared).unwrap();

        let result = db.get_link(&p_uuid, &link).unwrap();
        assert_eq!(result, Some((link, LinkStatus::Shared)));
    }

    #[test]
    fn can_call_get_link_multiple_times() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link = construct_dummy_link_expression(LinkStatus::Local);
        db.add_link(&p_uuid, &link, &LinkStatus::Local).unwrap();

        for _ in 0..3 {
            let result = db.get_link(&p_uuid, &link).unwrap();
            assert_eq!(result, Some((link.clone(), LinkStatus::Local)));
        }
    }

    #[test]
    fn can_get_all_links() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();
        let link2 = construct_dummy_link_expression(LinkStatus::Local);
        db.add_link(&p_uuid, &link2, &LinkStatus::Local).unwrap();

        let all_links = db.get_all_links(&p_uuid).unwrap();
        assert_eq!(
            all_links,
            vec![(link1, LinkStatus::Shared), (link2, LinkStatus::Local)]
        );
    }

    #[test]
    fn can_call_get_all_links_multiple_times() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();

        for _ in 0..3 {
            let all_links = db.get_all_links(&p_uuid).unwrap();
            assert_eq!(all_links, vec![(link1.clone(), LinkStatus::Shared)]);
        }
    }

    #[test]
    fn can_get_links_by_source() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();
        let link2 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link2, &LinkStatus::Shared).unwrap();

        let result = db.get_links_by_source(&p_uuid, &link1.data.source).unwrap();
        assert_eq!(result, vec![(link1, LinkStatus::Shared)]);
    }

    #[test]
    fn can_get_links_by_target() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();
        let link2 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link2, &LinkStatus::Shared).unwrap();

        let result = db.get_links_by_target(&p_uuid, &link1.data.target).unwrap();
        assert_eq!(result, vec![(link1, LinkStatus::Shared)]);
    }

    #[test]
    fn can_get_links_by_predicate() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();

        // Create two links with different predicates
        let mut link1 = construct_dummy_link_expression(LinkStatus::Shared);
        link1.data.predicate = Some("predicate1".to_string());
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();

        let mut link2 = construct_dummy_link_expression(LinkStatus::Shared);
        link2.data.predicate = Some("predicate2".to_string());
        db.add_link(&p_uuid, &link2, &LinkStatus::Shared).unwrap();

        // Query by predicate1 should only return link1
        let result = db.get_links_by_predicate(&p_uuid, "predicate1").unwrap();
        assert_eq!(result, vec![(link1, LinkStatus::Shared)]);

        // Query by predicate2 should only return link2
        let result = db.get_links_by_predicate(&p_uuid, "predicate2").unwrap();
        assert_eq!(result, vec![(link2, LinkStatus::Shared)]);
    }

    #[test]
    fn can_update_link() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();
        let link2 = construct_dummy_link_expression(LinkStatus::Shared);
        db.update_link(&p_uuid, &link1, &link2).unwrap();

        assert!(db.get_link(&p_uuid, &link1).unwrap().is_none());
        let result = db.get_link(&p_uuid, &link2).unwrap();
        assert_eq!(result, Some((link2, LinkStatus::Shared)));
    }

    #[test]
    fn can_remove_link() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let link1 = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_link(&p_uuid, &link1, &LinkStatus::Shared).unwrap();

        let result = db.get_link(&p_uuid, &link1).unwrap();
        assert_eq!(result, Some((link1.clone(), LinkStatus::Shared)));
        db.remove_link(&p_uuid, &link1).unwrap();
        assert!(db.get_link(&p_uuid, &link1).unwrap().is_none());
    }

    #[test]
    fn can_get_and_remove_pending_diffs() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let addition = construct_dummy_link_expression(LinkStatus::Shared);
        let removal = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_pending_diff(
            &p_uuid,
            &PerspectiveDiff {
                additions: vec![addition.clone()],
                removals: vec![removal.clone()],
            },
        )
        .unwrap();

        let (diff, ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        assert_eq!(ids.len(), 1);
        assert_eq!(diff.additions.len(), 1);
        assert_eq!(diff.removals.len(), 1);
        assert_eq!(
            diff,
            PerspectiveDiff {
                additions: vec![addition],
                removals: vec![removal],
            }
        );

        db.clear_pending_diffs(&p_uuid, ids).unwrap();
        let (diff, ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        assert_eq!(ids.len(), 0);
        assert_eq!(diff.additions.len(), 0);

        // Create 3 different diffs
        let diff1 = PerspectiveDiff {
            additions: vec![construct_dummy_link_expression(LinkStatus::Shared)],
            removals: vec![],
        };
        let diff2 = PerspectiveDiff {
            additions: vec![construct_dummy_link_expression(LinkStatus::Shared)],
            removals: vec![],
        };
        let diff3 = PerspectiveDiff {
            additions: vec![construct_dummy_link_expression(LinkStatus::Shared)],
            removals: vec![],
        };

        // Add all 3 diffs
        db.add_pending_diff(&p_uuid, &diff1).unwrap();
        db.add_pending_diff(&p_uuid, &diff2).unwrap();
        db.add_pending_diff(&p_uuid, &diff3).unwrap();

        // Get only 2 diffs using max_count
        let (diff, ids) = db.get_pending_diffs(&p_uuid, Some(2)).unwrap();

        // Assert we only got 2 diffs
        assert_eq!(ids.len(), 2);
        assert_eq!(diff.additions.len(), 2);
        assert_eq!(diff.removals.len(), 0);
    }

    /// The merged diff, applied as a receiver does (removals, then additions),
    /// leaves what the rows applied one by one leave: the last operation on an
    /// expression wins, and the other links keep their order.
    #[test]
    fn pending_diffs_merge_to_their_net_effect_in_queue_order() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let x = construct_dummy_link_expression(LinkStatus::Shared);
        let y = construct_dummy_link_expression(LinkStatus::Shared);
        let a = construct_dummy_link_expression(LinkStatus::Shared);
        let b = construct_dummy_link_expression(LinkStatus::Shared);
        let diff =
            |additions: Vec<&LinkExpression>, removals: Vec<&LinkExpression>| PerspectiveDiff {
                additions: additions.into_iter().cloned().collect(),
                removals: removals.into_iter().cloned().collect(),
            };
        // +x, +a, -y, -x, +y, +b
        for row in [
            diff(vec![&x], vec![]),
            diff(vec![&a], vec![]),
            diff(vec![], vec![&y]),
            diff(vec![], vec![&x]),
            diff(vec![&y], vec![]),
            diff(vec![&b], vec![]),
        ] {
            db.add_pending_diff(&p_uuid, &row).unwrap();
        }

        let (merged, ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        assert_eq!(ids.len(), 6);
        assert_eq!(merged, diff(vec![&a, &y, &b], vec![&x]));

        // Only the rows asked for.
        let among = db.get_pending_diffs_among(&p_uuid, &ids[3..]).unwrap();
        assert_eq!(among, diff(vec![&y, &b], vec![&x]));

        // One row that removes and adds x is read removals first: x stays.
        assert_eq!(
            merge_pending_diffs(vec![diff(vec![&x], vec![&x])]),
            diff(vec![&x], vec![])
        );
    }

    /// `get_pending_diffs_among` reads only the queued rows among the ids it is
    /// given: a row parked since (`is_pending = 0`) is never sent again, even
    /// when its id is asked for.
    #[test]
    fn get_pending_diffs_among_skips_parked_rows() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let a = construct_dummy_link_expression(LinkStatus::Shared);
        let parked_addition = construct_dummy_link_expression(LinkStatus::Shared);
        let parked_removal = construct_dummy_link_expression(LinkStatus::Shared);
        let c = construct_dummy_link_expression(LinkStatus::Shared);
        for row in [
            PerspectiveDiff {
                additions: vec![a.clone()],
                removals: vec![],
            },
            PerspectiveDiff {
                additions: vec![parked_addition.clone()],
                removals: vec![parked_removal.clone()],
            },
            PerspectiveDiff {
                additions: vec![c.clone()],
                removals: vec![],
            },
        ] {
            db.add_pending_diff(&p_uuid, &row).unwrap();
        }
        let (_, ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        assert_eq!(ids.len(), 3);

        db.park_pending_diffs(&p_uuid, vec![ids[1]]).unwrap();

        let among = db.get_pending_diffs_among(&p_uuid, &ids).unwrap();
        assert!(!among.additions.contains(&parked_addition));
        assert!(!among.removals.contains(&parked_removal));
        assert_eq!(
            among,
            PerspectiveDiff {
                additions: vec![a, c],
                removals: vec![],
            }
        );
    }

    /// A repeated operation on one expression (a failed batch stored as one row
    /// with `remove_link` called twice, or duplicates across rows) is sent once:
    /// only the last operation on each expression stays.
    #[test]
    fn repeated_operations_on_a_link_merge_to_the_last_one() {
        let x = construct_dummy_link_expression(LinkStatus::Shared);
        let add = || PerspectiveDiff {
            additions: vec![x.clone()],
            removals: vec![],
        };
        let remove = || PerspectiveDiff {
            additions: vec![],
            removals: vec![x.clone()],
        };

        assert_eq!(merge_pending_diffs(vec![add(), add()]), add());
        assert_eq!(merge_pending_diffs(vec![remove(), remove()]), remove());
        assert_eq!(
            merge_pending_diffs(vec![add(), remove(), remove()]),
            remove()
        );
        // Within one row, too.
        assert_eq!(
            merge_pending_diffs(vec![PerspectiveDiff {
                additions: vec![],
                removals: vec![x.clone(), x.clone()],
            }]),
            remove()
        );
    }

    /// The store keeps no predicate as `""` and reads it back as `None`, and
    /// `remove_link` matches either: an addition with `Some("")` and a removal
    /// with `None` are one link, so the removal cancels the addition.
    #[test]
    fn an_empty_predicate_and_no_predicate_are_one_link_in_the_merge() {
        let mut added = construct_dummy_link_expression(LinkStatus::Shared);
        added.data.predicate = Some(String::new());
        let mut removed = added.clone();
        removed.data.predicate = None;

        assert_eq!(
            merge_pending_diffs(vec![
                PerspectiveDiff {
                    additions: vec![added],
                    removals: vec![],
                },
                PerspectiveDiff {
                    additions: vec![],
                    removals: vec![removed.clone()],
                },
            ]),
            PerspectiveDiff {
                additions: vec![],
                removals: vec![removed],
            }
        );
    }

    /// An imported row is stored without a shape check, so one parked row may not
    /// parse. It must not hide the readable parked rows: the fallback sync reads
    /// them on every attempt and gives up when the read fails.
    #[test]
    fn an_unreadable_parked_row_does_not_hide_the_readable_ones() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        db.conn
            .execute(
                "INSERT INTO perspective_diff (perspective, additions, removals, is_pending) VALUES (?1, ?2, ?3, ?4)",
                params![p_uuid, "{\"not\": \"a list of links\"}", "[]", false],
            )
            .unwrap();
        let parked = construct_dummy_link_expression(LinkStatus::Shared);
        db.add_pending_diff(
            &p_uuid,
            &PerspectiveDiff {
                additions: vec![parked.clone()],
                removals: vec![],
            },
        )
        .unwrap();
        let (_, ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        db.park_pending_diffs(&p_uuid, ids).unwrap();

        assert_eq!(db.get_unsent_additions(&p_uuid).unwrap(), vec![parked]);
    }

    #[test]
    fn a_malformed_addition_does_not_hide_the_readable_links_of_its_row() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        let good = construct_dummy_link_expression(LinkStatus::Shared);
        let additions = serde_json::to_string(&vec![
            serde_json::to_value(&good).unwrap(),
            serde_json::json!({"not": "a link"}),
        ])
        .unwrap();
        db.conn
            .execute(
                "INSERT INTO perspective_diff (perspective, additions, removals, is_pending) VALUES (?1, ?2, ?3, ?4)",
                params![p_uuid, additions, "[]", false],
            )
            .unwrap();

        assert_eq!(db.get_unsent_additions(&p_uuid).unwrap(), vec![good]);
    }

    /// The notifications table of executors that named the owner by email.
    fn legacy_notifications_db() -> Ad4mDb {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.conn
            .execute_batch(
                "DROP TABLE notifications;
                 CREATE TABLE notifications (
                    id TEXT PRIMARY KEY, granted BOOLEAN NOT NULL, description TEXT NOT NULL,
                    appName TEXT NOT NULL, appUrl TEXT NOT NULL, appIconPath TEXT,
                    trigger TEXT NOT NULL, perspective_ids TEXT NOT NULL,
                    webhookUrl TEXT NOT NULL, webhookAuth TEXT NOT NULL, user_email TEXT,
                    owner_did TEXT);
                 INSERT INTO users (email, did, password_hash) VALUES ('alice@test', 'did:key:alice', 'x');
                 INSERT INTO notifications VALUES ('main', 1, '', '', '', '', '', '[]', '', '', NULL, NULL);
                 INSERT INTO notifications VALUES ('alice', 1, '', '', '', '', '', '[]', '', '', 'alice@test', NULL);
                 INSERT INTO notifications VALUES ('gone', 1, '', '', '', '', '', '[]', '', '', 'gone@test', NULL);
                 INSERT INTO notifications VALUES ('nodid', 1, '', '', '', '', '', '[]', '', '', 'nodid@test', NULL);",
            )
            .unwrap();
        db
    }

    fn owners(db: &Ad4mDb) -> Vec<(String, String)> {
        let mut owners: Vec<_> = db
            .get_notifications()
            .unwrap()
            .into_iter()
            .map(|n| (n.id, n.owner_did))
            .collect();
        owners.sort();
        owners
    }

    #[test]
    fn migration_moves_notification_owners_from_email_to_did() {
        let db = legacy_notifications_db();
        db.migrate_notification_owners("did:key:main").unwrap();
        assert_eq!(
            owners(&db),
            vec![
                ("alice".to_string(), "did:key:alice".to_string()),
                ("main".to_string(), "did:key:main".to_string()),
            ],
            "a user's row takes the user's DID, a NULL email the main agent's; rows of a deleted user or one without a DID go"
        );

        // The email column is gone, so a second run changes nothing.
        db.migrate_notification_owners("did:key:other").unwrap();
        assert_eq!(owners(&db).len(), 2);
        assert_eq!(owners(&db)[1].1, "did:key:main");
    }

    /// A data folder from a `dev` build before D16 names billing rows by `user_email`. No
    /// migration exists: start-up stops with a message that says so, not with a missing
    /// column error from a later statement.
    #[test]
    fn a_data_folder_from_before_did_keys_is_refused_with_a_message() {
        for table in ["compute_log", "payment_requests"] {
            let dir = tempfile::tempdir().unwrap();
            let path = dir.path().join("ad4m.db");
            Connection::open(&path)
                .unwrap()
                .execute_batch(&format!(
                    "CREATE TABLE {table} (id INTEGER PRIMARY KEY, user_email TEXT NOT NULL)"
                ))
                .unwrap();
            let err = Ad4mDb::new(path.to_str().unwrap())
                .err()
                .expect(table)
                .to_string();
            assert!(
                err.contains("fresh data folder") && err.contains(table),
                "{table}: {err}"
            );
        }
    }

    #[test]
    fn one_did_names_one_user() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.add_user("did:key:same", Some("a@test"), Some("pw"))
            .unwrap();
        assert!(db
            .add_user("did:key:same", Some("b@test"), Some("pw"))
            .is_err());
    }

    #[test]
    fn one_email_names_one_user_and_accounts_without_an_email_do_not_collide() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.add_user("did:key:a", Some("a@test"), Some("pw"))
            .unwrap();
        assert!(db
            .add_user("did:key:b", Some("a@test"), Some("pw"))
            .is_err());
        // An account made with a device key has no email and no password.
        db.add_user("did:key:c", None, None).unwrap();
        db.add_user("did:key:d", None, None).unwrap();
        assert_eq!(db.get_email_by_did("did:key:c").unwrap(), None);
        assert_eq!(
            db.get_email_by_did("did:key:a").unwrap().as_deref(),
            Some("a@test")
        );
        let keyed = db.get_user_by_did("did:key:d").unwrap().unwrap();
        assert_eq!(keyed.did, "did:key:d");
        assert_eq!(keyed.email, None);
        assert_eq!(db.list_users().unwrap().len(), 3);
    }

    /// A data folder whose `users` table is keyed by `username` opens, keeps each account
    /// under its DID with the old username as its email, and drops a row with no DID.
    #[test]
    fn a_users_table_keyed_by_username_moves_to_the_did_key() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m.db");
        Connection::open(&path)
            .unwrap()
            .execute_batch(
                "CREATE TABLE users (
                    username TEXT PRIMARY KEY,
                    password_hash TEXT NOT NULL,
                    did TEXT NOT NULL DEFAULT '',
                    last_seen INTEGER,
                    remaining_credits REAL DEFAULT 0,
                    hot_wallet_address TEXT,
                    free_access BOOLEAN DEFAULT 0
                 );
                 INSERT INTO users VALUES ('old@test', 'hash', 'did:key:old', 7, 12.5, '0xwallet', 1);
                 INSERT INTO users VALUES ('nodid@test', 'hash', '', NULL, 3.0, NULL, 0);",
            )
            .unwrap();

        let db = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        let users = db.list_users().unwrap();
        assert_eq!(users.len(), 1, "the row with no DID is dropped");
        let old = db.get_user_by_did("did:key:old").unwrap().unwrap();
        assert_eq!(old.email.as_deref(), Some("old@test"));
        assert_eq!(db.get_agent_credits("did:key:old").unwrap(), 12.5);
        assert!(db.get_agent_free_access("did:key:old").unwrap());
        assert_eq!(
            db.get_agent_hot_wallet("did:key:old").unwrap().as_deref(),
            Some("0xwallet")
        );
        // The moved table takes an account with no email, and a second open changes nothing.
        db.add_user("did:key:keyed", None, None).unwrap();
        drop(db);
        let reopened = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        assert_eq!(reopened.list_users().unwrap().len(), 2);
    }

    #[test]
    fn migration_gives_rows_from_before_user_email_to_the_main_agent() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.conn
            .execute_batch(
                "DROP TABLE notifications;
                 CREATE TABLE notifications (
                    id TEXT PRIMARY KEY, granted BOOLEAN NOT NULL, description TEXT NOT NULL,
                    appName TEXT NOT NULL, appUrl TEXT NOT NULL, appIconPath TEXT,
                    trigger TEXT NOT NULL, perspective_ids TEXT NOT NULL,
                    webhookUrl TEXT NOT NULL, webhookAuth TEXT NOT NULL, owner_did TEXT);
                 INSERT INTO notifications VALUES ('old', 1, '', '', '', '', '', '[]', '', '', NULL);",
            )
            .unwrap();
        assert_eq!(owners(&db), vec![], "a row without an owner is never read");
        db.migrate_notification_owners("did:key:main").unwrap();
        assert_eq!(
            owners(&db),
            vec![("old".to_string(), "did:key:main".to_string())]
        );
    }

    #[test]
    fn import_names_legacy_notification_owners_by_did() {
        // A migrated table, whose `owner_did` column accepts NULL.
        let db = legacy_notifications_db();
        db.conn.execute("DELETE FROM notifications", []).unwrap();
        db.migrate_notification_owners("did:key:main").unwrap();
        let notification = |id: &str, owner: serde_json::Value| {
            let mut n = serde_json::json!({
                "id": id, "description": "", "app_name": "", "app_url": "", "app_icon_path": "",
                "trigger": "", "perspective_ids": "[]", "webhook_url": "", "webhook_auth": "",
                "granted": true,
            });
            n.as_object_mut()
                .unwrap()
                .extend(owner.as_object().unwrap().clone());
            n
        };
        let data = serde_json::json!({
            // A billing restore must name every target user. An export from before accounts
            // were keyed by DID names the email `username`.
            "users": [
                { "username": "alice@test", "did": "did:key:alice", "password_hash": "x" },
            ],
            "unyt_settlements": [],
            "notifications": [
                notification("current", serde_json::json!({ "owner_did": "did:key:bob" })),
                notification("alice", serde_json::json!({ "user_email": "alice@test" })),
                notification("main", serde_json::json!({ "user_email": null })),
                notification("gone", serde_json::json!({ "user_email": "gone@test" })),
            ],
        });
        let result = db.import_from_json(data, Some("did:key:main")).unwrap();
        assert_eq!(
            result.notifications.failed, 1,
            "nobody owns the deleted user's row"
        );
        let stored: i64 = db
            .conn
            .query_row("SELECT COUNT(*) FROM notifications", [], |row| row.get(0))
            .unwrap();
        assert_eq!(stored, 3, "the ownerless row is not stored");
        assert_eq!(
            owners(&db),
            vec![
                ("alice".to_string(), "did:key:alice".to_string()),
                ("current".to_string(), "did:key:bob".to_string()),
                ("main".to_string(), "did:key:main".to_string()),
            ]
        );
    }

    #[test]
    fn can_handle_notifications() {
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create a test notification
        let notification = NotificationInput {
            description: "Test Description".to_string(),
            app_name: "Test App Name".to_string(),
            app_url: "Test App URL".to_string(),
            app_icon_path: "Test App Icon Path".to_string(),
            trigger: "SELECT * FROM link WHERE predicate = 'test://trigger'".to_string(),
            perspective_ids: vec!["Test Perspective ID".to_string()],
            webhook_url: "Test Webhook URL".to_string(),
            webhook_auth: "Test Webhook Auth".into(),
        };

        // Add the test notification
        let notification_id = db
            .add_notification(notification, "did:key:main", false)
            .unwrap();
        // Get all notifications
        let notifications = db.get_notifications().unwrap();

        // Ensure the test notification is in the list of notifications and has all properties set
        let test_notification = notifications
            .iter()
            .find(|n| n.id == notification_id)
            .unwrap();
        assert_eq!(test_notification.description, "Test Description");
        assert_eq!(test_notification.app_name, "Test App Name");
        assert_eq!(test_notification.app_url, "Test App URL");
        assert_eq!(
            test_notification.app_icon_path,
            "Test App Icon Path".to_string()
        );
        assert_eq!(
            test_notification.trigger,
            "SELECT * FROM link WHERE predicate = 'test://trigger'"
        );
        assert_eq!(
            test_notification.perspective_ids,
            vec!["Test Perspective ID".to_string()]
        );
        assert_eq!(test_notification.webhook_url, "Test Webhook URL");
        assert!(test_notification
            .webhook_auth
            .expose_for_compare("Test Webhook Auth"));

        // Modify the test notification
        let updated_notification = Notification {
            id: notification_id.clone(),
            granted: true,
            description: "Update Test Description".to_string(),
            app_name: "Test App Name".to_string(),
            app_url: "Test App URL".to_string(),
            app_icon_path: "Test App Icon Path".to_string(),
            trigger: "SELECT * FROM link WHERE predicate = 'test://updated'".to_string(),
            perspective_ids: vec!["Test Perspective ID".to_string()],
            webhook_url: "Test Webhook URL".to_string(),
            webhook_auth: "Test Webhook Auth".into(),
            owner_did: "did:key:main".to_string(),
        };

        // Update the test notification
        let updated = db
            .update_notification(notification_id.clone(), &updated_notification)
            .unwrap();
        assert!(updated);

        // Check if the notification is updated
        let updated_notifications = db.get_notifications().unwrap();
        let updated_test_notification = updated_notifications
            .iter()
            .find(|n| n.id == notification_id)
            .unwrap();
        assert_eq!(
            updated_test_notification.description,
            "Update Test Description"
        );

        // Remove the test notification
        db.remove_notification(notification_id.clone()).unwrap();
        // Ensure the test notification is removed
        let notifications_after_removal = db.get_notifications().unwrap();
        assert!(notifications_after_removal
            .iter()
            .all(|n| n.id != notification_id));
    }

    #[test]
    fn test_notification_query_validation_with_string_literals() {
        let db = Ad4mDb::new(":memory:").unwrap();

        // Should accept: keyword inside string literal
        let notification1 = NotificationInput {
            description: "Test".to_string(),
            app_name: "Test".to_string(),
            app_url: "Test".to_string(),
            app_icon_path: "Test".to_string(),
            trigger: "SELECT * FROM link WHERE data = 'DELETE this'".to_string(),
            perspective_ids: vec!["test".to_string()],
            webhook_url: "".to_string(),
            webhook_auth: "".into(),
        };

        let result1 = db.add_notification(notification1, "did:key:main", false);
        assert!(result1.is_ok(), "Should allow DELETE inside string literal");

        // Should reject: actual DELETE operation
        let notification2 = NotificationInput {
            description: "Test".to_string(),
            app_name: "Test".to_string(),
            app_url: "Test".to_string(),
            app_icon_path: "Test".to_string(),
            trigger: "DELETE FROM link WHERE id = 123".to_string(),
            perspective_ids: vec!["test".to_string()],
            webhook_url: "".to_string(),
            webhook_auth: "".into(),
        };

        let result2 = db.add_notification(notification2, "did:key:main", false);
        assert!(result2.is_err(), "Should reject actual DELETE operation");
        assert!(result2.unwrap_err().to_string().contains("DELETE"));

        // Should accept: escaped quotes with keyword
        let notification3 = NotificationInput {
            description: "Test".to_string(),
            app_name: "Test".to_string(),
            app_url: "Test".to_string(),
            app_icon_path: "Test".to_string(),
            trigger: r#"SELECT * FROM link WHERE data = "Don\'t DELETE this""#.to_string(),
            perspective_ids: vec!["test".to_string()],
            webhook_url: "".to_string(),
            webhook_auth: "".into(),
        };

        let result3 = db.add_notification(notification3, "did:key:main", false);
        assert!(result3.is_ok(), "Should allow DELETE inside escaped string");
    }

    #[test]
    fn test_task_operations() {
        let db = Ad4mDb::new(":memory:").unwrap();

        // Test adding a task
        let name = "Test Task".to_string();
        let model_id = "test_model".to_string();
        let system_prompt = "Test system prompt".to_string();
        let prompt_examples = vec![AIPromptExamples {
            input: "Test human prompt".to_string(),
            output: "Test AI response".to_string(),
        }];

        let task_id = db
            .add_task(
                name.clone(),
                model_id.clone(),
                system_prompt.clone(),
                prompt_examples.clone(),
                None,
                None,
            )
            .unwrap();

        // Test getting the task
        let retrieved_task = db.get_task(task_id.clone()).unwrap().unwrap();
        assert_eq!(retrieved_task.task_id, task_id);
        assert_eq!(retrieved_task.model_id, model_id);
        assert_eq!(retrieved_task.system_prompt, system_prompt);
        assert_eq!(retrieved_task.prompt_examples, prompt_examples);

        // Test getting all tasks
        let all_tasks = db.get_tasks().unwrap();
        assert_eq!(all_tasks.len(), 1);
        assert_eq!(all_tasks[0].task_id, task_id);

        // Test removing the task
        db.remove_task(task_id.clone()).unwrap();

        // Ensure the task is removed
        let task_after_removal = db.get_task(task_id.clone()).unwrap();
        assert!(task_after_removal.is_none());

        let all_tasks_after_removal = db.get_tasks().unwrap();
        assert!(all_tasks_after_removal.is_empty());
    }

    #[test]
    fn test_models_crud() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let id = db
            .add_model(&model_on(&db, "Test Model", ModelType::Llm))
            .unwrap();

        let models = db.get_models().unwrap();
        assert_eq!(models.len(), 1);
        let model = &models[0];
        assert_eq!(model.id, id);
        assert_eq!(model.name, "Test Model");
        assert_eq!(model.model_type, ModelType::Llm);
        assert_eq!(model.remote_model, "Test Model-remote");
        assert_eq!(model.native_tools, None);
        assert_eq!(db.get_model(id.clone()).unwrap().as_ref(), Some(model));

        db.remove_model(&id).unwrap();
        assert!(db.get_models().unwrap().is_empty());
    }

    /// Model `name` of `model_type` on a new endpoint, known there as `<name>-remote`.
    fn model_on(db: &Ad4mDb, name: &str, model_type: ModelType) -> ModelInput {
        let endpoint = Endpoint::for_test(
            &format!("{name}-endpoint"),
            EndpointKind::Vllm,
            &format!(
                "http://127.0.0.1:{}",
                8000 + db.get_endpoints().unwrap().len()
            ),
            "",
        );
        db.insert_endpoint(&endpoint).unwrap();
        ModelInput {
            name: name.to_string(),
            model_type,
            endpoint_id: endpoint.id,
            remote_model: format!("{name}-remote"),
            native_tools: None,
        }
    }

    #[test]
    fn test_update_model() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let model_id = db
            .add_model(&model_on(&db, "Test Model", ModelType::Llm))
            .unwrap();

        let mut updated = model_on(&db, "Updated Model", ModelType::Embedding);
        updated.native_tools = Some(true);
        db.update_model(&model_id, &updated).unwrap();

        let retrieved = db.get_model(model_id.clone()).unwrap().unwrap();
        assert_eq!(retrieved.name, "Updated Model");
        assert_eq!(retrieved.model_type, ModelType::Embedding);
        assert_eq!(retrieved.endpoint_id, updated.endpoint_id);
        assert_eq!(retrieved.remote_model, "Updated Model-remote");
        assert_eq!(retrieved.native_tools, Some(true));

        // Clearing the flag clears it in the store.
        updated.native_tools = None;
        db.update_model(&model_id, &updated).unwrap();
        assert_eq!(db.get_model(model_id).unwrap().unwrap().native_tools, None);
    }

    #[test]
    fn can_set_and_get_default_model() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let model_id = db
            .add_model(&model_on(&db, "test-model", ModelType::Llm))
            .unwrap();
        assert!(db.get_default_model(ModelType::Llm).unwrap().is_none());

        db.set_default_model(ModelType::Llm, &model_id).unwrap();
        assert_eq!(
            db.get_default_model(ModelType::Llm).unwrap().as_deref(),
            Some(model_id.as_str())
        );

        let model2_id = db
            .add_model(&model_on(&db, "test-model-2", ModelType::Transcription))
            .unwrap();
        db.set_default_model(ModelType::Transcription, &model2_id)
            .unwrap();
        assert_eq!(
            db.get_default_model(ModelType::Transcription).unwrap(),
            Some(model2_id)
        );
    }

    #[test]
    fn default_model_must_exist_have_its_type_and_go_with_it() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let llm_id = db
            .add_model(&model_on(&db, "an-llm", ModelType::Llm))
            .unwrap();

        // Both refusals are the caller's mistake, which the API answers as a bad request.
        let refused = |r: Ad4mDbResult<()>| {
            r.expect_err("refused")
                .downcast_ref::<InvalidDefaultModel>()
                .is_some()
        };
        assert!(
            refused(db.set_default_model(ModelType::Embedding, &llm_id)),
            "an LLM is not an embedding model"
        );
        assert!(
            refused(db.set_default_model(ModelType::Llm, "no-such-model")),
            "a default must name a model that exists"
        );
        assert_eq!(db.get_default_model(ModelType::Embedding).unwrap(), None);

        db.set_default_model(ModelType::Llm, &llm_id).unwrap();
        db.remove_model(&llm_id).unwrap();
        assert_eq!(
            db.get_default_model(ModelType::Llm).unwrap(),
            None,
            "removing a model clears the default that pointed at it"
        );
    }

    #[test]
    fn can_get_pending_diffs_by_size() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();

        // Create 10 diffs with large content
        for _ in 0..10 {
            let diff = PerspectiveDiff {
                additions: vec![
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                ],
                removals: vec![
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                    construct_dummy_link_expression(LinkStatus::Shared),
                ],
            };
            db.add_pending_diff(&p_uuid, &diff).unwrap();
        }

        // Get all diffs first to calculate total size
        let (all_diffs, all_ids) = db.get_pending_diffs(&p_uuid, None).unwrap();
        assert_eq!(all_ids.len(), 10);

        let total_serialized = serde_json::to_string(&all_diffs).unwrap();
        let total_size = total_serialized.len();

        // Use half of total size as limit - should get roughly half the diffs
        let half_size = total_size / 2;
        let (half_diffs, half_ids) = db
            .get_pending_diffs_by_size(&p_uuid, half_size, Some(10))
            .unwrap();

        // Verify we got fewer diffs than total
        assert!(half_ids.len() < all_ids.len());

        // Verify the serialized size is under our limit
        let half_serialized = serde_json::to_string(&half_diffs).unwrap();
        assert!(half_serialized.len() <= half_size || half_ids.len() == 1);

        // Test with size bigger than total - should get all diffs
        let (full_diffs, full_ids) = db
            .get_pending_diffs_by_size(&p_uuid, total_size * 2, Some(10))
            .unwrap();
        assert_eq!(full_ids.len(), 10);
        assert_eq!(full_diffs.additions.len(), 50); // 10 diffs * 5 additions
        assert_eq!(full_diffs.removals.len(), 50); // 10 diffs * 5 removals
    }

    /// The size pick takes the longest run of oldest rows that fits, and it and the id
    /// read parse only the rows they return: a row past them that does not parse (a
    /// panic in the row reader) is never read.
    #[test]
    fn the_size_pick_and_the_id_read_parse_only_the_rows_they_return() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let p_uuid = Uuid::new_v4().to_string();
        for _ in 0..10 {
            let diff = PerspectiveDiff {
                additions: vec![construct_dummy_link_expression(LinkStatus::Shared)],
                removals: vec![],
            };
            db.add_pending_diff(&p_uuid, &diff).unwrap();
        }
        let ids = db.pending_diff_ids(&p_uuid, 10).unwrap();
        assert_eq!(ids.len(), 10);
        let three = serde_json::to_string(&db.get_pending_diffs_among(&p_uuid, &ids[..3]).unwrap())
            .unwrap()
            .len();
        db.conn
            .execute(
                "INSERT INTO perspective_diff (perspective, additions, removals, is_pending) VALUES (?1, ?2, ?3, ?4)",
                params![p_uuid, "{\"not\": \"a list of links\"}", "[]", true],
            )
            .unwrap();

        let (diff, picked) = db.get_pending_diffs_by_size(&p_uuid, three, None).unwrap();
        assert_eq!(picked, ids[..3].to_vec());
        assert_eq!(diff.additions.len(), 3);
        assert_eq!(db.pending_diff_ids(&p_uuid, 100).unwrap().len(), 11);
        assert_eq!(db.pending_diff_ids(&p_uuid, 2).unwrap(), ids[..2].to_vec());
    }

    #[test]
    fn test_user_management() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Test user creation
        let test_username = "test@example.com";
        let test_did = "did:key:z6MkiTBz1ymuepAQ4HEHYSF1H8quG5GLVVQR3djdX3mDooWp";
        let test_password = "testpassword123";

        // Add user should succeed
        let add_result = db.add_user(test_did, Some(test_username), Some(test_password));
        assert!(
            add_result.is_ok(),
            "Failed to add user: {:?}",
            add_result.err()
        );

        // Get user should return the same user (without password_hash)
        let retrieved_user = db.get_user(test_username).unwrap();
        assert_eq!(retrieved_user.email.as_deref(), Some(test_username));
        assert_eq!(retrieved_user.did, test_did);
        // Password verification should work (tests that password is properly hashed)

        // Verify password should work
        assert!(db
            .verify_user_password(test_username, test_password)
            .unwrap());
        assert!(!db
            .verify_user_password(test_username, "wrongpassword")
            .unwrap());

        // Test duplicate user creation should fail
        let duplicate_result = db.add_user(test_did, Some(test_username), Some(test_password));
        assert!(
            duplicate_result.is_err(),
            "Duplicate user creation should fail"
        );

        // Test getting non-existent user should fail
        let non_existent_result = db.get_user("nonexistent@example.com");
        assert!(
            non_existent_result.is_err(),
            "Getting non-existent user should fail"
        );

        println!("✅ User management tests passed");
    }

    #[test]
    fn test_multiple_users() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create multiple test users
        let user1_username = "user1@example.com";
        let user1_did = "did:key:z6MkiTBz1ymuepAQ4HEHYSF1H8quG5GLVVQR3djdX3mDooWp";
        let user1_password = "password1";

        let user2_username = "user2@example.com";
        let user2_did = "did:key:z6MkjRagNiMu4CWTaH5SBDeKHyYoPP2ooXqPoy3GmASHLtF6";
        let user2_password = "password2";

        // Add both users
        db.add_user(user1_did, Some(user1_username), Some(user1_password))
            .unwrap();
        db.add_user(user2_did, Some(user2_username), Some(user2_password))
            .unwrap();

        // Verify both users can be retrieved independently
        let retrieved_user1 = db.get_user(user1_username).unwrap();
        let retrieved_user2 = db.get_user(user2_username).unwrap();

        assert_eq!(retrieved_user1.email.as_deref(), Some(user1_username));
        assert_eq!(retrieved_user1.did, user1_did);
        // Verify password hashing works
        assert!(db
            .verify_user_password(user1_username, user1_password)
            .unwrap());

        assert_eq!(retrieved_user2.email.as_deref(), Some(user2_username));
        assert_eq!(retrieved_user2.did, user2_did);
        // Verify password hashing works
        assert!(db
            .verify_user_password(user2_username, user2_password)
            .unwrap());

        // Verify users have different DIDs
        assert_ne!(retrieved_user1.did, retrieved_user2.did);

        println!("✅ Multiple users management tests passed");
    }

    #[test]
    fn test_user_table_schema() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Verify the users table was created by trying to query it
        let result = db
            .conn
            .prepare("SELECT name FROM sqlite_master WHERE type='table' AND name='users'");
        assert!(result.is_ok(), "Users table should exist");

        let mut stmt = result.unwrap();
        let table_exists = stmt.query_row([], |row| {
            let table_name: String = row.get(0)?;
            Ok(table_name == "users")
        });

        assert!(
            table_exists.is_ok() && table_exists.unwrap(),
            "Users table should exist and be named 'users'"
        );

        // Verify table schema by checking column info
        let schema_result = db.conn.prepare("PRAGMA table_info(users)");
        assert!(
            schema_result.is_ok(),
            "Should be able to get users table schema"
        );

        println!("✅ User table schema tests passed");
    }

    #[test]
    fn test_user_password_handling() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Test user with various password formats
        let users = vec![
            (
                "user_simple@example.com",
                "did:key:z6MkiTBz1ymuepAQ4HEHYSF1H8quG5GLVVQR3djdX3mDooWp",
                "simple",
            ),
            (
                "user_complex@example.com",
                "did:key:z6MkjRagNiMu4CWTaH5SBDeKHyYoPP2ooXqPoy3GmASHLtF6",
                "Complex!Password123@#$",
            ),
            (
                "user_unicode@example.com",
                "did:key:z6MkrJVnaZjsXc2WrVjsXc2WrVjsXc2WrVjsXc2WrVjsXc2W",
                "пароль🔐密码",
            ),
        ];

        // Add all users
        for (username, did, password) in &users {
            let result = db.add_user(did, Some(username), Some(password));
            assert!(
                result.is_ok(),
                "Failed to add user {}: {:?}",
                username,
                result.err()
            );
        }

        // Verify all users can be retrieved and passwords can be verified
        for (username, _did, password) in &users {
            let retrieved = db.get_user(username).unwrap();
            // Verify user info is correct
            assert_eq!(
                retrieved.email.as_deref(),
                Some(*username),
                "Email should match for {}",
                username
            );

            // Password verification should work (tests that password is properly hashed)
            assert!(
                db.verify_user_password(username, password).unwrap(),
                "Password verification should succeed for {}",
                username
            );
            assert!(
                !db.verify_user_password(username, "wrongpassword").unwrap(),
                "Wrong password should fail for {}",
                username
            );
        }

        println!("✅ User password handling tests passed");
    }

    #[test]
    fn test_neighbourhood_owners_management() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create a neighbourhood perspective
        let neighbourhood_url = "neighbourhood://test123";
        let perspective = PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("Test Neighbourhood".to_string()),
            neighbourhood: None,
            shared_url: Some(neighbourhood_url.to_string()),
            state: PerspectiveState::Synced,
            owners: Some(vec!["did:key:user1".to_string()]),
        };

        // Add perspective to database
        db.add_perspective(&perspective).unwrap();

        // Test adding owners
        db.add_owner_to_neighbourhood(neighbourhood_url, "did:key:user2")
            .unwrap();
        db.add_owner_to_neighbourhood(neighbourhood_url, "did:key:user3")
            .unwrap();

        // Test duplicate owner (should not add twice)
        db.add_owner_to_neighbourhood(neighbourhood_url, "did:key:user2")
            .unwrap();

        // Retrieve owners
        let owners = db.get_neighbourhood_owners(neighbourhood_url).unwrap();

        // Verify owners
        assert_eq!(owners.len(), 3);
        assert!(owners.contains(&"did:key:user1".to_string()));
        assert!(owners.contains(&"did:key:user2".to_string()));
        assert!(owners.contains(&"did:key:user3".to_string()));

        // Test retrieving perspective with owners
        let all_perspectives = db.get_all_perspectives().unwrap();
        let retrieved_perspective = all_perspectives
            .iter()
            .find(|p| p.shared_url.as_ref() == Some(&neighbourhood_url.to_string()))
            .unwrap();

        assert_eq!(retrieved_perspective.get_owners().len(), 3);
        assert!(retrieved_perspective.is_owned_by("did:key:user2"));
        assert!(!retrieved_perspective.is_owned_by("did:key:user4"));

        println!("✅ Neighbourhood owners management tests passed");
    }

    #[test]
    fn test_user_last_seen_tracking() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create test user
        db.add_user(
            "did:key:test123",
            Some("test@example.com"),
            Some("testpassword"),
        )
        .unwrap();

        // Verify initial last_seen is None
        let user = db.get_user("test@example.com").unwrap();
        assert!(user.last_seen.is_none(), "Initial last_seen should be None");

        // Update last_seen
        db.update_user_last_seen("test@example.com").unwrap();

        // Verify last_seen was updated
        let user = db.get_user("test@example.com").unwrap();
        assert!(
            user.last_seen.is_some(),
            "last_seen should be set after update"
        );

        let last_seen_timestamp = user.last_seen.unwrap();
        let now = chrono::Utc::now().timestamp();
        assert!(
            (now - last_seen_timestamp).abs() < 2,
            "last_seen should be within 2 seconds of now"
        );

        // Update again and verify it changes
        std::thread::sleep(std::time::Duration::from_secs(1));
        db.update_user_last_seen("test@example.com").unwrap();

        let user_updated = db.get_user("test@example.com").unwrap();
        assert!(
            user_updated.last_seen.unwrap() > last_seen_timestamp,
            "last_seen should be updated to newer timestamp"
        );

        println!("✅ User last_seen tracking tests passed");
    }

    #[test]
    fn test_list_users_ordering() {
        // Initialize test database
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create users with different last_seen times
        db.add_user("did:key:user1", Some("user1@example.com"), Some("pass1"))
            .unwrap();
        db.add_user("did:key:user2", Some("user2@example.com"), Some("pass2"))
            .unwrap();
        db.add_user("did:key:user3", Some("user3@example.com"), Some("pass3"))
            .unwrap();

        // Update last_seen for users in specific order
        db.update_user_last_seen("user2@example.com").unwrap();
        std::thread::sleep(std::time::Duration::from_secs(2)); // Sleep 2 seconds to ensure different timestamps (i32 seconds)
        db.update_user_last_seen("user3@example.com").unwrap();
        // user1 has no last_seen

        // List users - should be ordered by last_seen DESC (most recent first, nulls last)
        let users = db.list_users().unwrap();
        assert_eq!(users.len(), 3);
        assert_eq!(
            users[0].email.as_deref(),
            Some("user3@example.com"),
            "Most recent should be first"
        );
        assert_eq!(
            users[1].email.as_deref(),
            Some("user2@example.com"),
            "Second most recent"
        );
        assert_eq!(
            users[2].email.as_deref(),
            Some("user1@example.com"),
            "Null last_seen should be last"
        );

        println!("✅ User list ordering tests passed");
    }

    #[test]
    fn test_list_user_statistics_includes_counts_and_free_access() {
        let db = Ad4mDb::new(":memory:").unwrap();

        db.add_user("did:key:stats1", Some("stats1@example.com"), Some("pass1"))
            .unwrap();
        // An account without an email is listed too, by its DID.
        db.add_user("did:key:stats2", None, None).unwrap();
        db.update_user_last_seen("stats1@example.com").unwrap();
        db.set_agent_free_access("did:key:stats1", true).unwrap();

        db.add_perspective(&PerspectiveHandle {
            name: Some("User 1 Perspective".into()),
            uuid: "perspective-1".into(),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: Some(vec!["did:key:stats1".into()]),
        })
        .unwrap();

        let users = db.list_user_statistics().unwrap();
        assert_eq!(users.len(), 2);
        assert_eq!(users[0].did, "did:key:stats1");
        assert_eq!(users[0].email.as_deref(), Some("stats1@example.com"));
        assert!(users[0].last_seen.is_some());
        assert_eq!(users[0].perspective_count, 1);
        assert_eq!(users[0].remaining_credits, "0");
        assert!(users[0].free_access);
        assert_eq!(users[1].did, "did:key:stats2");
        assert_eq!(users[1].email, None);
        assert_eq!(users[1].perspective_count, 0);
        assert!(!users[1].free_access);

        println!("✅ User statistics tests passed");
    }

    #[test]
    fn test_payment_requests_crud() {
        let db = Ad4mDb::new(":memory:").unwrap();

        // Create a user first
        db.add_user("did:test:alice", Some("alice@example.com"), Some("hash123"))
            .unwrap();

        // Create payment request
        let id = db
            .create_payment_request("did:test:alice", "100.5", "uhCAkABC123")
            .unwrap();
        assert!(id > 0);

        // Should appear in pending list
        let pending = db.get_pending_payment_requests().unwrap();
        assert_eq!(pending.len(), 1);
        assert_eq!(pending[0].agent_did, "did:test:alice");
        assert_eq!(pending[0].amount_hot, "100.5");
        assert_eq!(
            pending[0].proposal_action_hash.as_deref(),
            Some("uhCAkABC123")
        );
        assert_eq!(pending[0].status, "pending");

        // Complete it
        db.complete_payment_request("uhCAkABC123").unwrap();

        // No longer pending
        let pending = db.get_pending_payment_requests().unwrap();
        assert_eq!(pending.len(), 0);

        // Completing again is a no-op (already completed)
        db.complete_payment_request("uhCAkABC123").unwrap();

        println!("✅ Payment requests CRUD tests passed");
    }

    #[test]
    fn test_get_agent_by_hot_wallet_address() {
        let db = Ad4mDb::new(":memory:").unwrap();

        // Alice has an email, bob has none: both are found by their DID.
        db.add_user("did:test:alice", Some("alice@example.com"), Some("hash1"))
            .unwrap();
        db.add_user("did:test:bob", None, None).unwrap();

        // No wallet set yet
        let result = db.get_agent_by_hot_wallet_address("uhCAkXYZ").unwrap();
        assert!(result.is_none());

        // Set wallet
        db.set_agent_hot_wallet("did:test:alice", "uhCAkXYZ")
            .unwrap();
        db.set_agent_hot_wallet("did:test:bob", "uhCAkBob").unwrap();

        // Should find alice, and bob who has no email
        let result = db.get_agent_by_hot_wallet_address("uhCAkXYZ").unwrap();
        assert_eq!(result.as_deref(), Some("did:test:alice"));
        let result = db.get_agent_by_hot_wallet_address("uhCAkBob").unwrap();
        assert_eq!(result.as_deref(), Some("did:test:bob"));

        // No account has this wallet
        let result = db.get_agent_by_hot_wallet_address("uhCAkOther").unwrap();
        assert!(result.is_none());

        println!("✅ Reverse wallet lookup tests passed");
    }

    #[test]
    fn test_multiple_payment_requests() {
        let db = Ad4mDb::new(":memory:").unwrap();

        db.add_user("did:test:alice", Some("alice@example.com"), Some("hash1"))
            .unwrap();

        // Create multiple requests
        db.create_payment_request("did:test:alice", "50", "hash1")
            .unwrap();
        db.create_payment_request("did:test:alice", "75", "hash2")
            .unwrap();
        db.create_payment_request("did:test:alice", "100", "hash3")
            .unwrap();

        let pending = db.get_pending_payment_requests().unwrap();
        assert_eq!(pending.len(), 3);

        // Complete one
        db.complete_payment_request("hash2").unwrap();

        let pending = db.get_pending_payment_requests().unwrap();
        assert_eq!(pending.len(), 2);
        assert!(pending
            .iter()
            .all(|r| r.proposal_action_hash.as_deref() != Some("hash2")));

        println!("✅ Multiple payment requests tests passed");
    }

    /// SQLite's plan for `sql`, one detail line per step.
    fn query_plan(db: &Ad4mDb, sql: &str, keys: &[&str]) -> Vec<String> {
        let mut stmt = db
            .conn
            .prepare(&format!("EXPLAIN QUERY PLAN {sql}"))
            .unwrap();
        stmt.query_map(rusqlite::params_from_iter(keys), |row| {
            row.get::<_, String>(3)
        })
        .unwrap()
        .collect::<Result<_, _>>()
        .unwrap()
    }

    /// The pass reads one instance's row per instance it sweeps. Those reads,
    /// and the narrowed batch read, must be key lookups on `instance` too:
    /// filtering after a read of every row the agent has here made one sweep
    /// O(instances²) (Marvin, #1425).
    #[test]
    fn flow_replica_reads_look_up_the_instance_by_key() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let key = "(perspective=? AND agent_did=? AND instance=?)";
        // Control: the read of every row the agent has here — the statement
        // both one-instance reads ran before — plans without `instance=?`,
        // so the checks below tell the two shapes apart.
        let all = query_plan(&db, &flow_replica_rows_sql(None), &["p", "a"]);
        assert!(
            !all.iter().any(|step| step.contains(key)),
            "the unnarrowed read scans the agent's rows: {all:?}"
        );
        let one = query_plan(&db, FLOW_REPLICA_ROW_SQL, &["p", "a", "i"]);
        assert!(
            one.len() == 1 && one[0].starts_with("SEARCH") && one[0].contains(key),
            "the one-instance read is a primary-key lookup: {one:?}"
        );
        let some = query_plan(&db, &flow_replica_rows_sql(Some(2)), &["p", "a", "i", "j"]);
        assert!(
            some.iter().any(|step| step.contains(key)),
            "the narrowed read looks each instance up: {some:?}"
        );
    }

    #[test]
    fn flow_replica_reads_return_only_the_named_instances() {
        let db = Ad4mDb::new(":memory:").unwrap();
        for (agent, instance, state) in [
            ("alice", "a", Some("x")),
            ("alice", "b", None),
            ("alice", "c", Some("z")),
            ("bob", "a", Some("y")),
        ] {
            db.seed_flow_replica_state("p", agent, instance).unwrap();
            if let Some(state) = state {
                db.record_flow_replica_pass("p", agent, instance, Some(state), &[], "t")
                    .unwrap();
            }
        }
        db.seed_flow_replica_state("q", "alice", "a").unwrap();

        let row = |instance: &str, state: Option<&str>| FlowReplicaStateRow {
            instance: instance.to_string(),
            current_state: state.map(str::to_string),
            derived_at: state.map(|_| "t".to_string()),
        };
        assert_eq!(
            db.get_flow_replica_state("p", "alice", "a").unwrap(),
            Some(row("a", Some("x")))
        );
        assert_eq!(
            db.get_flow_replica_state("p", "alice", "b").unwrap(),
            Some(row("b", None)),
            "a seeded row is a row, with no state"
        );
        assert_eq!(db.get_flow_replica_state("p", "alice", "zz").unwrap(), None);
        assert_eq!(db.get_flow_replica_state("p", "carol", "a").unwrap(), None);

        let named = ["c".to_string(), "a".into(), "zz".into(), "a".into()];
        assert_eq!(
            db.get_flow_replica_states("p", "alice", Some(&named))
                .unwrap(),
            vec![row("a", Some("x")), row("c", Some("z"))],
            "ordered by instance, each once, unknown names skipped"
        );
        assert_eq!(
            db.get_flow_replica_states("p", "alice", Some(&[])).unwrap(),
            vec![]
        );
        assert_eq!(
            db.get_flow_replica_states("p", "alice", None).unwrap(),
            vec![row("a", Some("x")), row("b", None), row("c", Some("z"))]
        );
    }
}
