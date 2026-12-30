//! The rows of a host: its tenants, its invites and the tenants' AI-run counts. The meaning
//! of the states and the join route is `hosting::tenants`; this layer keeps the text and
//! the rules the database can hold (one live tenant per identity, an invite spent once).

use super::{Ad4mDb, Ad4mDbResult};
use rusqlite::{params, Connection, OptionalExtension};

/// One row of `tenants`. Times are unix seconds.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TenantRow {
    pub id: String,
    pub did_scid: String,
    pub device_key_name: Option<String>,
    pub device_did: Option<String>,
    /// `pending`, `active`, `held`, `detached` or `deleted`.
    pub state: String,
    /// The JSON of the join route.
    pub joined_via: String,
    pub created_at: u64,
    pub activated_at: Option<u64>,
    pub detached_at: Option<u64>,
    pub pending_expires_at: Option<u64>,
    /// The DID the kept data of a rejoin is moving to (the new device key), from the join's
    /// key until the move has finished: a record with a move outstanding is never `active`,
    /// and the abandon of the record moves the data back first.
    pub moving_to: Option<String>,
}

/// What [`Ad4mDb::promote_tenant`] did.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Promotion {
    /// The invite (when one was given) is spent and the record is in its new state.
    Done,
    /// The invite was used, revoked, expired or unknown: nothing changed.
    InviteUnavailable,
    /// The record is not the attempt the caller read: nothing changed, the invite is not spent.
    RowChanged,
}

/// What [`Ad4mDb::insert_tenant`] did.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TenantInsert {
    Inserted,
    /// A record of this identity that is not deleted exists already.
    LiveExists,
}

/// One row of `host_invites`. Times are unix seconds.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct InviteRow {
    pub id: String,
    /// SHA-256 of the invite's secret; the secret is never stored.
    pub secret_hash: Vec<u8>,
    pub created_by: String,
    pub created_at: u64,
    pub expires_at: u64,
    pub used_by: Option<String>,
    pub revoked: bool,
    pub note: Option<String>,
}

pub(crate) fn create_hosting_tables(conn: &Connection) -> rusqlite::Result<()> {
    conn.execute_batch(
        "CREATE TABLE IF NOT EXISTS tenants (
            id TEXT PRIMARY KEY,
            did_scid TEXT NOT NULL,
            device_key_name TEXT,
            device_did TEXT,
            state TEXT NOT NULL CHECK (state IN ('pending','active','held','leaving_keep','leaving_delete','detached','deleted')),
            joined_via TEXT NOT NULL,
            created_at INTEGER NOT NULL,
            activated_at INTEGER,
            detached_at INTEGER,
            pending_expires_at INTEGER,
            moving_to TEXT
         );
         CREATE UNIQUE INDEX IF NOT EXISTS tenants_live_did
            ON tenants(did_scid) WHERE state <> 'deleted';
         CREATE TABLE IF NOT EXISTS host_invites (
            id TEXT PRIMARY KEY,
            secret_hash BLOB NOT NULL,
            created_by TEXT NOT NULL,
            created_at INTEGER NOT NULL,
            expires_at INTEGER NOT NULL,
            used_by TEXT,
            revoked INTEGER NOT NULL DEFAULT 0,
            note TEXT
         );
         CREATE TABLE IF NOT EXISTS tenant_ai_runs (
            tenant_id TEXT NOT NULL,
            day TEXT NOT NULL,
            runs INTEGER NOT NULL DEFAULT 0,
            PRIMARY KEY (tenant_id, day)
         );",
    )
}

const TENANT_COLUMNS: &str = "id, did_scid, device_key_name, device_did, state, joined_via, \
     created_at, activated_at, detached_at, pending_expires_at, moving_to";

fn tenant_of(row: &rusqlite::Row<'_>) -> rusqlite::Result<TenantRow> {
    Ok(TenantRow {
        id: row.get(0)?,
        did_scid: row.get(1)?,
        device_key_name: row.get(2)?,
        device_did: row.get(3)?,
        state: row.get(4)?,
        joined_via: row.get(5)?,
        created_at: row.get(6)?,
        activated_at: row.get(7)?,
        detached_at: row.get(8)?,
        pending_expires_at: row.get(9)?,
        moving_to: row.get(10)?,
    })
}

/// Spends invite `id` for `tenant_id`, once: `false` when it is used, revoked, expired at `now`
/// or unknown.
fn spend(conn: &Connection, id: &str, tenant_id: &str, now: u64) -> rusqlite::Result<bool> {
    Ok(conn.execute(
        "UPDATE host_invites SET used_by = ?2
         WHERE id = ?1 AND used_by IS NULL AND revoked = 0 AND expires_at > ?3",
        params![id, tenant_id, now],
    )? == 1)
}

/// Makes invite `id` usable again, when `tenant_id` spent it: an invite another admission spent
/// (a rejoin reuses the tenant's id) stays spent.
fn unspend(conn: &Connection, id: &str, tenant_id: &str) -> rusqlite::Result<bool> {
    Ok(conn.execute(
        "UPDATE host_invites SET used_by = NULL WHERE id = ?1 AND used_by = ?2",
        params![id, tenant_id],
    )? == 1)
}

/// Removes record `id` while it is `pending` (it never became a tenant). With `attempt` it must
/// also hold that attempt's device key and expiry, so a stale attempt removes no newer one.
fn delete_pending(
    conn: &Connection,
    id: &str,
    attempt: Option<&TenantRow>,
) -> rusqlite::Result<bool> {
    Ok(match attempt {
        None => conn.execute(
            "DELETE FROM tenants WHERE id = ?1 AND state = 'pending'",
            [id],
        )?,
        Some(attempt) => conn.execute(
            "DELETE FROM tenants WHERE id = ?1 AND state = 'pending'
                AND device_did IS ?2 AND pending_expires_at IS ?3",
            params![id, attempt.device_did, attempt.pending_expires_at],
        )?,
    } == 1)
}

/// The one statement behind the transitions: record `id` in a state of `from` gets the columns of
/// `to`. With `attempt` it must also hold that attempt's device key and expiry, and a record
/// never turns `active` while a move of kept data is outstanding.
fn update_tenant(
    conn: &Connection,
    id: &str,
    from: &[&str],
    attempt: Option<&TenantRow>,
    to: &TenantRow,
) -> rusqlite::Result<bool> {
    let mut args: Vec<Box<dyn rusqlite::ToSql>> = vec![
        Box::new(to.device_key_name.clone()),
        Box::new(to.device_did.clone()),
        Box::new(to.state.clone()),
        Box::new(to.joined_via.clone()),
        Box::new(to.activated_at),
        Box::new(to.detached_at),
        Box::new(to.pending_expires_at),
        Box::new(to.moving_to.clone()),
        Box::new(id.to_string()),
    ];
    let mut guard = String::new();
    for state in from {
        args.push(Box::new(state.to_string()));
        guard.push_str(if guard.is_empty() { "?" } else { ",?" });
    }
    let mut conditions = format!("id = ?9 AND state IN ({guard})");
    if let Some(attempt) = attempt {
        args.push(Box::new(attempt.device_did.clone()));
        conditions.push_str(&format!(" AND device_did IS ?{}", args.len()));
        args.push(Box::new(attempt.pending_expires_at));
        conditions.push_str(&format!(" AND pending_expires_at IS ?{}", args.len()));
    }
    if to.state == "active" {
        conditions.push_str(" AND moving_to IS NULL");
    }
    let changed = conn.execute(
        &format!(
            "UPDATE tenants SET device_key_name = ?1, device_did = ?2, state = ?3,
                joined_via = ?4, activated_at = ?5, detached_at = ?6, pending_expires_at = ?7,
                moving_to = ?8
             WHERE {conditions}"
        ),
        rusqlite::params_from_iter(args.iter().map(|a| a.as_ref())),
    )?;
    Ok(changed == 1)
}

/// [`Ad4mDb::insert_tenant`] on `conn`, which may be a transaction.
fn insert_tenant_on(conn: &Connection, tenant: &TenantRow) -> Ad4mDbResult<TenantInsert> {
    let live: Option<String> = conn
        .query_row(
            "SELECT id FROM tenants WHERE did_scid = ?1 AND state <> 'deleted'",
            [&tenant.did_scid],
            |row| row.get(0),
        )
        .optional()?;
    if live.is_some() {
        return Ok(TenantInsert::LiveExists);
    }
    conn.execute(
        &format!(
            "INSERT INTO tenants ({TENANT_COLUMNS}) VALUES (?1,?2,?3,?4,?5,?6,?7,?8,?9,?10,?11)"
        ),
        params![
            tenant.id,
            tenant.did_scid,
            tenant.device_key_name,
            tenant.device_did,
            tenant.state,
            tenant.joined_via,
            tenant.created_at,
            tenant.activated_at,
            tenant.detached_at,
            tenant.pending_expires_at,
            tenant.moving_to,
        ],
    )?;
    Ok(TenantInsert::Inserted)
}

const INVITE_COLUMNS: &str = "id, secret_hash, created_by, created_at, expires_at, used_by, \
     revoked, note";

fn invite_of(row: &rusqlite::Row<'_>) -> rusqlite::Result<InviteRow> {
    Ok(InviteRow {
        id: row.get(0)?,
        secret_hash: row.get(1)?,
        created_by: row.get(2)?,
        created_at: row.get(3)?,
        expires_at: row.get(4)?,
        used_by: row.get(5)?,
        revoked: row.get::<_, i64>(6)? != 0,
        note: row.get(7)?,
    })
}

impl Ad4mDb {
    /// Inserts `tenant`; [`TenantInsert::LiveExists`] when its identity has a record that is
    /// not deleted (the unique index).
    pub fn insert_tenant(&self, tenant: &TenantRow) -> Ad4mDbResult<TenantInsert> {
        insert_tenant_on(&self.conn, tenant)
    }

    /// [`insert_tenant`](Self::insert_tenant) and, with it in one transaction, spending invite
    /// `spend` (its id and the time) for the record, when given: a record that names an invite
    /// exists only with that invite spent, and an invite that cannot be spent writes no record
    /// ([`Promotion::InviteUnavailable`]); a live record of the identity is
    /// [`Promotion::RowChanged`].
    pub fn insert_tenant_spending(
        &self,
        tenant: &TenantRow,
        spend: Option<(&str, u64)>,
    ) -> Ad4mDbResult<Promotion> {
        let tx = super::begin_write(&self.conn)?;
        if insert_tenant_on(&tx, tenant)? == TenantInsert::LiveExists {
            return Ok(Promotion::RowChanged);
        }
        if let Some((invite_id, now)) = spend {
            if !self::spend(&tx, invite_id, &tenant.id, now)? {
                return Ok(Promotion::InviteUnavailable);
            }
        }
        tx.commit()?;
        Ok(Promotion::Done)
    }

    /// [`insert_tenant`](Self::insert_tenant) and, with it in one transaction, the login of the
    /// account `did` (`users`, as `add_user_prehashed` writes it): both rows are written or
    /// neither, so a stop between them leaves no record holding a slot for an account nobody
    /// can sign in to. `LiveExists` writes nothing. A login the table refuses (an email or a DID that
    /// has an account) is an error, and the record is rolled back; the other account stays.
    pub fn add_user_with_tenant(
        &self,
        tenant: &TenantRow,
        did: &str,
        email: &str,
        password_hash: &str,
    ) -> Ad4mDbResult<TenantInsert> {
        let tx = super::begin_write(&self.conn)?;
        let inserted = insert_tenant_on(&tx, tenant)?;
        if inserted == TenantInsert::Inserted {
            tx.execute(
                "INSERT INTO users (did, email, password_hash) VALUES (?1, ?2, ?3)",
                params![did, email, password_hash],
            )?;
            tx.commit()?;
        }
        Ok(inserted)
    }

    /// The tenant record `id`, in any state.
    pub fn tenant(&self, id: &str) -> Ad4mDbResult<Option<TenantRow>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {TENANT_COLUMNS} FROM tenants WHERE id = ?1"),
                [id],
                tenant_of,
            )
            .optional()?)
    }

    /// The record of `did_scid` that is not deleted.
    pub fn live_tenant_of(&self, did_scid: &str) -> Ad4mDbResult<Option<TenantRow>> {
        Ok(self
            .conn
            .query_row(
                &format!(
                    "SELECT {TENANT_COLUMNS} FROM tenants WHERE did_scid = ?1 AND state <> 'deleted'"
                ),
                [did_scid],
                tenant_of,
            )
            .optional()?)
    }

    /// The record that is not deleted and whose device key is `device_did`.
    pub fn live_tenant_of_device(&self, device_did: &str) -> Ad4mDbResult<Option<TenantRow>> {
        Ok(self
            .conn
            .query_row(
                &format!(
                    "SELECT {TENANT_COLUMNS} FROM tenants WHERE device_did = ?1 AND state <> 'deleted'"
                ),
                [device_did],
                tenant_of,
            )
            .optional()?)
    }

    /// Every record that is not deleted, oldest first.
    pub fn live_tenants(&self) -> Ad4mDbResult<Vec<TenantRow>> {
        let mut stmt = self.conn.prepare(&format!(
            "SELECT {TENANT_COLUMNS} FROM tenants WHERE state <> 'deleted' ORDER BY created_at, id"
        ))?;
        let rows = stmt.query_map([], tenant_of)?;
        Ok(rows.collect::<Result<_, _>>()?)
    }

    /// The `Pending` records whose time ran out by `now`.
    pub fn expired_pending_tenants(&self, now: u64) -> Ad4mDbResult<Vec<TenantRow>> {
        let mut stmt = self.conn.prepare(&format!(
            "SELECT {TENANT_COLUMNS} FROM tenants
             WHERE state = 'pending' AND pending_expires_at IS NOT NULL AND pending_expires_at <= ?1"
        ))?;
        let rows = stmt.query_map([now], tenant_of)?;
        Ok(rows.collect::<Result<_, _>>()?)
    }

    /// The number of `Active` and `Pending` records.
    pub fn count_serving_tenants(&self) -> Ad4mDbResult<u32> {
        Ok(self.conn.query_row(
            "SELECT COUNT(*) FROM tenants WHERE state IN ('active','pending')",
            [],
            |row| row.get(0),
        )?)
    }

    /// Moves record `id` to `to` when it is in one of the states `from`, writing the other
    /// columns as given, in one statement. `false` when the record is in no state of `from`.
    pub fn transition_tenant(&self, id: &str, from: &[&str], to: &TenantRow) -> Ad4mDbResult<bool> {
        Ok(update_tenant(&self.conn, id, from, None, to)?)
    }

    /// [`transition_tenant`](Self::transition_tenant) for the attempt `attempt` only: the record
    /// must still hold the device key and the expiry `attempt` has, so a retry that replaced the
    /// record since the caller read it is not moved.
    pub fn transition_tenant_if(
        &self,
        id: &str,
        from: &[&str],
        attempt: &TenantRow,
        to: &TenantRow,
    ) -> Ad4mDbResult<bool> {
        Ok(update_tenant(&self.conn, id, from, Some(attempt), to)?)
    }

    /// [`transition_tenant_if`](Self::transition_tenant_if) and, with it in one transaction,
    /// spending invite `spend` (its id and the time) for the record, when given: either both
    /// happen or neither. A record that cannot move leaves the invite unspent, and an invite that
    /// cannot be spent leaves the record as it was. A join writes the route that names the invite
    /// it reserves in the same step that spends it.
    pub fn promote_tenant(
        &self,
        id: &str,
        from: &[&str],
        attempt: &TenantRow,
        to: &TenantRow,
        spend: Option<(&str, u64)>,
    ) -> Ad4mDbResult<Promotion> {
        let tx = super::begin_write(&self.conn)?;
        if let Some((invite_id, now)) = spend {
            if !self::spend(&tx, invite_id, id, now)? {
                return Ok(Promotion::InviteUnavailable);
            }
        }
        if !update_tenant(&tx, id, from, Some(attempt), to)? {
            return Ok(Promotion::RowChanged);
        }
        tx.commit()?;
        Ok(Promotion::Done)
    }

    /// Removes a record that never became a tenant (a `Pending` one).
    pub fn remove_tenant_row(&self, id: &str) -> Ad4mDbResult<bool> {
        Ok(delete_pending(&self.conn, id, None)?)
    }

    /// Ends the `Pending` attempt `attempt`, in one transaction: the record is removed (`back` is
    /// `None`) or written as `back`, and the invite `release` the attempt reserved is made
    /// usable again (when the tenant spent it). `false`, with nothing changed and the invite
    /// still spent, when the record is no longer that attempt (not `pending`, or another device
    /// key or expiry: a newer rejoin of the same tenant).
    pub fn abandon_tenant(
        &self,
        attempt: &TenantRow,
        back: Option<&TenantRow>,
        release: Option<&str>,
    ) -> Ad4mDbResult<bool> {
        let id = attempt.id.as_str();
        let tx = super::begin_write(&self.conn)?;
        let changed = match back {
            Some(back) => update_tenant(&tx, id, &["pending"], Some(attempt), back)?,
            None => delete_pending(&tx, id, Some(attempt))?,
        };
        if !changed {
            return Ok(false);
        }
        if let Some(invite_id) = release {
            unspend(&tx, invite_id, id)?;
        }
        tx.commit()?;
        Ok(true)
    }

    /// Turns record `id`, whose deletion started (`leaving_delete`), into its tombstone:
    /// `deleted`, with no identity, key or route. `false` for a record in any other state.
    /// `did_scid` becomes the hash the caller gives, so the record names no person.
    pub fn tombstone_tenant(&self, id: &str, did_hash: &str, now: u64) -> Ad4mDbResult<bool> {
        Ok(self.conn.execute(
            "UPDATE tenants SET state = 'deleted', did_scid = ?2, device_key_name = NULL,
                device_did = NULL, joined_via = '{}', detached_at = ?3, pending_expires_at = NULL
             WHERE id = ?1 AND state = 'leaving_delete'",
            params![id, did_hash, now],
        )? == 1)
    }

    /// Stores a new invite.
    pub fn insert_invite(&self, invite: &InviteRow) -> Ad4mDbResult<()> {
        self.conn.execute(
            &format!(
                "INSERT INTO host_invites ({INVITE_COLUMNS}) VALUES (?1,?2,?3,?4,?5,?6,?7,?8)"
            ),
            params![
                invite.id,
                invite.secret_hash,
                invite.created_by,
                invite.created_at,
                invite.expires_at,
                invite.used_by,
                invite.revoked as i64,
                invite.note,
            ],
        )?;
        Ok(())
    }

    pub fn invite(&self, id: &str) -> Ad4mDbResult<Option<InviteRow>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {INVITE_COLUMNS} FROM host_invites WHERE id = ?1"),
                [id],
                invite_of,
            )
            .optional()?)
    }

    /// The invite whose secret hashes to `hash`.
    pub fn invite_by_hash(&self, hash: &[u8]) -> Ad4mDbResult<Option<InviteRow>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {INVITE_COLUMNS} FROM host_invites WHERE secret_hash = ?1"),
                [hash],
                invite_of,
            )
            .optional()?)
    }

    pub fn invites(&self) -> Ad4mDbResult<Vec<InviteRow>> {
        let mut stmt = self.conn.prepare(&format!(
            "SELECT {INVITE_COLUMNS} FROM host_invites ORDER BY created_at, id"
        ))?;
        let rows = stmt.query_map([], invite_of)?;
        Ok(rows.collect::<Result<_, _>>()?)
    }

    /// The invites that are not used, not revoked and not expired at `now`.
    pub fn count_open_invites(&self, now: u64) -> Ad4mDbResult<u32> {
        Ok(self.conn.query_row(
            "SELECT COUNT(*) FROM host_invites
             WHERE used_by IS NULL AND revoked = 0 AND expires_at > ?1",
            [now],
            |row| row.get(0),
        )?)
    }

    /// Spends invite `id` for `tenant_id`, once: `false` when it is used, revoked, expired
    /// at `now` or unknown.
    pub fn spend_invite(&self, id: &str, tenant_id: &str, now: u64) -> Ad4mDbResult<bool> {
        Ok(spend(&self.conn, id, tenant_id, now)?)
    }

    /// Makes invite `id` usable again, when `tenant_id` spent it. `false` when it did not: an
    /// invite another admission spent (a rejoin reuses the tenant's id) stays spent.
    pub fn unspend_invite(&self, id: &str, tenant_id: &str) -> Ad4mDbResult<bool> {
        Ok(unspend(&self.conn, id, tenant_id)?)
    }

    /// Revokes an invite that nobody used. `false` for an unknown or used one.
    pub fn revoke_invite(&self, id: &str) -> Ad4mDbResult<bool> {
        Ok(self.conn.execute(
            "UPDATE host_invites SET revoked = 1 WHERE id = ?1 AND used_by IS NULL",
            [id],
        )? == 1)
    }

    /// Counts one AI run of `tenant_id` on `day` (`YYYY-MM-DD`, UTC).
    pub fn count_ai_run(&self, tenant_id: &str, day: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT INTO tenant_ai_runs (tenant_id, day, runs) VALUES (?1, ?2, 1)
             ON CONFLICT(tenant_id, day) DO UPDATE SET runs = runs + 1",
            params![tenant_id, day],
        )?;
        Ok(())
    }

    /// The AI runs of `tenant_id` on `day`.
    pub fn ai_runs(&self, tenant_id: &str, day: &str) -> Ad4mDbResult<u64> {
        Ok(self
            .conn
            .query_row(
                "SELECT runs FROM tenant_ai_runs WHERE tenant_id = ?1 AND day = ?2",
                params![tenant_id, day],
                |row| row.get(0),
            )
            .optional()?
            .unwrap_or(0))
    }

    /// The bytes of perspective `uuid`'s link rows: the byte lengths of source, predicate, target,
    /// author and proof (signature and key) (AR-05 4.6, `storage.usedBytes`).
    pub fn link_bytes(&self, uuid: &str) -> Ad4mDbResult<u64> {
        Ok(self.conn.query_row(
            "SELECT COALESCE(SUM(LENGTH(CAST(source AS BLOB)) + LENGTH(CAST(predicate AS BLOB))
                 + LENGTH(CAST(target AS BLOB)) + LENGTH(CAST(author AS BLOB))
                 + LENGTH(CAST(signature AS BLOB)) + LENGTH(CAST(key AS BLOB))), 0)
                 FROM link WHERE perspective = ?1",
            [uuid],
            |row| row.get::<_, i64>(0),
        )? as u64)
    }

    /// The credits charged to `agent_did` so far: the sum of its `compute_log` costs.
    pub fn compute_charged(&self, agent_did: &str) -> Ad4mDbResult<f64> {
        Ok(self.conn.query_row(
            "SELECT COALESCE(SUM(cost), 0.0) FROM compute_log WHERE agent_did = ?1",
            [agent_did],
            |row| row.get(0),
        )?)
    }

    /// Tests: removes the setting `key`.
    #[cfg(test)]
    pub(crate) fn clear_setting_for_test(&self, key: &str) -> Ad4mDbResult<()> {
        self.conn
            .execute("DELETE FROM settings WHERE key = ?1", [key])?;
        Ok(())
    }

    /// Deletes the `users` row of the agent `did` (a tenant's account, at its delete).
    pub fn delete_user(&self, did: &str) -> Ad4mDbResult<bool> {
        Ok(self
            .conn
            .execute("DELETE FROM users WHERE did = ?1", [did])?
            == 1)
    }

    /// Deletes what the agent `did` owns outside perspectives: its tasks, its notifications and
    /// its AI sessions with their transcripts. A leaving tenant's data goes with it. Billing rows
    /// (`compute_log`, `payment_requests`) stay under the device DID: the host's accounts and a
    /// pending Unyt settlement need it, and it names no person once the `users` row is gone.
    /// Answers how many rows went.
    pub fn delete_agent_rows(&self, did: &str) -> Ad4mDbResult<usize> {
        let tx = super::begin_write(&self.conn)?;
        let mut gone = tx.execute(
            "DELETE FROM ai_messages WHERE session_id IN
                 (SELECT id FROM ai_sessions WHERE owner_did = ?1)",
            [did],
        )?;
        for (table, column) in [
            ("ai_sessions", "owner_did"),
            ("tasks", "agent_did"),
            ("notifications", "owner_did"),
        ] {
            gone += tx.execute(&format!("DELETE FROM {table} WHERE {column} = ?1"), [did])?;
        }
        tx.commit()?;
        Ok(gone)
    }

    /// Drops the identity the local agent `agent_did` speaks for: its device key is gone.
    pub fn unbind_agent_identity(&self, agent_did: &str) -> Ad4mDbResult<bool> {
        Ok(self.conn.execute(
            "DELETE FROM identity_agents WHERE agent_did = ?1",
            [agent_did],
        )? == 1)
    }

    /// Empties the tenants, invites and AI-run tables, for tests on the shared database.
    #[cfg(test)]
    pub fn clear_hosting_for_test(&self) -> Ad4mDbResult<()> {
        self.conn.execute_batch(
            "DELETE FROM tenants; DELETE FROM host_invites; DELETE FROM tenant_ai_runs;",
        )?;
        Ok(())
    }

    /// Tests: runs `sql`, to make a later statement fail (a trigger that aborts it) or to read
    /// what the API does not show.
    #[cfg(test)]
    pub(crate) fn exec_for_test(&self, sql: &str) -> Ad4mDbResult<()> {
        self.conn.execute_batch(sql)?;
        Ok(())
    }

    /// Tests: empties the link rows and the compute log, which the usage meter reads.
    #[cfg(test)]
    pub fn clear_usage_for_test(&self) -> Ad4mDbResult<()> {
        self.conn
            .execute_batch("DELETE FROM link; DELETE FROM compute_log;")?;
        Ok(())
    }

    /// Deletes every AI-run row of `tenant_id`.
    pub fn delete_ai_runs(&self, tenant_id: &str) -> Ad4mDbResult<usize> {
        Ok(self.conn.execute(
            "DELETE FROM tenant_ai_runs WHERE tenant_id = ?1",
            [tenant_id],
        )?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(id: &str, did: &str, state: &str) -> TenantRow {
        TenantRow {
            id: id.into(),
            did_scid: did.into(),
            device_key_name: Some(format!("user:{id}")),
            device_did: Some("did:key:z".into()),
            state: state.into(),
            joined_via: "\"anyone\"".into(),
            created_at: 10,
            activated_at: None,
            detached_at: None,
            pending_expires_at: Some(610),
            moving_to: None,
        }
    }

    /// The key-log cache writes the executor's database file through connections of its own
    /// while joins write it through `Ad4mDb`'s: a read-then-write transaction of `Ad4mDb` that
    /// begins deferred fails at once with `database is locked` (no wait for the busy timeout)
    /// when the other connection is about to commit, so a join under load failed.
    #[test]
    fn tenant_writes_wait_for_a_writer_on_another_connection() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let db = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        let other = Connection::open(&path).unwrap();
        other
            .execute_batch("CREATE TABLE IF NOT EXISTS chain_scratch (n INTEGER)")
            .unwrap();
        let stop = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let writer = {
            let stop = stop.clone();
            std::thread::spawn(move || {
                let mut other = other;
                while !stop.load(std::sync::atomic::Ordering::Relaxed) {
                    let tx = other
                        .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)
                        .unwrap();
                    tx.execute("INSERT INTO chain_scratch VALUES (1)", [])
                        .unwrap();
                    tx.commit().unwrap();
                    // The other connection must not hold the write lock back to back: SQLite's busy
                    // handler sleeps between tries, so a writer that re-takes the lock at once can
                    // starve the waiting one on a loaded machine. A real writer works between
                    // its transactions. The product side still has to wait for it: that is what is tested.
                    std::thread::sleep(std::time::Duration::from_micros(200));
                }
            })
        };
        let mut failures = Vec::new();
        for i in 0..400 {
            let tenant = row(
                &format!("t{i}"),
                &format!("did:scid:coasys:1:Qm{i}"),
                "pending",
            );
            if let Err(e) = db.insert_tenant_spending(&tenant, None) {
                failures.push(e.to_string());
            }
        }
        stop.store(true, std::sync::atomic::Ordering::Relaxed);
        writer.join().unwrap();
        assert!(
            failures.is_empty(),
            "{} of 400 inserts failed: {:?}",
            failures.len(),
            failures.first()
        );
    }

    thread_local! {
        /// How [`signal_then_wait`] reports that this thread's connection found the lock
        /// taken, and how long it waits. SQLite takes a plain `fn`, so it cannot capture them.
        static BLOCKED: std::cell::RefCell<Option<(std::sync::mpsc::Sender<()>, std::time::Duration)>> =
            const { std::cell::RefCell::new(None) };
        static BLOCKED_SINCE: std::cell::Cell<Option<std::time::Instant>> =
            const { std::cell::Cell::new(None) };
    }

    /// A busy handler that says the lock was hit, then waits as long as the busy timeout it
    /// replaces.
    fn signal_then_wait(tries: i32) -> bool {
        if tries == 0 {
            BLOCKED_SINCE.set(Some(std::time::Instant::now()));
        }
        let timeout = BLOCKED.with_borrow(|blocked| {
            blocked.as_ref().map(|(signal, timeout)| {
                let _ = signal.send(());
                *timeout
            })
        });
        std::thread::sleep(std::time::Duration::from_millis(1));
        matches!((timeout, BLOCKED_SINCE.get()), (Some(t), Some(since)) if since.elapsed() < t)
    }

    /// The stress test above can pass with every insert falling between two transactions of
    /// the writer. Here the writer holds its lock until the insert has run into it, so the
    /// insert succeeds only if it waits.
    #[test]
    fn tenant_insert_blocked_by_another_writer_waits_for_its_commit() {
        let bound = std::time::Duration::from_secs(10);
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let db = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        let mut other = Connection::open(&path).unwrap();
        other
            .execute_batch("CREATE TABLE chain_scratch (n INTEGER)")
            .unwrap();
        let timeout_ms: u64 = db
            .conn
            .query_row("PRAGMA busy_timeout", [], |r| r.get(0))
            .unwrap();

        let (holding_tx, holding_rx) = std::sync::mpsc::channel();
        let (blocked_tx, blocked_rx) = std::sync::mpsc::channel();
        let holder = std::thread::spawn(move || {
            let tx = other
                .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)
                .unwrap();
            tx.execute("INSERT INTO chain_scratch VALUES (1)", [])
                .unwrap();
            holding_tx.send(()).unwrap();
            // Without the signal, dropping `tx` rolls back and frees the lock.
            let blocked = blocked_rx.recv_timeout(bound).is_ok();
            if blocked {
                tx.commit().unwrap();
            }
            blocked
        });
        holding_rx.recv_timeout(bound).unwrap();

        BLOCKED.set(Some((
            blocked_tx,
            std::time::Duration::from_millis(timeout_ms),
        )));
        db.conn.busy_handler(Some(signal_then_wait)).unwrap();
        let tenant = row("t1", "did:scid:coasys:1:Qm1", "pending");
        let inserted = db.insert_tenant_spending(&tenant, None);
        // Drops the sender: a holder that got no signal stops waiting now.
        BLOCKED.set(None);
        let blocked = holder.join().unwrap();

        assert!(
            matches!(inserted, Ok(Promotion::Done)),
            "the insert did not wait for the other writer: {:?}",
            inserted.map_err(|e| e.to_string())
        );
        assert!(blocked, "the insert never found the database locked");
        let rows: i64 = Connection::open(&path)
            .unwrap()
            .query_row("SELECT COUNT(*) FROM tenants WHERE id = 't1'", [], |r| {
                r.get(0)
            })
            .unwrap();
        assert_eq!(rows, 1);
    }

    #[test]
    fn delete_agent_rows_removes_only_that_agents_tasks_sessions_and_notifications() {
        let db = Ad4mDb::new(":memory:").unwrap();
        for (owner, tag) in [("did:key:gone", "a"), ("did:key:stays", "b")] {
            db.conn
                .execute_batch(&format!(
                    "INSERT INTO ai_sessions (id, owner_did, created_at, updated_at)
                         VALUES ('s-{tag}', '{owner}', 't', 't');
                     INSERT INTO ai_messages (id, session_id, seq, role, content, created_at)
                         VALUES ('m-{tag}', 's-{tag}', 1, 'user', '{{}}', 't');
                     INSERT INTO tasks (id, name, model_id, system_prompt, prompt_examples,
                                        created_at, updated_at, agent_did)
                         VALUES ('k-{tag}', 'n', 'm', 'p', '[]', 't', 't', '{owner}');
                     INSERT INTO notifications (id, granted, description, appName, appUrl,
                                        trigger, perspective_ids, webhookUrl, webhookAuth, owner_did)
                         VALUES ('n-{tag}', 1, 'd', 'a', 'u', 't', '[]', 'w', 'x', '{owner}');"
                ))
                .unwrap();
        }
        db.conn
            .execute_batch(
                "INSERT INTO compute_log (agent_did, operation, cost, credits_after)
                     VALUES ('did:key:gone', 'ai', 1.5, 8.5);
                 INSERT INTO payment_requests (agent_did, amount_hot, proposal_action_hash)
                     VALUES ('did:key:gone', '2', 'hosting-intent:x');",
            )
            .unwrap();
        assert_eq!(db.delete_agent_rows("did:key:gone").unwrap(), 4);
        // The billing rows stay under the device DID, which names no person once its `users`
        // row is gone: Unyt settlement matches a pending request by that DID and amount.
        assert_eq!(db.compute_charged("did:key:gone").unwrap(), 1.5);
        let requests: i64 = db
            .conn
            .query_row(
                "SELECT COUNT(*) FROM payment_requests WHERE agent_did = 'did:key:gone'",
                [],
                |r| r.get(0),
            )
            .unwrap();
        assert_eq!(requests, 1);
        let ids = |table: &str| -> Vec<String> {
            let mut stmt = db
                .conn
                .prepare(&format!("SELECT id FROM {table} ORDER BY id"))
                .unwrap();
            stmt.query_map([], |r| r.get(0))
                .unwrap()
                .map(Result::unwrap)
                .collect()
        };
        for (table, kept) in [
            ("ai_sessions", "s-b"),
            ("ai_messages", "m-b"),
            ("tasks", "k-b"),
            ("notifications", "n-b"),
        ] {
            assert_eq!(
                ids(table),
                vec![kept],
                "{table}: only the other agent's row stays"
            );
        }
    }

    #[test]
    fn link_bytes_counts_bytes_not_characters() {
        let db = Ad4mDb::new(":memory:").unwrap();
        // "é" is one character and two bytes; six columns of it are 12 bytes.
        db.conn
            .execute(
                "INSERT INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status)
                 VALUES ('p', 'é', 'é', 'é', 'é', 't', 'é', 'é', 's')",
                [],
            )
            .unwrap();
        assert_eq!(db.link_bytes("p").unwrap(), 12);
    }

    #[test]
    fn one_live_record_per_identity() {
        let db = Ad4mDb::new(":memory:").unwrap();
        assert_eq!(
            db.insert_tenant(&row("t-1", "did:scid:coasys:1:a", "active"))
                .unwrap(),
            TenantInsert::Inserted
        );
        assert_eq!(
            db.insert_tenant(&row("t-2", "did:scid:coasys:1:a", "pending"))
                .unwrap(),
            TenantInsert::LiveExists
        );
        assert!(
            !db.tombstone_tenant("t-1", "hash", 20).unwrap(),
            "only a record whose deletion started becomes a tombstone"
        );
        let gone = row("t-1", "did:scid:coasys:1:a", "leaving_delete");
        assert!(db.transition_tenant("t-1", &["active"], &gone).unwrap());
        assert!(db.tombstone_tenant("t-1", "hash", 20).unwrap());
        assert_eq!(
            db.insert_tenant(&row("t-2", "did:scid:coasys:1:a", "pending"))
                .unwrap(),
            TenantInsert::Inserted,
            "a deleted record frees the identity"
        );
    }

    #[test]
    fn transitions_need_the_from_state() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.insert_tenant(&row("t-1", "did:scid:coasys:1:a", "pending"))
            .unwrap();
        let mut next = row("t-1", "did:scid:coasys:1:a", "active");
        next.activated_at = Some(30);
        assert!(!db.transition_tenant("t-1", &["held"], &next).unwrap());
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "pending");
        assert!(db.transition_tenant("t-1", &["pending"], &next).unwrap());
        assert_eq!(db.tenant("t-1").unwrap().unwrap().activated_at, Some(30));
    }

    fn invite_row(id: &str) -> InviteRow {
        InviteRow {
            id: id.into(),
            secret_hash: vec![1; 32],
            created_by: "op".into(),
            created_at: 1,
            expires_at: 100,
            used_by: None,
            revoked: false,
            note: None,
        }
    }

    fn active_of(held: &TenantRow) -> TenantRow {
        TenantRow {
            state: "active".into(),
            activated_at: Some(30),
            pending_expires_at: None,
            ..held.clone()
        }
    }

    #[test]
    fn promoting_a_record_spends_its_invite_in_the_same_step() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let held = row("t-1", "did:scid:coasys:1:a", "held");
        db.insert_tenant(&held).unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        assert_eq!(
            db.promote_tenant("t-1", &["held"], &held, &active_of(&held), Some(("i1", 50)))
                .unwrap(),
            Promotion::Done
        );
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "active");
        assert_eq!(
            db.invite("i1").unwrap().unwrap().used_by.as_deref(),
            Some("t-1")
        );
    }

    #[test]
    fn a_promotion_that_loses_the_record_leaves_the_invite_unspent() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let held = row("t-1", "did:scid:coasys:1:a", "held");
        db.insert_tenant(&held).unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        // A retry replaced the attempt this promotion was decided on.
        let mut retried = held.clone();
        retried.device_did = Some("did:key:other".into());
        assert!(db.transition_tenant("t-1", &["held"], &retried).unwrap());
        assert_eq!(
            db.promote_tenant("t-1", &["held"], &held, &active_of(&held), Some(("i1", 50)))
                .unwrap(),
            Promotion::RowChanged
        );
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "held");
        assert_eq!(db.invite("i1").unwrap().unwrap().used_by, None);
    }

    #[test]
    fn a_promotion_whose_invite_is_gone_leaves_the_record_as_it_was() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let held = row("t-1", "did:scid:coasys:1:a", "held");
        db.insert_tenant(&held).unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        assert!(db.spend_invite("i1", "t-other", 50).unwrap());
        assert_eq!(
            db.promote_tenant("t-1", &["held"], &held, &active_of(&held), Some(("i1", 60)))
                .unwrap(),
            Promotion::InviteUnavailable
        );
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "held");
    }

    #[test]
    fn an_insert_with_a_spent_invite_writes_no_record_and_one_with_an_open_invite_both() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        let first = row("t-1", "did:scid:coasys:1:a", "pending");
        assert_eq!(
            db.insert_tenant_spending(&first, Some(("i1", 50))).unwrap(),
            Promotion::Done
        );
        assert_eq!(
            db.invite("i1").unwrap().unwrap().used_by.as_deref(),
            Some("t-1")
        );
        // The invite is spent: the next record is not written, not even for a moment.
        let second = row("t-2", "did:scid:coasys:1:b", "pending");
        assert_eq!(
            db.insert_tenant_spending(&second, Some(("i1", 60)))
                .unwrap(),
            Promotion::InviteUnavailable
        );
        assert!(db.tenant("t-2").unwrap().is_none());
        // A live record of the identity: nothing is spent.
        db.insert_invite(&invite_row("i2")).unwrap();
        let again = row("t-3", "did:scid:coasys:1:a", "pending");
        assert_eq!(
            db.insert_tenant_spending(&again, Some(("i2", 70))).unwrap(),
            Promotion::RowChanged
        );
        assert_eq!(db.invite("i2").unwrap().unwrap().used_by, None);
    }

    #[test]
    fn a_promotion_whose_write_fails_takes_the_spent_invite_back() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let held = row("t-1", "did:scid:coasys:1:a", "held");
        db.insert_tenant(&held).unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        db.exec_for_test(
            "CREATE TRIGGER no_active BEFORE UPDATE ON tenants WHEN NEW.state = 'active'
             BEGIN SELECT RAISE(ABORT, 'disk full'); END;",
        )
        .unwrap();
        assert!(db
            .promote_tenant("t-1", &["held"], &held, &active_of(&held), Some(("i1", 50)))
            .is_err());
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "held");
        assert_eq!(
            db.invite("i1").unwrap().unwrap().used_by,
            None,
            "the invite is spent only with the promotion"
        );
    }

    #[test]
    fn a_record_with_a_move_outstanding_does_not_turn_active() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let mut pending = row("t-1", "did:scid:coasys:1:a", "pending");
        pending.moving_to = Some("did:key:new".into());
        db.insert_tenant(&pending).unwrap();
        let active = active_of(&TenantRow {
            moving_to: None,
            ..pending.clone()
        });
        assert!(!db.transition_tenant("t-1", &["pending"], &active).unwrap());
        assert_eq!(
            db.promote_tenant("t-1", &["pending"], &pending, &active, None)
                .unwrap(),
            Promotion::RowChanged
        );
        assert_eq!(db.tenant("t-1").unwrap().unwrap().state, "pending");
        // The move ends: the marker clears, and the record may turn active.
        let moved = TenantRow {
            moving_to: None,
            ..pending.clone()
        };
        assert!(db
            .transition_tenant_if("t-1", &["pending"], &pending, &moved)
            .unwrap());
        assert!(db.transition_tenant("t-1", &["pending"], &active).unwrap());
    }

    #[test]
    fn an_invite_is_spent_once_and_comes_back() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.insert_invite(&InviteRow {
            id: "i1".into(),
            secret_hash: vec![1; 32],
            created_by: "op".into(),
            created_at: 1,
            expires_at: 100,
            used_by: None,
            revoked: false,
            note: None,
        })
        .unwrap();
        assert!(db.spend_invite("i1", "t-1", 50).unwrap());
        assert!(!db.spend_invite("i1", "t-2", 50).unwrap());
        assert!(
            !db.unspend_invite("i1", "t-2").unwrap(),
            "only the tenant that spent an invite gives it back"
        );
        assert!(db.unspend_invite("i1", "t-1").unwrap());
        assert!(!db.spend_invite("i1", "t-2", 100).unwrap(), "expired");
        assert!(db.spend_invite("i1", "t-2", 99).unwrap());
        assert!(
            !db.revoke_invite("i1").unwrap(),
            "a used invite is not revoked"
        );
    }

    #[test]
    fn abandoning_an_attempt_gives_its_invite_back_only_with_the_row_change() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        let pending = row("t-1", "did:scid:a", "pending");
        db.insert_tenant(&pending).unwrap();
        assert!(db.spend_invite("i1", "t-1", 5).unwrap());

        // The record is no longer the pending attempt: nothing changes, the invite stays spent.
        let active = TenantRow {
            state: "active".into(),
            pending_expires_at: None,
            ..pending.clone()
        };
        assert!(db.transition_tenant("t-1", &["pending"], &active).unwrap());
        assert!(!db.abandon_tenant(&pending, None, Some("i1")).unwrap());
        assert!(db.tenant("t-1").unwrap().is_some());
        assert_eq!(
            db.invite("i1").unwrap().unwrap().used_by.as_deref(),
            Some("t-1")
        );

        // The pending attempt: the record goes and the invite comes back in the same write.
        let again = row("t-2", "did:scid:b", "pending");
        db.insert_tenant(&again).unwrap();
        db.insert_invite(&invite_row("i2")).unwrap();
        assert!(db.spend_invite("i2", "t-2", 5).unwrap());
        assert!(db.abandon_tenant(&again, None, Some("i2")).unwrap());
        assert!(db.tenant("t-2").unwrap().is_none());
        assert_eq!(db.invite("i2").unwrap().unwrap().used_by, None);
    }

    #[test]
    fn a_stale_attempt_abandons_no_newer_attempt_of_the_same_tenant() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.insert_invite(&invite_row("i1")).unwrap();
        let old = TenantRow {
            device_did: Some("did:key:old-attempt".into()),
            pending_expires_at: Some(10),
            ..row("t-1", "did:scid:a", "pending")
        };
        let newer = TenantRow {
            device_did: Some("did:key:new-attempt".into()),
            pending_expires_at: Some(20),
            ..old.clone()
        };
        db.insert_tenant(&newer).unwrap();
        assert!(db.spend_invite("i1", "t-1", 5).unwrap());
        let detached = TenantRow {
            state: "detached".into(),
            pending_expires_at: None,
            ..old.clone()
        };

        // Neither the delete nor the write back of the old attempt touches the newer one.
        assert!(!db.abandon_tenant(&old, None, Some("i1")).unwrap());
        assert!(!db
            .abandon_tenant(&old, Some(&detached), Some("i1"))
            .unwrap());
        assert_eq!(
            db.tenant("t-1").unwrap().unwrap().device_did,
            newer.device_did
        );
        assert_eq!(
            db.invite("i1").unwrap().unwrap().used_by.as_deref(),
            Some("t-1")
        );

        assert!(db.abandon_tenant(&newer, None, Some("i1")).unwrap());
        assert!(db.tenant("t-1").unwrap().is_none());
    }

    #[test]
    fn a_user_and_its_tenant_record_are_written_together_or_not_at_all() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let tenant = row("t-1", "did:scid:a", "pending");
        assert_eq!(
            db.add_user_with_tenant(&tenant, "did:key:u1", "a@x", "h")
                .unwrap(),
            TenantInsert::Inserted
        );
        assert!(db.tenant("t-1").unwrap().is_some());
        let users = |db: &Ad4mDb| -> u64 {
            db.conn
                .query_row("SELECT COUNT(*) FROM users", [], |r| r.get(0))
                .unwrap()
        };
        assert_eq!(users(&db), 1);

        // A live record of the identity: neither row is written.
        let second = row("t-2", "did:scid:a", "pending");
        assert_eq!(
            db.add_user_with_tenant(&second, "did:key:u2", "b@x", "h")
                .unwrap(),
            TenantInsert::LiveExists
        );
        assert_eq!(users(&db), 1);

        // A login that cannot be written rolls the record back.
        db.conn
            .execute_batch(
                "CREATE TRIGGER no_logins BEFORE INSERT ON users
                 BEGIN SELECT RAISE(ABORT, 'no login'); END;",
            )
            .unwrap();
        let third = row("t-3", "did:scid:c", "pending");
        assert!(db
            .add_user_with_tenant(&third, "did:key:u3", "c@x", "h")
            .is_err());
        assert!(db.tenant("t-3").unwrap().is_none());
        assert_eq!(users(&db), 1);
    }

    #[test]
    fn a_login_that_writes_no_row_rolls_the_tenant_back_and_keeps_the_other_account() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.add_user_with_tenant(
            &row("t-1", "did:scid:a", "pending"),
            "did:key:u1",
            "a@x",
            "h",
        )
        .unwrap();
        // The same email for another person: the login is refused, so the tenant is too.
        assert!(db
            .add_user_with_tenant(
                &row("t-2", "did:scid:b", "pending"),
                "did:key:u2",
                "a@x",
                "h",
            )
            .is_err());
        assert!(db.tenant("t-2").unwrap().is_none());
        let logins: Vec<String> = db
            .conn
            .prepare("SELECT did FROM users")
            .unwrap()
            .query_map([], |r| r.get(0))
            .unwrap()
            .collect::<Result<_, _>>()
            .unwrap();
        assert_eq!(logins, ["did:key:u1"]);
        assert!(db.tenant("t-1").unwrap().is_some());
    }

    #[test]
    fn ai_runs_count_per_day() {
        let db = Ad4mDb::new(":memory:").unwrap();
        for _ in 0..3 {
            db.count_ai_run("t-1", "2026-11-20").unwrap();
        }
        assert_eq!(db.ai_runs("t-1", "2026-11-20").unwrap(), 3);
        assert_eq!(db.ai_runs("t-1", "2026-11-21").unwrap(), 0);
        db.delete_ai_runs("t-1").unwrap();
        assert_eq!(db.ai_runs("t-1", "2026-11-20").unwrap(), 0);
    }
}
