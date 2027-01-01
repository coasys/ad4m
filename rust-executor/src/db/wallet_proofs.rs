//! The `hot_wallet_claims` table: a tenant's open request to bind a HoloFuel wallet address.
//!
//! An address is bound to an account (`users.hot_wallet_address`) once its holder proves it:
//! a payment from that address carries the claim's `code` in its note. Until then the claim
//! is only a row here, and nothing reads this table to credit anybody. A claim lives for
//! [`CLAIM_LIFETIME_SECS`]; asking again for the same account replaces it.

use rusqlite::{params, Connection, OptionalExtension};

use super::{begin_write, Ad4mDb, Ad4mDbResult};
use anyhow::anyhow;

/// How long a claim waits for its payment.
pub const CLAIM_LIFETIME_SECS: i64 = 7 * 24 * 60 * 60;

/// An open claim: the address, and the code its payment must carry in its note.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HotWalletClaim {
    pub address: String,
    pub code: String,
}

pub(super) fn create_table(conn: &Connection) -> rusqlite::Result<()> {
    conn.execute_batch(
        "CREATE TABLE IF NOT EXISTS hot_wallet_claims (
            did TEXT PRIMARY KEY,
            address TEXT NOT NULL,
            code TEXT NOT NULL,
            expires_at INTEGER NOT NULL
        );
        CREATE INDEX IF NOT EXISTS idx_hot_wallet_claims_address ON hot_wallet_claims(address);",
    )
}

fn now_secs() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs() as i64)
        .unwrap_or(0)
}

/// The account that owns `address`, trimmed as the payment lookup compares it.
fn holder_of(conn: &Connection, address: &str) -> rusqlite::Result<Option<String>> {
    conn.query_row(
        "SELECT did FROM users WHERE trim(hot_wallet_address) = ?1",
        [address],
        |row| row.get(0),
    )
    .optional()
}

impl Ad4mDb {
    /// Opens a claim of `address` for `did`, replacing the account's earlier claim. Refused
    /// when another account owns the address already.
    pub fn start_hot_wallet_claim(&self, did: &str, address: &str) -> Ad4mDbResult<HotWalletClaim> {
        let address = address.trim();
        let tx = begin_write(&self.conn)?;
        if holder_of(&tx, address)?.is_some_and(|holder| holder != did) {
            return Err(anyhow!(
                "Wallet address {} is already associated with another user",
                address
            ));
        }
        let code = format!("ad4m-wallet-{}", uuid::Uuid::new_v4().simple());
        tx.execute(
            "INSERT INTO hot_wallet_claims (did, address, code, expires_at) VALUES (?1, ?2, ?3, ?4)
             ON CONFLICT(did) DO UPDATE SET address = ?2, code = ?3, expires_at = ?4",
            params![did, address, code, now_secs() + CLAIM_LIFETIME_SECS],
        )?;
        tx.commit()?;
        Ok(HotWalletClaim {
            address: address.to_string(),
            code,
        })
    }

    /// The account's open claim, when it has not expired.
    pub fn get_hot_wallet_claim(&self, did: &str) -> Ad4mDbResult<Option<HotWalletClaim>> {
        Ok(self
            .conn
            .query_row(
                "SELECT address, code FROM hot_wallet_claims WHERE did = ?1 AND expires_at > ?2",
                params![did, now_secs()],
                |row| {
                    Ok(HotWalletClaim {
                        address: row.get(0)?,
                        code: row.get(1)?,
                    })
                },
            )
            .optional()?)
    }

    pub fn clear_hot_wallet_claim(&self, did: &str) -> Ad4mDbResult<()> {
        self.conn
            .execute("DELETE FROM hot_wallet_claims WHERE did = ?1", [did])?;
        Ok(())
    }

    /// A payment from `address` arrived with `note`: when the note carries the code of an
    /// open claim of that address, the claimant now owns the address and its DID is
    /// returned. Every claim of the address closes. An address another account owns stays
    /// with it.
    pub fn prove_hot_wallet(&self, address: &str, note: &str) -> Ad4mDbResult<Option<String>> {
        let address = address.trim();
        let tx = begin_write(&self.conn)?;
        let claims: Vec<(String, String)> = tx
            .prepare(
                "SELECT did, code FROM hot_wallet_claims WHERE address = ?1 AND expires_at > ?2",
            )?
            .query_map(params![address, now_secs()], |row| {
                Ok((row.get(0)?, row.get(1)?))
            })?
            .collect::<Result<_, _>>()?;
        let Some((did, _)) = claims.into_iter().find(|(_, code)| note.contains(code)) else {
            return Ok(None);
        };
        let owner = holder_of(&tx, address)?;
        let proven = match owner {
            Some(owner) => (owner == did).then_some(did),
            None => {
                tx.execute(
                    "UPDATE users SET hot_wallet_address = ?1 WHERE did = ?2",
                    params![address, did],
                )?;
                Some(did)
            }
        };
        tx.execute(
            "DELETE FROM hot_wallet_claims WHERE address = ?1",
            [address],
        )?;
        tx.commit()?;
        Ok(proven)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn db_with(dids: &[&str]) -> Ad4mDb {
        let db = Ad4mDb::new(":memory:").unwrap();
        for did in dids {
            db.add_user_prehashed(did, None, None).unwrap();
        }
        db
    }

    #[test]
    fn a_claim_binds_nothing_until_its_code_arrives_in_a_note() {
        let db = db_with(&["did:a"]);
        let claim = db.start_hot_wallet_claim("did:a", "uhCAkW1").unwrap();
        assert_eq!(db.get_agent_by_hot_wallet_address("uhCAkW1").unwrap(), None);
        assert_eq!(db.get_agent_hot_wallet("did:a").unwrap(), None);
        assert_eq!(
            db.get_hot_wallet_claim("did:a").unwrap(),
            Some(claim.clone())
        );

        // A note without the code, and the code from another address, prove nothing.
        assert_eq!(db.prove_hot_wallet("uhCAkW1", "hello").unwrap(), None);
        assert_eq!(db.prove_hot_wallet("uhCAkW2", &claim.code).unwrap(), None);
        assert_eq!(db.get_agent_by_hot_wallet_address("uhCAkW1").unwrap(), None);

        let note = format!("topping up [{}]", claim.code);
        assert_eq!(
            db.prove_hot_wallet("uhCAkW1", &note).unwrap(),
            Some("did:a".to_string())
        );
        assert_eq!(
            db.get_agent_by_hot_wallet_address("uhCAkW1").unwrap(),
            Some("did:a".to_string())
        );
        assert_eq!(db.get_hot_wallet_claim("did:a").unwrap(), None);
    }

    #[test]
    fn another_account_cannot_take_an_address_after_its_proof() {
        let db = db_with(&["did:a", "did:b"]);
        // Both ask first; the one whose code the holder pays with wins.
        let a = db.start_hot_wallet_claim("did:a", "uhCAkW1").unwrap();
        let b = db.start_hot_wallet_claim("did:b", "uhCAkW1").unwrap();
        assert_ne!(a.code, b.code);
        assert_eq!(
            db.prove_hot_wallet("uhCAkW1", &a.code).unwrap(),
            Some("did:a".to_string())
        );
        // The other claim closed with the proof and a new request is refused.
        assert_eq!(db.get_hot_wallet_claim("did:b").unwrap(), None);
        assert_eq!(db.prove_hot_wallet("uhCAkW1", &b.code).unwrap(), None);
        let err = db.start_hot_wallet_claim("did:b", "uhCAkW1").unwrap_err();
        assert!(err.to_string().contains("already associated"), "{err}");
        assert_eq!(
            db.get_agent_by_hot_wallet_address("uhCAkW1").unwrap(),
            Some("did:a".to_string())
        );
    }

    #[test]
    fn an_expired_claim_proves_nothing_and_a_new_request_replaces_the_code() {
        let db = db_with(&["did:a"]);
        let first = db.start_hot_wallet_claim("did:a", "uhCAkW1").unwrap();
        let second = db.start_hot_wallet_claim("did:a", "uhCAkW1").unwrap();
        assert_ne!(first.code, second.code);
        assert_eq!(db.prove_hot_wallet("uhCAkW1", &first.code).unwrap(), None);

        db.conn
            .execute(
                "UPDATE hot_wallet_claims SET expires_at = ?1",
                [now_secs() - 1],
            )
            .unwrap();
        assert_eq!(db.get_hot_wallet_claim("did:a").unwrap(), None);
        assert_eq!(db.prove_hot_wallet("uhCAkW1", &second.code).unwrap(), None);
        assert_eq!(db.get_agent_by_hot_wallet_address("uhCAkW1").unwrap(), None);
    }
}
