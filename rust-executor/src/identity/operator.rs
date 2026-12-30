//! The operator record and the first-link rule.
//!
//! The record names the identity that operates this executor: `ad4m-executor init --operator
//! <did:scid>` sets it while it is empty, and a different value never replaces it (only the
//! recorded operator may change it, through a `runtime.setOperator` call that does not exist
//! yet). A claim for the main agent while its key is in no valid log runs
//! [`first_link_check`] (in `ClaimService::claim`): only an offer of the recorded
//! identity passes. The one exception is a desktop app's executor at its first run
//! (`--custody-channel`, no record, the main agent of no identity yet): the desktop never runs
//! `init --operator` and does not know its person before the first offer arrives, so it may claim
//! any offer, and the identity its main agent joins (the holder confirmed, the add landed, the
//! operator on this machine accepted the claim with `identity.acceptJoin`:
//! `ClaimService::join_status`) is recorded as the operator (`OperatorSetBy::FirstRun`). A claim
//! that never completes, or is never accepted, records nothing. From then on the rule holds as for every executor.
//! While the key is valid in a log, `claim_for_main` refuses every offer
//! (`already-linked`).
//!
//! The same rule holds for a new identity: with an operator record the main key may speak only
//! for the operator's identity, so `identity.cosignIncept` for the main agent runs
//! [`main_incept_check`] and refuses an incept of any other identity. Managed users are not
//! bound by the operator record.

use std::path::Path;

use crate::db::{OperatorRecordRow, OperatorSetBy};

/// Why a claim for the main agent is refused before it reaches the store.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum FirstLinkRefusal {
    /// No operator record: a server started with no `--operator` opens no link route (a desktop
    /// app's executor at its first run excepted: [`FirstLink::FirstRun`]).
    #[error("no-operator: this executor has no operator; start it with `ad4m-executor init --operator <did:scid>`")]
    NoOperator,
    /// The main key is in no log and the offer is not of the recorded operator's identity.
    #[error("first-link: this executor's first link must come from its operator {operator}, not from {offer}")]
    FirstLink { operator: String, offer: String },
    /// An executor with an operator record: the main key joins the operator's identity
    /// through a claim and co-signs no incept of a new one.
    #[error("first-link: this executor's main key may speak only for its operator {operator}; it co-signs no incept of {incept}")]
    OperatorIncept { operator: String, incept: String },
}

/// `OperatorRecord::admits_first_link`: true only when the record is set and
/// names `offer_did`.
pub fn admits_first_link(record: Option<&OperatorRecordRow>, offer_did: &str) -> bool {
    record.is_some_and(|r| r.scid == offer_did)
}

/// What the first-link rule lets a claim for the main agent do.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FirstLink {
    /// The offer is of the recorded operator.
    Operator,
    /// A desktop app's executor at its first run, with no record: the claim goes ahead, and the
    /// identity the main agent joins through it becomes the operator (`OperatorSetBy::FirstRun`).
    FirstRun,
}

/// The check `claim_for_main` runs before it claims, while the main key is in no valid log: an
/// operator record must exist and the offer must be of the recorded identity. `desktop_first_run`
/// (a `--custody-channel` executor whose main agent speaks for no identity yet) lets a claim
/// with no record through as [`FirstLink::FirstRun`]; it changes nothing once a record exists.
pub fn first_link_check(
    record: Option<&OperatorRecordRow>,
    offer_did: &str,
    desktop_first_run: bool,
) -> Result<FirstLink, FirstLinkRefusal> {
    let Some(record) = record else {
        return if desktop_first_run {
            Ok(FirstLink::FirstRun)
        } else {
            Err(FirstLinkRefusal::NoOperator)
        };
    };
    if admits_first_link(Some(record), offer_did) {
        return Ok(FirstLink::Operator);
    }
    Err(FirstLinkRefusal::FirstLink {
        operator: record.scid.clone(),
        offer: offer_did.to_string(),
    })
}

/// The check `identity.cosignIncept` runs for the main agent: without an operator record the
/// main key may start an identity (a desktop executor's first run); with one, only an incept of
/// the recorded identity passes, which a new incept never is (its SCID derives from it).
pub fn main_incept_check(
    record: Option<&OperatorRecordRow>,
    incept_did: &str,
) -> Result<(), FirstLinkRefusal> {
    match record {
        Some(record) if !admits_first_link(Some(record), incept_did) => {
            Err(FirstLinkRefusal::OperatorIncept {
                operator: record.scid.clone(),
                incept: incept_did.to_string(),
            })
        }
        _ => Ok(()),
    }
}

/// The person (`did:scid:coasys:1:…`) this executor's main agent speaks for.
///
/// That is the identity `identity_agents` binds the main agent's device key to,
/// the `did` [`crate::identity::service::IdentityService::status`] reports.
/// `Ok(None)` when the main agent has no device key yet, or the table binds it
/// to nobody: then nobody is the operator person. Also `Ok(None)` when that
/// device key has a pending unlink intent. The binding stays until the wallet
/// unlocks and the main agent is rekeyed (`end_dead_key` while the wallet is
/// locked), and until then this person is not the operator. The operator record
/// is not this. `init --operator` can name a person the main agent does not
/// speak for yet.
pub(crate) fn operator_person() -> Result<Option<String>, anyhow::Error> {
    let main_did = match crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()) {
        Ok(did) => did,
        // No main agent yet. The executor holds no operator person.
        Err(_) => return Ok(None),
    };
    let db = crate::db_backend::db_backend();
    // Read before the binding. A locked wallet stores the intent and leaves
    // the row (`end_dead_key`); the person stops being the operator then.
    if db.unlink_intent(&main_did)?.is_some() {
        return Ok(None);
    }
    let Some(scid) = db.agent_identity(&main_did)? else {
        return Ok(None);
    };
    if scid.is_empty() {
        return Ok(None);
    }
    Ok(Some(ad4m_identity_core::did_of(super::cache::scid_from(
        &scid,
    ))))
}

/// Whether `did` is the person this executor's main agent speaks for.
///
/// A `did:scid` and its bare SCID name the same person. A device `did:key` does not.
pub(crate) fn is_operator_person(did: &str) -> Result<bool, anyhow::Error> {
    let Some(operator) = operator_person()? else {
        return Ok(false);
    };
    let asked = super::cache::scid_from(did);
    let held = super::cache::scid_from(&operator);
    Ok(!asked.is_empty() && asked == held)
}

/// Why `init --operator` did not record the operator.
#[derive(Debug, thiserror::Error)]
pub enum OperatorInitError {
    #[error("{0} is not a did:scid:coasys:1 identity")]
    NotAnIdentity(String),
    /// The record names another identity (`init --operator` stops with this message).
    #[error("This executor's operator is {0}. Only that identity can change it. To start with a new operator, use a new data folder.")]
    Recorded(String),
    #[error("the executor database: {0}")]
    Database(String),
}

/// Whether `did` names a `did:scid:coasys:1` identity. `init --reset` checks it
/// before the folder is wiped, so an unusable `--operator` never costs the old
/// state.
pub fn validate_operator_did(did: &str) -> Result<(), OperatorInitError> {
    if ad4m_identity_core::scid_of(did).is_none() {
        return Err(OperatorInitError::NotAnIdentity(did.to_string()));
    }
    Ok(())
}

/// Records `did` as the operator in the executor database at `db_path` while the record is
/// empty. The same identity again is fine; another one stops with
/// [`OperatorInitError::Recorded`]'s message.
pub fn record_operator_at_init(
    db_path: &Path,
    did: &str,
    now: u64,
) -> Result<OperatorRecordRow, OperatorInitError> {
    validate_operator_did(did)?;
    let conn = rusqlite::Connection::open(db_path)
        .map_err(|e| OperatorInitError::Database(e.to_string()))?;
    let record = crate::db::set_operator_record_if_empty_in(&conn, did, now, OperatorSetBy::Cli)
        .map_err(|e| OperatorInitError::Database(e.to_string()))?;
    if record.scid != did {
        return Err(OperatorInitError::Recorded(record.scid));
    }
    Ok(record)
}

#[cfg(test)]
mod tests {
    use super::*;

    const A: &str = "did:scid:coasys:1:QmYwAPJzv5CZsnA625s3Xf2nemtYgPpHdWEz79ojWnPbdG";
    const B: &str = "did:scid:coasys:1:QmT78zSuBmuS4z925WZfrqQ1qHaJ56DQaTfyMUF7F8ff5o";

    fn operator_at(db_path: &Path) -> Option<OperatorRecordRow> {
        let conn = rusqlite::Connection::open(db_path).unwrap();
        crate::db::operator_record_in(&conn).unwrap()
    }

    fn record(scid: &str) -> OperatorRecordRow {
        OperatorRecordRow {
            scid: scid.into(),
            set_at: 1,
            set_by: OperatorSetBy::Cli,
        }
    }

    #[test]
    fn admits_first_link_only_for_the_recorded_identity() {
        assert!(!admits_first_link(None, A));
        assert!(admits_first_link(Some(&record(A)), A));
        assert!(!admits_first_link(Some(&record(A)), B));
    }

    #[test]
    fn the_first_link_check_refuses_no_operator_and_a_stranger() {
        for first_run in [false, true] {
            assert_eq!(
                first_link_check(Some(&record(A)), A, first_run),
                Ok(FirstLink::Operator)
            );
            // Once a record exists, a desktop's first run changes nothing.
            let refusal = first_link_check(Some(&record(A)), B, first_run).unwrap_err();
            assert!(matches!(refusal, FirstLinkRefusal::FirstLink { .. }));
            assert!(refusal.to_string().starts_with("first-link"));
        }
        assert_eq!(
            first_link_check(None, A, false),
            Err(FirstLinkRefusal::NoOperator)
        );
        // A desktop app's executor at its first run: any offer may be claimed; the join records.
        assert_eq!(first_link_check(None, A, true), Ok(FirstLink::FirstRun));
    }

    #[test]
    fn the_main_key_co_signs_an_incept_only_without_an_operator() {
        assert_eq!(main_incept_check(None, B), Ok(()));
        let refusal = main_incept_check(Some(&record(A)), B).unwrap_err();
        assert!(matches!(refusal, FirstLinkRefusal::OperatorIncept { .. }));
        assert!(refusal.to_string().starts_with("first-link"), "{refusal}");
        assert_eq!(main_incept_check(Some(&record(A)), A), Ok(()));
    }

    #[test]
    fn init_records_the_operator_once() {
        let dir = tempfile::tempdir().unwrap();
        let db = dir.path().join("ad4m_db.sqlite");
        assert!(matches!(
            record_operator_at_init(&db, "did:key:z6Mk", 1),
            Err(OperatorInitError::NotAnIdentity(_))
        ));
        assert_eq!(operator_at(&db), None);
        assert_eq!(record_operator_at_init(&db, A, 1).unwrap().scid, A);
        // The same identity again is fine; the record keeps its first time.
        assert_eq!(record_operator_at_init(&db, A, 2).unwrap().set_at, 1);
        match record_operator_at_init(&db, B, 3) {
            Err(OperatorInitError::Recorded(held)) => assert_eq!(held, A),
            other => panic!("expected the stop message, got {other:?}"),
        }
        let msg = record_operator_at_init(&db, B, 3).unwrap_err().to_string();
        assert!(msg.contains("Only that identity can change it"), "{msg}");
        assert_eq!(operator_at(&db).unwrap().scid, A);
    }

    /// The device key `identity_agents` records as this executor's main agent for one test.
    /// Restores the service and drops that binding and any unlink intent, even on panic.
    struct MainSpeak {
        previous: Option<crate::agent::AgentService>,
    }

    const MAIN_DID: &str = "did:key:z6MkOpUnlinkMain";
    const SPEAKS_FOR: &str = "QmOpUnlinkPerson00000000000000000000001";

    impl MainSpeak {
        fn bound() -> Self {
            if crate::db::Ad4mDb::global_instance()
                .lock()
                .unwrap()
                .is_none()
            {
                crate::db::Ad4mDb::init_global_instance(":memory:").unwrap();
            }
            let previous = crate::agent::AgentService::global_instance()
                .lock()
                .expect("agent service")
                .clone();
            if previous.is_none() {
                crate::agent::AgentService::init_global_instance(
                    "operator-unlink-intent-test".into(),
                );
            }
            crate::agent::AgentService::with_mutable_global_instance(|service| {
                service.did = Some(MAIN_DID.to_string());
            });
            let db = crate::db_backend::db_backend();
            db.clear_unlink_intent(MAIN_DID).unwrap();
            crate::db::Ad4mDb::with_global_instance(|db| {
                db.clear_agent_identity_for_test(MAIN_DID)
            })
            .unwrap();
            db.set_agent_identity(MAIN_DID, SPEAKS_FOR, 1).unwrap();
            Self { previous }
        }
    }

    impl Drop for MainSpeak {
        fn drop(&mut self) {
            let _ = crate::db_backend::db_backend().clear_unlink_intent(MAIN_DID);
            let _ = crate::db::Ad4mDb::with_global_instance(|db| {
                db.clear_agent_identity_for_test(MAIN_DID)
            });
            if let Ok(mut service) = crate::agent::AgentService::global_instance().lock() {
                *service = self.previous.take();
            }
        }
    }

    // The trusted log has ended the main key and the wallet is locked: `end_dead_key` stores
    // an unlink intent and leaves the `identity_agents` binding. That person is not the
    // operator until the intent is gone. Without an intent the binding still is.
    #[test]
    fn a_pending_unlink_of_the_main_key_is_not_the_operator_person() {
        let _main = MainSpeak::bound();
        let db = crate::db_backend::db_backend();
        let person = ad4m_identity_core::did_of(SPEAKS_FOR);

        assert_eq!(db.unlink_intent(MAIN_DID).unwrap(), None);
        assert_eq!(
            db.agent_identity(MAIN_DID).unwrap().as_deref(),
            Some(SPEAKS_FOR)
        );
        assert_eq!(operator_person().unwrap().as_deref(), Some(person.as_str()));

        db.set_unlink_intent(MAIN_DID, SPEAKS_FOR, 1).unwrap();
        assert_eq!(
            db.agent_identity(MAIN_DID).unwrap().as_deref(),
            Some(SPEAKS_FOR),
            "the binding stays while the unlink intent is stored"
        );
        assert_eq!(operator_person().unwrap(), None);

        db.clear_unlink_intent(MAIN_DID).unwrap();
        assert_eq!(operator_person().unwrap().as_deref(), Some(person.as_str()));
    }
}
