//! `identity.rekey`: a new main wallet key for an executor whose key was revoked, so it can
//! link again as a fresh executor. Nothing goes into a log. The old key stays in the wallet
//! for history only; what it signed keeps its verdicts, which come from the log.
//!
//! Every place that holds the main agent's DID moves to the new key:
//!
//! | Place | How it moves |
//! |---|---|
//! | the wallet's `main` key | a new key; the old one under `retired-main:<did>` (`agent::rekey`) |
//! | `AgentService`: DID, DID document, signing key id, profile; `agent.json`, `agentProfile.json` | `AgentService::rekey_main_key` |
//! | each language's agent context (`agent.did()`, signing) | reads `AgentService` on each call |
//! | open sessions of the main agent (event audiences) | `Session::acts_as_did` reads the DID again after a re-key |
//! | apps on the main agent | their grants are revoked: their tokens were signed with the old key |
//! | apps of managed agents | with the local wallet (signing key `main`), revoked too: the old key signed their tokens |
//! | perspective owners | each retired main DID is replaced by the new one (`update_perspective_with`); again at start-up |
//! | perspective overlay stores | checkpointed to the new DID before its handle owner moves (`PerspectiveInstance::move_overlay_owner_locked`); again at start-up |
//! | notification owners | from each retired main DID (`DbBackend::move_notification_owner`); again at start-up |
//! | flow bookkeeping (`flow_replica_state`, `flow_fired_mark`) | from each retired main DID (`DbBackend::move_flow_rows`); again at start-up |
//! | the claims the old key made (`identity.joinStatus`) | forgotten (`DbBackend::clear_joins`) |
//! | the published agent profile | published again under the new DID |
//!
//! Stays: the operator record (it names the operator's identity, not this key), the old key's
//! binding in `identity_agents` (history), links the old key signed.
//!
//! One re-key runs at a time (`REKEY`), in its own task: a caller that goes away does not stop
//! it half way. Owners move from every retired main key, not only the last one, so the next
//! re-key repairs a place an earlier one failed to move.
//!
//! A process that stops after the key change but before the moves leaves those places on the
//! retired key. So the moves marked "again at start-up" ([`move_from_retired`]) run once
//! more when the main agent is unlocked (`agent.unlock`, or the passphrase file at start-up),
//! after the perspectives are open: [`finish_moves_at_start`]. It revokes no grants (the old
//! key's tokens no longer verify) and keeps the claims. It does nothing without a retired key,
//! changes nothing when every place has moved, and logs what it cannot move.

use crate::agent::grants::Grants;
use crate::agent::rekey::retired_key_name;
use crate::agent::{AgentContext, AgentService};
use crate::api::ws_handler::WsRpcError;
use crate::db_backend::db_backend;
use crate::events::Event;
use crate::pubsub::get_global_pubsub_sync;
use crate::wallet::{wallet_backend, WalletBackend, KEY_NAME_MAIN};

use super::types::DeviceKeys;

/// Held across a whole re-key: the key change and every move that follows it.
static REKEY: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// Re-keys the main agent and moves every place that holds its DID (the table above). Waits
/// for a re-key already running. The work runs in a spawned task, so it completes even when
/// the caller's future is dropped.
pub async fn rekey_main() -> Result<DeviceKeys, WsRpcError> {
    tokio::spawn(async {
        let _one_at_a_time = REKEY.lock().await;
        rekey_and_move().await
    })
    .await
    .map_err(|e| WsRpcError::internal(format!("the re-key stopped: {e}")))?
}

/// The main agent's DIDs of earlier keys, from their retired names in the wallet.
fn retired_main_dids() -> Vec<String> {
    retired_main_dids_in(wallet_backend().as_ref())
}

/// The retired main DIDs in `backend`. A wallet that cannot rename keys has never retired a
/// main key (a re-key needs to rename it), so it has none: the moves never take owners from a
/// key this executor did not retire, and its keys are not listed.
fn retired_main_dids_in(backend: &dyn WalletBackend) -> Vec<String> {
    if !backend.can_rename_keys() {
        return Vec::new();
    }
    let prefix = retired_key_name("");
    backend
        .list_key_names()
        .into_iter()
        .filter_map(|name| name.strip_prefix(&prefix).map(str::to_string))
        .collect()
}

/// The key changes first; a place that then fails to move is logged and named in a 500, the
/// others still move.
async fn rekey_and_move() -> Result<DeviceKeys, WsRpcError> {
    let rekeyed = AgentService::with_mutable_global_instance(|svc| svc.rekey_main_key())
        .map_err(|e| WsRpcError::conflict(format!("cannot re-key: {e}")))?;
    let (old, new) = (rekeyed.old_did.as_str(), rekeyed.new_did.as_str());
    log::warn!("identity.rekey: the main agent's key is now {new}; {old} is kept for history");
    let retired = retired_main_dids();
    let mut failed: Vec<String> = Vec::new();

    // Tokens are signed with the signing key: when that is `main` (the local wallet), the
    // old key signed the managed agents' tokens too.
    let revoked = if crate::agent::capabilities::signing_key_name() == KEY_NAME_MAIN {
        Grants::global().revoke_all()
    } else {
        Grants::global().revoke_agent(&AgentContext::main_agent())
    };
    if let Err(e) = revoked {
        failed.push(format!("the apps signed with the old key: {e:?}"));
    }

    failed.extend(move_from_retired(&retired, new).await);

    let db = db_backend();
    if let Err(e) = db.clear_joins() {
        failed.push(format!("the claims of the old key: {e}"));
    }

    let (status, agent) = AgentService::with_global_instance(|svc| (svc.dump(), svc.agent.clone()));
    let pubsub = get_global_pubsub_sync();
    pubsub.publish_event(Event::agent_status(&status));
    if let Some(agent) = agent {
        pubsub.publish_event(Event::agent_updated(&agent));
    }
    tokio::spawn(async {
        if let Err(e) = AgentService::publish_agent_to_language(&AgentContext::main_agent()).await {
            log::warn!("identity.rekey: could not publish the profile under the new key: {e}");
        }
    });

    if !failed.is_empty() {
        log::error!(
            "identity.rekey: the key changed, but these did not move to it: {}",
            failed.join("; ")
        );
        return Err(WsRpcError::internal(format!(
            "the main key is now {new}, but these did not move to it: {}",
            failed.join("; ")
        )));
    }
    super::custody::main_device_keys()
}

/// Replace successfully moved retired owners, retaining every owner whose overlay move failed.
/// If a destination overlay already exists, name its DID too so handle reconciliation cannot
/// delete either side of an unresolved collision. An unowned perspective is the main agent's;
/// a failure there must likewise become explicit before reconciliation runs.
fn move_handle_owners(
    handle: &mut crate::types::PerspectiveHandle,
    retired: &[String],
    new: &str,
    failed: &std::collections::HashSet<String>,
    protect_new_overlay: bool,
) {
    if handle.is_unowned() {
        if failed.is_empty() {
            return;
        }
        let mut owners = handle.owners.take().unwrap_or_default();
        for owner in retired.iter().filter(|owner| failed.contains(*owner)) {
            if !owners.contains(owner) {
                owners.push(owner.clone());
            }
        }
        // The unowned handle belonged to the main agent; keep it visible to the
        // new main DID while the failed retired owners keep their retry record.
        if !owners.iter().any(|owner| owner == new) {
            owners.push(new.to_string());
        }
        handle.owners = Some(owners);
        return;
    }

    if let Some(owners) = handle.owners.as_mut() {
        let mut moved: Vec<String> = Vec::with_capacity(owners.len() + 1);
        for owner in owners.drain(..) {
            let owner = if retired.contains(&owner) && !failed.contains(&owner) {
                new.to_string()
            } else {
                owner
            };
            if !moved.contains(&owner) {
                moved.push(owner);
            }
        }
        if protect_new_overlay && !moved.iter().any(|owner| owner == new) {
            moved.push(new.to_string());
        }
        *owners = moved;
    }
}

/// Moves perspective overlays and owners, notification owners and flow bookkeeping of every DID
/// in `retired` to `new`. Returns the places that did not move; the others still move.
async fn move_from_retired(retired: &[String], new: &str) -> Vec<String> {
    let mut failed: Vec<String> = Vec::new();
    for instance in crate::perspectives::all_perspectives() {
        let handle = instance.persisted.snapshot();
        let moving: Vec<String> = retired
            .iter()
            .filter(|did| handle.is_owned_by(did) || instance.has_overlay(did))
            .cloned()
            .collect();
        if moving.is_empty() {
            continue;
        }

        let mut failed_owners = std::collections::HashSet::new();
        let revision = instance.lock_overlay_revision().await;
        for old in moving {
            if let Err(e) = instance.move_overlay_owner_locked(&old, new).await {
                failed_owners.insert(old.clone());
                failed.push(format!(
                    "the overlay of {old} on perspective {}: {e}",
                    handle.uuid
                ));
            }
        }

        // Overlay stores move first. In particular, a failed move leaves the
        // retired handle owner in place, so update reconciliation cannot delete
        // the only still-registered copy of that owner's data.
        if handle.is_unowned() && failed_owners.is_empty() {
            continue;
        }
        let protect_new_overlay = !failed_owners.is_empty() && instance.has_overlay(new);
        let moved =
            crate::perspectives::update_perspective_with_revision_locked(&handle.uuid, |h| {
                move_handle_owners(h, retired, new, &failed_owners, protect_new_overlay);
            })
            .await;
        if let Err(e) = moved {
            failed.push(format!("the owners of perspective {}: {e}", handle.uuid));
        }
        // New-owner evaluation and delivery now see both the moved store and
        // the new handle recipient list; neither can overtake the other.
        drop(revision);
    }

    let db = db_backend();
    for did in retired {
        if let Err(e) = db.move_notification_owner(did, new) {
            failed.push(format!("the notifications of {did}: {e}"));
        }
        if let Err(e) = db.move_flow_rows(did, new) {
            failed.push(format!("the flow bookkeeping of {did}: {e}"));
        }
    }
    failed
}

/// Finishes the moves of a re-key the process did not live through: the key changed, then
/// the process stopped before the owners moved. Moves what [`move_from_retired`] moves from
/// every retired main DID to the current one; grants and claims stay (the old key's tokens no
/// longer verify). Needs the unlocked wallet, which lists the retired keys; without one it
/// returns at once. Returns the places that did not move.
pub async fn finish_moves() -> Vec<String> {
    if retired_main_dids().is_empty() {
        return Vec::new();
    }
    let _one_at_a_time = REKEY.lock().await;
    let new = crate::agent::did();
    move_from_retired(&retired_main_dids(), &new).await
}

/// [`finish_moves`] at start-up, once the agent is unlocked: waits for the perspectives to
/// open, then logs what did not move. A wallet without retired keys returns at once.
pub fn finish_moves_at_start() {
    if retired_main_dids().is_empty() {
        return;
    }
    tokio::spawn(async {
        crate::perspectives::opened().await;
        let failed = finish_moves().await;
        if !failed.is_empty() {
            log::error!(
                "start-up: these did not move to the main agent's key after a re-key: {}",
                failed.join("; ")
            );
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::capabilities::{AuthInfo, ListenerReach};
    use crate::agent::session::Session;
    use crate::db::{Ad4mDb, JoinRow};
    use crate::types::{NotificationInput, PerspectiveHandle};

    /// A wallet that cannot rename keys lists no retired main DID, even with a key under a
    /// retired name, so neither the re-key nor the start-up pass moves owners from it. The
    /// same wallet that can rename keys lists it.
    #[test]
    fn a_wallet_that_cannot_rename_keys_has_no_retired_main_dids() {
        use crate::agent::rekey::tests::TestWallet;
        let mut wallet = TestWallet {
            inner: crate::wallet::LocalWallet::new(),
            renames: false,
            generate_fails: false,
        };
        wallet
            .generate_keypair(&retired_key_name("did:key:not-retired-here"))
            .unwrap();

        let without_renames = retired_main_dids_in(&wallet);
        wallet.renames = true;
        let with_renames = retired_main_dids_in(&wallet);

        assert!(without_renames.is_empty(), "{without_renames:?}");
        assert_eq!(with_renames, vec!["did:key:not-retired-here".to_string()]);
    }

    #[test]
    fn a_failed_overlay_move_keeps_the_retired_handle_owner() {
        let old = "did:key:old".to_string();
        let new = "did:key:new".to_string();
        let user = "did:key:user".to_string();
        let retired = vec![old.clone()];
        let failed = std::collections::HashSet::from([old.clone()]);

        let mut owned = PerspectiveHandle::new_with_owner("owned".into(), old.clone());
        owned.add_owner(&user);
        move_handle_owners(&mut owned, &retired, &new, &failed, false);
        assert_eq!(owned.owners, Some(vec![old.clone(), user]));

        let mut collision = PerspectiveHandle::new_with_owner("collision".into(), old.clone());
        move_handle_owners(&mut collision, &retired, &new, &failed, true);
        assert_eq!(collision.owners, Some(vec![old.clone(), new.clone()]));

        let mut unowned = PerspectiveHandle::new_from_name("unowned".into());
        move_handle_owners(&mut unowned, &retired, &new, &failed, false);
        assert_eq!(unowned.owners, Some(vec![old.clone(), new.clone()]));
        assert!(unowned.is_owned_by(&old), "retry record kept");
        assert!(unowned.is_owned_by(&new), "main agent keeps access");

        let mut moved_unowned = PerspectiveHandle::new_from_name("moved".into());
        move_handle_owners(
            &mut moved_unowned,
            &retired,
            &new,
            &std::collections::HashSet::new(),
            false,
        );
        assert!(
            moved_unowned.is_unowned(),
            "successful unowned moves stay unowned"
        );

        move_handle_owners(
            &mut owned,
            &retired,
            &new,
            &std::collections::HashSet::new(),
            false,
        );
        assert_eq!(owned.owners, Some(vec![new, "did:key:user".to_string()]));
    }

    /// After a re-key, every place of the table above holds the new DID (or let go of the
    /// old key's state), and the old key still signs nothing.
    #[tokio::test]
    async fn a_rekey_moves_every_place_that_holds_the_main_agents_did() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        let old = AgentService::with_mutable_global_instance(|svc| {
            svc.create_new_keys();
            svc.passphrase = Some("rekey".into());
            svc.store_agent_profile();
            svc.save("rekey".into());
            svc.did.clone().unwrap()
        });

        // An operator session that read the DID, and an app on the main agent.
        let operator =
            Session::open("admin", &Some("admin".into()), ListenerReach::Loopback).unwrap();
        assert_eq!(operator.acts_as_did().as_deref(), Some(old.as_str()));
        let app_token = crate::test_utils::granted_token(AuthInfo {
            app_name: "an app on the main agent".to_string(),
            ..AuthInfo::default()
        });
        let app = Session::open(&app_token, &Some("admin".into()), ListenerReach::Network)
            .expect("the app's token opens a session before the re-key");
        // A managed user's app: the old main key signed its token too.
        let user_token = crate::test_utils::granted_token(AuthInfo {
            app_name: "an app of a managed user".to_string(),
            user_email: Some("rekey-user@example.test".to_string()),
            ..AuthInfo::default()
        });
        let user = Session::open(&user_token, &Some("admin".into()), ListenerReach::Network)
            .expect("the user's token opens a session before the re-key");

        // A perspective the main agent owns, beside a user's.
        let owned = PerspectiveHandle::new_with_owner("mine".into(), old.clone());
        let users = PerspectiveHandle::new_with_owner("theirs".into(), "did:key:rekey-user".into());
        crate::perspectives::add_perspective(owned.clone(), None)
            .await
            .unwrap();
        crate::perspectives::add_perspective(users.clone(), None)
            .await
            .unwrap();
        // A notification it owns, and a claim its old key made.
        Ad4mDb::with_global_instance(|db| {
            db.add_notification(
                NotificationInput {
                    description: "mine".into(),
                    app_name: "app".into(),
                    app_url: "https://app.test".into(),
                    app_icon_path: String::new(),
                    trigger: "SELECT 1".into(),
                    perspective_ids: vec![],
                    webhook_url: "https://webhook.test".into(),
                    webhook_auth: "auth".into(),
                },
                &old,
                true,
            )?;
            db.add_join(&JoinRow {
                agent: None,
                offer_id: "rekey-offer".into(),
                scid: "rekey-scid".into(),
                claimed_at: 1,
                accept: crate::db::JoinAccept::NotNeeded,
            })?;
            // Its flow bookkeeping on the perspective.
            db.record_flow_replica_pass(&owned.uuid, &old, "flow", Some("open"), &[], "t")
                .map(|_| ())
        })
        .unwrap();

        let keys = rekey_main().await.expect("the re-key moves every place");
        let new = keys.sign.clone();

        assert_ne!(new, old);
        assert!(keys.enc.starts_with("z6LS"), "{}", keys.enc);
        // The main agent's DID everywhere the executor reads it.
        assert_eq!(crate::agent::did(), new);
        assert_eq!(operator.acts_as_did().as_deref(), Some(new.as_str()));
        // The app's grant is revoked: its token was signed with the old key.
        assert!(app.check().is_err(), "the app's grant ends at the re-key");
        assert!(Session::open(&app_token, &Some("admin".into()), ListenerReach::Network).is_err());
        assert!(user.check().is_err(), "a managed user's grant ends too");
        // Perspective owners: the main agent's perspective moved, the user's did not.
        let mine = crate::perspectives::get_perspective(&owned.uuid).unwrap();
        let mine = mine.persisted.snapshot();
        assert_eq!(mine.owners, Some(vec![new.clone()]));
        let theirs = crate::perspectives::get_perspective(&users.uuid).unwrap();
        let theirs = theirs.persisted.snapshot();
        assert_eq!(theirs.owners, Some(vec!["did:key:rekey-user".to_string()]));
        // Notifications and claims.
        let (owners, join, flow) = Ad4mDb::with_global_instance(|db| {
            let owners: Vec<String> = db
                .get_notifications()
                .unwrap()
                .into_iter()
                .map(|n| n.owner_did)
                .collect();
            let flow = db
                .get_flow_replica_state(&owned.uuid, &new, "flow")
                .unwrap();
            (owners, db.join("rekey-offer").unwrap(), flow)
        });
        assert_eq!(
            flow.and_then(|row| row.current_state).as_deref(),
            Some("open")
        );
        assert!(owners.contains(&new), "{owners:?}");
        assert!(!owners.contains(&old), "{owners:?}");
        assert_eq!(join, None);

        crate::perspectives::remove_perspective(&owned.uuid).await;
        crate::perspectives::remove_perspective(&users.uuid).await;
        crate::test_utils::setup_agent();
    }

    /// The operator record names the operator's identity, not this key: a re-key leaves it.
    #[tokio::test]
    async fn a_rekey_leaves_the_operator_record() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        AgentService::with_mutable_global_instance(|svc| {
            svc.create_new_keys();
            svc.passphrase = Some("rekey".into());
            svc.store_agent_profile();
            svc.save("rekey".into());
        });
        Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(Some("did:scid:op")))
            .unwrap();
        rekey_main().await.unwrap();
        let record = Ad4mDb::with_global_instance(|db| db.operator_record()).unwrap();
        Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(None)).unwrap();
        crate::test_utils::setup_agent();
        assert_eq!(record.map(|r| r.scid).as_deref(), Some("did:scid:op"));
    }

    /// A main agent with a key, a passphrase in memory and its files in `dir`; returns its DID.
    fn main_agent_in(dir: &tempfile::TempDir) -> String {
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        AgentService::with_mutable_global_instance(|svc| {
            svc.create_new_keys();
            svc.passphrase = Some("rekey".into());
            svc.store_agent_profile();
            svc.save("rekey".into());
            svc.did.clone().unwrap()
        })
    }

    /// Waits until the main agent's DID is no longer `did`, and returns the new one.
    async fn key_after(did: &str) -> String {
        for _ in 0..1000 {
            let now = crate::agent::did();
            if now != did {
                return now;
            }
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        panic!("the main key did not change from {did}");
    }

    async fn owners_of(uuid: &str) -> Option<Vec<String>> {
        let instance = crate::perspectives::get_perspective(uuid).unwrap();
        let owners = instance.persisted.load().owners.clone();
        owners
    }

    /// A second re-key waits until the first has moved every place, so the owners end on the
    /// last key. Holding the writer mutex stops owner migration in
    /// `update_perspective_with`, after the first re-key changed the wallet key.
    /// Snapshot readers remain available while that migration is paused.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn two_rekeys_run_one_after_the_other() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let dir = tempfile::tempdir().unwrap();
        let old = main_agent_in(&dir);
        let owned = PerspectiveHandle::new_with_owner("serial".into(), old.clone());
        crate::perspectives::add_perspective(owned.clone(), None)
            .await
            .unwrap();
        let instance = crate::perspectives::get_perspective(&owned.uuid).unwrap();

        let held = instance.persisted.hold_writer().await;
        let first = tokio::spawn(rekey_main());
        let first_key = key_after(&old).await;
        let second = tokio::spawn(rekey_main());
        tokio::time::sleep(std::time::Duration::from_millis(300)).await;
        let during = crate::agent::did();
        let owners_during = instance.persisted.load().owners.clone();
        let first_waiting = !first.is_finished();
        let second_waiting = !second.is_finished();
        drop(held);
        let first = first.await.unwrap().unwrap();
        let second = second.await.unwrap().unwrap();
        let owners = owners_of(&owned.uuid).await;
        crate::perspectives::remove_perspective(&owned.uuid).await;
        crate::test_utils::setup_agent();

        assert_eq!(owners_during, Some(vec![old]), "owner migration is paused");
        assert!(first_waiting, "the first re-key waits for its owner write");
        assert!(second_waiting, "the second re-key waits for the first");
        assert_eq!(during, first_key, "the second re-key waits for the first");
        assert_eq!(first.sign, first_key);
        assert_ne!(second.sign, first_key);
        assert_eq!(owners, Some(vec![second.sign]));
    }

    /// A caller that goes away after the key changed does not stop the moves.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_rekey_whose_caller_goes_away_still_moves_every_place() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let dir = tempfile::tempdir().unwrap();
        let old = main_agent_in(&dir);
        let owned = PerspectiveHandle::new_with_owner("dropped".into(), old.clone());
        crate::perspectives::add_perspective(owned.clone(), None)
            .await
            .unwrap();
        let instance = crate::perspectives::get_perspective(&owned.uuid).unwrap();

        let held = instance.persisted.hold_writer().await;
        let call = tokio::spawn(rekey_main());
        let new = key_after(&old).await;
        call.abort();
        assert!(call.await.unwrap_err().is_cancelled());
        // The caller is gone but the detached migration is still paused on its write.
        let owners_during = instance.persisted.load().owners.clone();
        drop(held);
        let mut owners = None;
        for _ in 0..500 {
            owners = owners_of(&owned.uuid).await;
            if owners == Some(vec![new.clone()]) {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        // The re-key holds `REKEY` until it is done.
        drop(REKEY.lock().await);
        crate::perspectives::remove_perspective(&owned.uuid).await;
        crate::test_utils::setup_agent();

        assert_eq!(owners_during, Some(vec![old]), "owner migration was paused");
        assert_eq!(owners, Some(vec![new]));
    }

    /// Places an earlier re-key left on its old key move on the next one.
    #[tokio::test]
    async fn the_next_rekey_moves_what_an_earlier_one_left_behind() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let dir = tempfile::tempdir().unwrap();
        let old = main_agent_in(&dir);
        let owned = PerspectiveHandle::new_with_owner("left".into(), old.clone());
        crate::perspectives::add_perspective(owned.clone(), None)
            .await
            .unwrap();
        let notification = Ad4mDb::with_global_instance(|db| {
            db.add_notification(
                NotificationInput {
                    description: "left".into(),
                    app_name: "app".into(),
                    app_url: "https://app.test".into(),
                    app_icon_path: String::new(),
                    trigger: "SELECT 1".into(),
                    perspective_ids: vec![],
                    webhook_url: "https://webhook.test".into(),
                    webhook_auth: "auth".into(),
                },
                &old,
                true,
            )
        })
        .unwrap();
        // A re-key whose moves never ran.
        AgentService::with_mutable_global_instance(|svc| svc.rekey_main_key()).unwrap();

        let keys = rekey_main().await.unwrap();
        let owners = owners_of(&owned.uuid).await;
        let owner = Ad4mDb::with_global_instance(|db| db.get_notifications())
            .unwrap()
            .into_iter()
            .find(|n| n.id == notification)
            .map(|n| n.owner_did);
        crate::perspectives::remove_perspective(&owned.uuid).await;
        crate::test_utils::setup_agent();

        assert_eq!(owners, Some(vec![keys.sign.clone()]));
        assert_eq!(owner, Some(keys.sign));
    }

    /// A re-key whose process stopped after the key change: the start-up pass moves the
    /// perspective owners, the notification owners and the flow bookkeeping, and a second
    /// pass changes nothing.
    #[tokio::test]
    async fn the_start_up_pass_finishes_the_moves_of_an_interrupted_rekey() {
        let _op = crate::test_utils::OPERATOR_RECORD.lock().await;
        let dir = tempfile::tempdir().unwrap();
        let old = main_agent_in(&dir);
        let owned = PerspectiveHandle::new_with_owner("interrupted".into(), old.clone());
        crate::perspectives::add_perspective(owned.clone(), None)
            .await
            .unwrap();
        let notification = Ad4mDb::with_global_instance(|db| {
            let id = db.add_notification(
                NotificationInput {
                    description: "interrupted".into(),
                    app_name: "app".into(),
                    app_url: "https://app.test".into(),
                    app_icon_path: String::new(),
                    trigger: "SELECT 1".into(),
                    perspective_ids: vec![],
                    webhook_url: "https://webhook.test".into(),
                    webhook_auth: "auth".into(),
                },
                &old,
                true,
            )?;
            db.record_flow_replica_pass(&owned.uuid, &old, "flow", Some("open"), &[], "t")?;
            Ok::<_, anyhow::Error>(id)
        })
        .unwrap();
        // The key changes; the process stops before any move.
        AgentService::with_mutable_global_instance(|svc| svc.rekey_main_key()).unwrap();
        let new = crate::agent::did();
        assert_eq!(owners_of(&owned.uuid).await, Some(vec![old.clone()]));

        let state = || async {
            let owner = Ad4mDb::with_global_instance(|db| db.get_notifications())
                .unwrap()
                .into_iter()
                .find(|n| n.id == notification)
                .map(|n| n.owner_did);
            let flow = |did: &str| {
                Ad4mDb::with_global_instance(|db| {
                    db.get_flow_replica_state(&owned.uuid, did, "flow")
                })
                .unwrap()
                .and_then(|row| row.current_state)
            };
            (owners_of(&owned.uuid).await, owner, flow(&new), flow(&old))
        };
        let first = finish_moves().await;
        let after_first = state().await;
        let second = finish_moves().await;
        let after_second = state().await;
        crate::perspectives::remove_perspective(&owned.uuid).await;
        crate::test_utils::setup_agent();

        assert!(first.is_empty(), "{first:?}");
        assert_eq!(
            after_first,
            (
                Some(vec![new.clone()]),
                Some(new.clone()),
                Some("open".to_string()),
                None
            )
        );
        assert!(second.is_empty(), "{second:?}");
        assert_eq!(after_second, after_first, "a second pass changes nothing");
    }
}
