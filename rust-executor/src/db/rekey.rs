//! The rows a re-key of the main agent (`identity.rekey`) moves from the old device key's DID
//! to the new one. Perspective owners move through `perspectives::update_perspective_with`,
//! so the cache and the events follow; the rows here have no cache.

use super::{Ad4mDb, Ad4mDbResult};
use rusqlite::params;

impl Ad4mDb {
    /// The notifications owned by `old` are owned by `new`. Answers how many moved.
    pub fn move_notification_owner(&self, old: &str, new: &str) -> Ad4mDbResult<usize> {
        Ok(self.conn.execute(
            "UPDATE notifications SET owner_did = ?2 WHERE owner_did = ?1",
            params![old, new],
        )?)
    }

    /// The rows `old` owns by DID are `new`'s: its tasks (`tasks.agent_did`), AI sessions
    /// (`ai_sessions.owner_did`; their messages follow by session), compute log and payment
    /// requests. The main agent's rows have no DID (`NULL`) and stay. Answers how many moved.
    pub fn move_agent_owned_rows(&self, old: &str, new: &str) -> Ad4mDbResult<usize> {
        let tx = self.conn.unchecked_transaction()?;
        let mut moved = 0;
        for (table, column) in [
            ("tasks", "agent_did"),
            ("ai_sessions", "owner_did"),
            ("compute_log", "agent_did"),
            ("payment_requests", "agent_did"),
        ] {
            moved += tx.execute(
                &format!("UPDATE {table} SET {column} = ?2 WHERE {column} = ?1"),
                params![old, new],
            )?;
        }
        tx.commit()?;
        Ok(moved)
    }

    /// The flow bookkeeping of `old` (`flow_replica_state`, `flow_fired_mark`) is `new`'s, so
    /// `perspective.flowStates` and `perspective.flowFired` keep answering the main agent. A
    /// row `new` already has is newer (the key changed before `new` wrote anything): it stays,
    /// and the old one beside it goes, so a later re-key does not carry it over the newer one.
    pub fn move_flow_rows(&self, old: &str, new: &str) -> Ad4mDbResult<usize> {
        let tx = self.conn.unchecked_transaction()?;
        let mut moved = 0;
        for (table, key) in [
            ("flow_replica_state", "instance"),
            ("flow_fired_mark", "proposal"),
        ] {
            tx.execute(
                &format!(
                    "DELETE FROM {table} WHERE agent_did = ?1 AND EXISTS (
                        SELECT 1 FROM {table} AS newer
                        WHERE newer.agent_did = ?2
                          AND newer.perspective = {table}.perspective
                          AND newer.{key} = {table}.{key})"
                ),
                params![old, new],
            )?;
            moved += tx.execute(
                &format!("UPDATE {table} SET agent_did = ?2 WHERE agent_did = ?1"),
                params![old, new],
            )?;
        }
        tx.commit()?;
        Ok(moved)
    }

    /// Forgets every claim this executor made for its main agent: the old key made them, and
    /// an app that confirms one now would add a key this executor no longer uses. A managed
    /// agent's claims stay: a rekey does not touch its key.
    pub fn clear_joins(&self) -> Ad4mDbResult<usize> {
        Ok(self
            .conn
            .execute("DELETE FROM identity_joins WHERE agent_did IS NULL", [])?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::JoinRow;
    use crate::types::NotificationInput;

    #[test]
    fn a_rekey_moves_notifications_to_the_new_did_and_forgets_the_old_keys_claims() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let input = || NotificationInput {
            description: "a notification".into(),
            app_name: "app".into(),
            app_url: "https://app.test".into(),
            app_icon_path: String::new(),
            trigger: "SELECT 1".into(),
            perspective_ids: vec![],
            webhook_url: "https://webhook.test".into(),
            webhook_auth: "auth".into(),
        };
        db.add_notification(input(), "did:key:old", true).unwrap();
        db.add_notification(input(), "did:key:user", true).unwrap();
        let join = |offer: &str, agent: Option<&str>| JoinRow {
            offer_id: offer.into(),
            scid: "scid".into(),
            claimed_at: 1,
            accept: crate::db::JoinAccept::NotNeeded,
            agent: agent.map(String::from),
        };
        db.add_join(&join("offer", None)).unwrap();
        db.add_join(&join("users", Some("did:key:user"))).unwrap();

        assert_eq!(
            db.move_notification_owner("did:key:old", "did:key:new")
                .unwrap(),
            1
        );
        let owners: Vec<String> = db
            .get_notifications()
            .unwrap()
            .into_iter()
            .map(|n| n.owner_did)
            .collect();
        assert!(owners.contains(&"did:key:new".to_string()), "{owners:?}");
        assert!(owners.contains(&"did:key:user".to_string()), "{owners:?}");
        assert!(!owners.contains(&"did:key:old".to_string()), "{owners:?}");

        assert_eq!(db.clear_joins().unwrap(), 1);
        assert_eq!(db.join("offer").unwrap(), None);
        assert_eq!(
            db.join("users").unwrap(),
            Some(join("users", Some("did:key:user")))
        );
    }

    /// An update that read the notification before a re-key does not write the retired owner
    /// back: the owner moves only with the re-key.
    #[test]
    fn an_update_keeps_the_owner_a_rekey_moved() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let id = db
            .add_notification(
                NotificationInput {
                    description: "a notification".into(),
                    app_name: "app".into(),
                    app_url: "https://app.test".into(),
                    app_icon_path: String::new(),
                    trigger: "SELECT 1".into(),
                    perspective_ids: vec![],
                    webhook_url: "https://webhook.test".into(),
                    webhook_auth: "auth".into(),
                },
                "did:key:old",
                true,
            )
            .unwrap();
        let read_before = db.get_notification(id.clone()).unwrap().unwrap();
        db.move_notification_owner("did:key:old", "did:key:new")
            .unwrap();

        let mut update = read_before;
        update.description = "edited".into();
        db.update_notification(id.clone(), &update).unwrap();

        let stored = db.get_notification(id).unwrap().unwrap();
        assert_eq!(stored.description, "edited");
        assert_eq!(stored.owner_did, "did:key:new");
    }

    /// The tasks, AI sessions (with their messages), compute log and payment requests of the
    /// old DID answer to the new one; the main agent's rows (`NULL` owner) and another
    /// agent's stay.
    #[test]
    fn a_rekey_moves_tasks_ai_sessions_and_billing_rows_to_the_new_did() {
        use crate::agent::capabilities::Capability;
        use crate::ai_sessions::types::AiSession;
        let db = Ad4mDb::new(":memory:").unwrap();
        let task = |owner: Option<&str>| {
            db.add_task("t".into(), "m".into(), "p".into(), vec![], None, owner)
                .unwrap()
        };
        let (old_task, main_task, other_task) = (
            task(Some("did:key:old")),
            task(None),
            task(Some("did:key:user")),
        );
        let session = |id: &str, owner: Option<&str>| AiSession {
            id: id.into(),
            owner_did: owner.map(str::to_string),
            title: id.into(),
            model: None,
            default_perspective: None,
            library_perspective: None,
            capabilities: Vec::<Capability>::new(),
            created_at: "2026-01-01T00:00:00Z".into(),
            updated_at: "2026-01-01T00:00:00Z".into(),
        };
        db.create_ai_session(&session("old", Some("did:key:old")))
            .unwrap();
        db.create_ai_session(&session("main", None)).unwrap();
        db.create_ai_session(&session("user", Some("did:key:user")))
            .unwrap();
        db.insert_compute_log("did:key:old", "prompt", None, 1.0, 9.0)
            .unwrap();
        db.create_payment_request("did:key:old", "5", "uhCkkold")
            .unwrap();

        assert_eq!(
            db.move_agent_owned_rows("did:key:old", "did:key:new")
                .unwrap(),
            4
        );

        let tasks = |owner: Option<&str>| -> Vec<String> {
            db.get_tasks_owned_by(owner)
                .unwrap()
                .into_iter()
                .map(|t| t.task_id)
                .collect()
        };
        assert_eq!(tasks(Some("did:key:new")), vec![old_task.clone()]);
        assert!(tasks(Some("did:key:old")).is_empty());
        assert_eq!(tasks(None), vec![main_task]);
        assert_eq!(tasks(Some("did:key:user")), vec![other_task]);
        let ids = |owner: Option<&str>| -> Vec<String> {
            db.list_ai_sessions(owner)
                .unwrap()
                .into_iter()
                .map(|s| s.id)
                .collect()
        };
        assert_eq!(ids(Some("did:key:new")), vec!["old".to_string()]);
        assert!(ids(Some("did:key:old")).is_empty());
        assert_eq!(ids(None), vec!["main".to_string()]);
        assert_eq!(ids(Some("did:key:user")), vec!["user".to_string()]);
        assert_eq!(
            db.get_compute_log("did:key:new", None, 10).unwrap().len(),
            1
        );
        assert!(db
            .get_compute_log("did:key:old", None, 10)
            .unwrap()
            .is_empty());
        let payers: Vec<String> = db
            .get_pending_payment_requests()
            .unwrap()
            .into_iter()
            .map(|p| p.agent_did)
            .collect();
        assert_eq!(payers, vec!["did:key:new".to_string()]);
    }

    #[test]
    fn a_rekey_moves_the_flow_bookkeeping_to_the_new_did() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.record_flow_replica_pass("p", "did:key:old", "i", Some("open"), &["x".into()], "t")
            .unwrap();
        db.seed_flow_replica_state("p", "did:key:user", "i")
            .unwrap();

        assert_eq!(db.move_flow_rows("did:key:old", "did:key:new").unwrap(), 2);
        let state = db.get_flow_replica_state("p", "did:key:new", "i").unwrap();
        assert_eq!(state.unwrap().current_state.as_deref(), Some("open"));
        assert_eq!(
            db.get_flow_fired_for_instances("p", "did:key:new", &["i".to_string()])
                .unwrap(),
            vec![vec!["x".to_string()]]
        );
        assert!(db
            .get_flow_replica_state("p", "did:key:old", "i")
            .unwrap()
            .is_none());
        assert!(db
            .get_flow_replica_state("p", "did:key:user", "i")
            .unwrap()
            .is_some());
    }

    /// A row the new DID wrote after the key change, beside the old DID's: the newer one stays
    /// and the old one goes, so the next re-key (both retired, the old one first) does not
    /// carry the stale row over the newer one.
    #[test]
    fn a_rekey_drops_an_old_row_the_new_did_wrote_again() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.record_flow_replica_pass("p", "did:key:old", "i", Some("stale"), &["a".into()], "t")
            .unwrap();
        db.record_flow_replica_pass("p", "did:key:new", "i", Some("fresh"), &["a".into()], "t")
            .unwrap();
        assert_eq!(db.move_flow_rows("did:key:old", "did:key:new").unwrap(), 0);
        assert!(db
            .get_flow_replica_state("p", "did:key:old", "i")
            .unwrap()
            .is_none());
        assert_eq!(
            db.get_flow_fired_for_instances("p", "did:key:new", &["i".to_string()])
                .unwrap(),
            vec![vec!["a".to_string()]]
        );
        // The next re-key: every retired DID moves to the newer one, the old one first.
        db.move_flow_rows("did:key:old", "did:key:newer").unwrap();
        db.move_flow_rows("did:key:new", "did:key:newer").unwrap();
        let state = db
            .get_flow_replica_state("p", "did:key:newer", "i")
            .unwrap()
            .and_then(|row| row.current_state);
        assert_eq!(state.as_deref(), Some("fresh"));
    }
}
