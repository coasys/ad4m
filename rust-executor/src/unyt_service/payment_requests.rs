//! Reconcile durable hosting intents against the cell's own proposal history.
use super::*;

// true: creator is running; false: its reply was ambiguous. A missing reply may
// still commit later, so only a new process may disprove it with a complete walk.
static CREATORS: std::sync::Mutex<BTreeMap<String, bool>> = std::sync::Mutex::new(BTreeMap::new());

pub(crate) struct IntentClaim {
    key: String,
    remove: bool,
}
impl IntentClaim {
    pub(crate) fn complete(&mut self) {
        self.remove = true;
    }
    pub(crate) fn ambiguous(&mut self) {
        CREATORS.lock().unwrap().insert(self.key.clone(), false);
        self.remove = false;
    }
}
impl Drop for IntentClaim {
    fn drop(&mut self) {
        let mut creators = CREATORS.lock().unwrap();
        if self.remove {
            creators.remove(&self.key);
        } else {
            creators.insert(self.key.clone(), false);
        }
    }
}

/// Registry and reservation share an ordering: reconciliation never observes a fresh
/// row before its creator is registered, even when requests use different Tokio threads.
pub(crate) fn reserve(
    did: &str,
    amount: &str,
    cell: &str,
) -> crate::db::Ad4mDbResult<(String, bool, Option<IntentClaim>)> {
    let mut creators = CREATORS.lock().unwrap();
    let db = crate::db_backend::db_backend();
    let (key, fresh) = db.reserve_payment_request(did, amount)?;
    let claim = if fresh {
        // Unbound until this succeeds, which keeps the intent conservative.
        db.bind_payment_intent_cell(&key, cell)?;
        creators.insert(key.clone(), true);
        Some(IntentClaim {
            key: key.clone(),
            remove: false,
        })
    } else {
        None
    };
    Ok((key, fresh, claim))
}

/// Fail before reserving an identity when the host cannot dispatch a proposal yet. Returns
/// the exact cell the proposal must be dispatched on; the intent is bound to its identity.
pub(crate) async fn prepare() -> Result<holochain::prelude::CellId, AnyError> {
    running_holochain_service().await?;
    ensure_installed().await?;
    let cell = live_alliance_cell().await?;
    resolve_hf_unit_index_for(&cell.dna_hash().to_string()).await?;
    Ok(cell)
}

/// The cell an intent is dispatched on: its DNA and the agent key that authors
/// its proposals. A replacement of either makes a different cell.
fn cell_identity(dna: &str, agent: &str) -> String {
    format!("{dna}/{agent}")
}

/// [`cell_identity`] of a cell the conductor runs.
pub(crate) fn cell_identity_of(cell: &holochain::prelude::CellId) -> String {
    cell_identity(
        &cell.dna_hash().to_string(),
        &cell.agent_pubkey().to_string(),
    )
}

pub(crate) fn is_intent(hash: &str) -> bool {
    hash.starts_with("hosting-intent:")
}

pub(crate) fn intent_note(intent: &str, did: &str, amount: &str) -> String {
    format!("AD4M hosting top-up: {amount} HF for {did} [{intent}]")
}

/// The note's random identity was durable before dispatch. Only a proposal authored
/// by this cell can attach it: an incoming counterparty cannot spoof our recovery note.
fn proposal_in<'a>(tx: &'a JsonValue, creator: &str, note: &str) -> Option<&'a str> {
    if tx.get("tx_type").and_then(JsonValue::as_str) == Some("Proposal")
        && tx.get("creator").and_then(JsonValue::as_str) == Some(creator)
        && tx
            .pointer("/details/Proposal/payload/SimpleNote")
            .and_then(JsonValue::as_str)
            == Some(note)
    {
        return tx.get("id").and_then(JsonValue::as_str);
    }
    tx.get("history")
        .and_then(JsonValue::as_array)
        .and_then(|history| history.iter().find_map(|tx| proposal_in(tx, creator, note)))
}

pub(super) async fn reconcile_intents() {
    // Active creators are excluded before the snapshot; uncertain replies remain
    // protected until recovery finds their note or this process restarts.
    let db = crate::db_backend::db_backend();
    let intents = match db.get_pending_payment_requests() {
        Ok(rows) => rows
            .into_iter()
            .filter(|r| {
                r.proposal_action_hash.as_deref().is_some_and(|key| {
                    is_intent(key) && CREATORS.lock().unwrap().get(key) != Some(&true)
                })
            })
            .collect::<Vec<_>>(),
        Err(e) => {
            warn!("Cannot list hosting payment intents: {e}");
            return;
        }
    };
    if intents.is_empty() {
        return;
    }
    let Some(network) = live_alliance_dna_hash().await else {
        return;
    };
    let generation = replacement_generation();
    let result = async {
        let creator = get_or_create_agent_key().await?;
        reconcile_with(
            intents,
            &creator,
            &cell_identity(&network, &creator),
            |boundary| async move {
                let pagination = Pagination {
                    high_boundary: boundary,
                    per_page: 100,
                };
                call_zome_read("get_history", Some(encode_payload(&pagination)?)).await
            },
            || ensure_live_cell_unchanged(&network, generation),
        )
        .await
    }
    .await;
    if let Err(e) = result {
        warn!("Hosting payment intent reconciliation deferred: {e}");
    }
}

// No proposal is ever recreated here, including when a dispatch failed ambiguously.
// A complete walk of the intent's own cell can release a stale intent after restart; active or ambiguous
// creators in this process must remain recoverable even if a snapshot has no note.
async fn reconcile_with<F, Fut, C, Check>(
    mut intents: Vec<crate::db::PaymentRequest>,
    creator: &str,
    cell: &str,
    mut history: F,
    mut check: C,
) -> Result<(), AnyError>
where
    F: FnMut(Option<u64>) -> Fut,
    Fut: std::future::Future<Output = Result<JsonValue, AnyError>>,
    C: FnMut() -> Check,
    Check: std::future::Future<Output = Result<(), AnyError>>,
{
    let mut boundary = None;
    loop {
        let page = history(boundary).await?;
        check().await?;
        let items = page
            .get("items")
            .and_then(JsonValue::as_array)
            .ok_or_else(|| anyhow!("Invalid Unyt history page"))?;
        let mut pending = Vec::new();
        for intent in intents {
            let key = intent
                .proposal_action_hash
                .as_deref()
                .ok_or_else(|| anyhow!("Missing hosting intent identity"))?;
            let note = intent_note(key, &intent.agent_did, &intent.amount_hot);
            if let Some(hash) = items.iter().find_map(|tx| proposal_in(tx, creator, &note)) {
                // Compare-and-swap prevents a concurrent restore or reconciler from
                // attaching this proposal to a different or already invalidated row.
                crate::db_backend::db_backend().attach_payment_proposal(key, hash)?;
                CREATORS.lock().unwrap().remove(key);
            } else {
                pending.push(intent);
            }
        }
        intents = pending;
        if intents.is_empty() {
            return Ok(());
        }
        if page.get("end_of_chain").and_then(JsonValue::as_bool) == Some(true) {
            let creators = CREATORS.lock().unwrap();
            for intent in intents {
                let key = intent
                    .proposal_action_hash
                    .as_deref()
                    .ok_or_else(|| anyhow!("Missing hosting intent identity"))?;
                // An intent bound to another cell, or to none, is not disproved by
                // this cell's history: it stays pending.
                let bound = crate::db_backend::db_backend().payment_intent_cell(key)?;
                if !creators.contains_key(key) && bound.as_deref() == Some(cell) {
                    crate::db_backend::db_backend().reject_payment_request(key)?;
                }
            }
            return Ok(());
        }
        let next = page
            .get("low_boundary")
            .and_then(JsonValue::as_u64)
            .ok_or_else(|| anyhow!("Missing Unyt history boundary"))?;
        if boundary.is_some_and(|previous| next >= previous) {
            return Err(anyhow!("Unyt history did not advance"));
        }
        boundary = Some(next);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::Ad4mDb;
    use serde_json::json;

    #[tokio::test]
    async fn complete_history_releases_only_disproved_stale_intents() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let did = format!("did:key:stale-{}", uuid::Uuid::new_v4());
        let (stale, _) = db.reserve_payment_request(&did, "7").unwrap();
        db.bind_payment_intent_cell(&stale, "dna/cell").unwrap();
        let row = db.get_payment_request_by_hash(&stale).unwrap().unwrap();
        // Failed/incomplete walks are not evidence of absence.
        assert!(reconcile_with(
            vec![row.clone()],
            "cell",
            "dna/cell",
            |_| async { Err(anyhow!("history timeout")) },
            || async { Ok(()) }
        )
        .await
        .is_err());
        assert_eq!(
            db.get_payment_request_by_hash(&stale)
                .unwrap()
                .unwrap()
                .status,
            "pending"
        );
        reconcile_with(
            vec![row],
            "cell",
            "dna/cell",
            |_| async { Ok(serde_json::json!({"items":[],"end_of_chain":true})) },
            || async { Ok(()) },
        )
        .await
        .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash(&stale)
                .unwrap()
                .unwrap()
                .status,
            "rejected"
        );
        assert!(db.reserve_payment_request(&did, "7.0").unwrap().1);

        let (active, _, mut claim) = reserve(&did, "8", "dna/cell").unwrap();
        let row = db.get_payment_request_by_hash(&active).unwrap().unwrap();
        reconcile_with(
            vec![row.clone()],
            "cell",
            "dna/cell",
            |_| async { Ok(serde_json::json!({"items":[],"end_of_chain":true})) },
            || async { Ok(()) },
        )
        .await
        .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash(&active)
                .unwrap()
                .unwrap()
                .status,
            "pending"
        );
        claim.as_mut().unwrap().ambiguous();
        drop(claim);
        reconcile_with(
            vec![row],
            "cell",
            "dna/cell",
            |_| async { Ok(serde_json::json!({"items":[],"end_of_chain":true})) },
            || async { Ok(()) },
        )
        .await
        .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash(&active)
                .unwrap()
                .unwrap()
                .status,
            "pending"
        );
        CREATORS.lock().unwrap().remove(&active);
    }

    async fn walk_empty(cell: &str, row: crate::db::PaymentRequest) {
        reconcile_with(
            vec![row],
            "creator",
            cell,
            |_| async { Ok(json!({"items":[],"end_of_chain":true})) },
            || async { Ok(()) },
        )
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn absence_disproves_only_an_intent_of_the_walked_cell() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let did = format!("did:key:bound-{}", uuid::Uuid::new_v4());
        let status = |key: &str| db.get_payment_request_by_hash(key).unwrap().unwrap().status;
        // Dispatched on cell A, then the conductor runs cell B (another DNA, or the same
        // DNA with a new agent key) whose complete history is empty and holds no creator.
        for (amount, replaced) in [("1", "dnaB/agent"), ("2", "dnaA/agentB")] {
            let (key, _) = db.reserve_payment_request(&did, amount).unwrap();
            db.bind_payment_intent_cell(&key, "dnaA/agent").unwrap();
            let row = db.get_payment_request_by_hash(&key).unwrap().unwrap();
            walk_empty(replaced, row.clone()).await;
            assert_eq!(status(&key), "pending");
            // The reservation holds: the same amount is not reserved a second time.
            assert_eq!(
                db.reserve_payment_request(&did, amount).unwrap(),
                (key.clone(), false)
            );
            // The walk of its own cell still disproves it.
            walk_empty("dnaA/agent", row).await;
            assert_eq!(status(&key), "rejected");
            assert!(db.payment_intent_cell(&key).unwrap().is_none());
        }
        // An intent with no recorded cell is never disproved by absence.
        let (unbound, _) = db.reserve_payment_request(&did, "3").unwrap();
        let row = db.get_payment_request_by_hash(&unbound).unwrap().unwrap();
        walk_empty("dnaA/agent", row).await;
        assert_eq!(status(&unbound), "pending");
    }

    fn cell(dna: u8, agent: u8) -> holochain::prelude::CellId {
        holochain::prelude::CellId::new(
            holochain::prelude::DnaHash::from_raw_32(vec![dna; 32]),
            holochain::prelude::AgentPubKey::from_raw_32(vec![agent; 32]),
        )
    }

    #[test]
    fn dispatch_refuses_any_cell_but_the_prepared_one() {
        let a = cell(1, 1);
        ensure_proposal_cell(&a, &cell(1, 1)).unwrap();
        for live in [cell(2, 1), cell(1, 2)] {
            let error = ensure_proposal_cell(&a, &live).unwrap_err();
            assert!(proposal_definitely_rejected(&error), "{error}");
        }
        assert!(proposal_definitely_rejected(&anyhow!(
            "Unyt cell changed before dispatch; no zome call was sent, retry on the current cell"
        )));
    }

    #[tokio::test]
    async fn proposal_made_on_a_survives_replacement_to_b_and_back() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let did = format!("did:key:aba-{}", uuid::Uuid::new_v4());
        let (a, b) = (cell(1, 1), cell(2, 1));
        // The proposal was created on A (the cell the intent is bound to); attaching its
        // hash failed and the process restarted. The conductor ran B, then A again.
        let (key, fresh, claim) = reserve(&did, "6", &cell_identity_of(&a)).unwrap();
        assert!(fresh);
        drop(claim);
        CREATORS.lock().unwrap().remove(&key);
        let row = db.get_payment_request_by_hash(&key).unwrap().unwrap();
        let note = intent_note(&key, &did, "6");
        let creator = a.agent_pubkey().to_string();
        let a_history = json!({"items":[{"id":"made-on-a","tx_type":"Proposal","creator":creator,"details":{"Proposal":{"payload":{"SimpleNote":note}}}}],"end_of_chain":true});
        // B's complete history has no note: the row stays.
        reconcile_with(
            vec![row.clone()],
            &creator,
            &cell_identity_of(&b),
            |_| async { Ok(json!({"items":[],"end_of_chain":true})) },
            || async { Ok(()) },
        )
        .await
        .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash(&key)
                .unwrap()
                .unwrap()
                .status,
            "pending"
        );
        // Back on A, its history holds the note: the proposal is attached, not rejected.
        reconcile_with(
            vec![row],
            &creator,
            &cell_identity_of(&a),
            |_| {
                let page = a_history.clone();
                async move { Ok(page) }
            },
            || async { Ok(()) },
        )
        .await
        .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash("made-on-a")
                .unwrap()
                .unwrap()
                .status,
            "pending"
        );
    }

    #[tokio::test]
    async fn history_recovers_original_proposal_after_attachment_failure_and_settles_once() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let did = format!("did:key:recover-{}", uuid::Uuid::new_v4());
        db.add_user(&did, None, None).unwrap();
        let (key, fresh) = db.reserve_payment_request(&did, "3.25").unwrap();
        assert!(fresh);
        let request = db.get_payment_request_by_hash(&key).unwrap().unwrap();
        // Force the attachment to fail without changing the durable reservation.
        Ad4mDb::with_global_instance(|db| db.fail_hosting_attachment(true));
        assert!(db
            .attach_payment_proposal(&key, "recovered-proposal")
            .is_err());
        Ad4mDb::with_global_instance(|db| db.fail_hosting_attachment(false));
        assert_eq!(
            db.reserve_payment_request(&did, "3.25").unwrap(),
            (key.clone(), false)
        );
        let note = intent_note(&key, &did, "3.25");
        let mut pages = 0;
        reconcile_with(vec![request], "local-cell", "dna/local-cell", |boundary| {
            pages += 1;
            let page = if boundary.is_none() {
                json!({"items":[{"id":"spoof","tx_type":"Proposal","creator":"other-cell","details":{"Proposal":{"payload":{"SimpleNote":note}}}}],"low_boundary":10,"end_of_chain":false})
            } else {
                assert_eq!(boundary, Some(10));
                json!({"items":[{"history":[{"id":"recovered-proposal","tx_type":"Proposal","creator":"local-cell","details":{"Proposal":{"payload":{"SimpleNote":note}}}}]}],"end_of_chain":true})
            };
            async move { Ok(page) }
        }, || async { Ok(()) }).await.unwrap();
        assert_eq!(pages, 2);
        assert!(db.get_payment_request_by_hash(&key).unwrap().is_none());
        assert!(db.get_payment_request_by_hash("spoof").unwrap().is_none());
        let row = db
            .get_payment_request_by_hash("recovered-proposal")
            .unwrap()
            .unwrap();
        assert_eq!(row.agent_did, did);
        db.record_unyt_settlement("test-net:recovered-proposal", "test-net", "{}")
            .unwrap();
        db.set_agent_credits(&did, 0.0).unwrap();
        for _ in 0..2 {
            db.settle_incoming_payment(
                "test-net:recovered-proposal",
                &did,
                3.25,
                Some("recovered-proposal"),
            )
            .unwrap();
        }
        assert_eq!(db.get_agent_credits(&did).unwrap(), 3.25);
        assert_eq!(
            db.get_payment_request_by_hash("recovered-proposal")
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );
    }
}
