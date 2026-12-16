//! Reconcile durable hosting intents against the cell's own proposal history.
use super::*;

/// Fail before reserving an identity when the host cannot dispatch a proposal yet.
pub(crate) async fn prepare() -> Result<(), AnyError> {
    running_holochain_service().await?;
    ensure_installed().await?;
    let cell = live_alliance_cell().await?;
    resolve_hf_unit_index_for(&cell.dna_hash().to_string()).await?;
    Ok(())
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
    let db = crate::db_backend::db_backend();
    let intents = match db.get_pending_payment_requests() {
        Ok(rows) => rows
            .into_iter()
            .filter(|r| r.proposal_action_hash.as_deref().is_some_and(is_intent))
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
            |boundary| get_history(boundary, 100),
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
// A missing history item leaves the intent pending rather than risking a second debit.
async fn reconcile_with<F, Fut, C, Check>(
    mut intents: Vec<crate::db::PaymentRequest>,
    creator: &str,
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
            } else {
                pending.push(intent);
            }
        }
        intents = pending;
        if intents.is_empty() || page.get("end_of_chain").and_then(JsonValue::as_bool) == Some(true)
        {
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
    async fn history_recovers_original_proposal_after_attachment_failure_and_settles_once() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let did = format!("did:key:recover-{}", uuid::Uuid::new_v4());
        let username = format!("recover-{}", uuid::Uuid::new_v4());
        db.add_user(&username, &did, "hash").unwrap();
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
        reconcile_with(vec![request], "local-cell", |boundary| {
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
        db.set_user_credits(&username, 0.0).unwrap();
        for _ in 0..2 {
            db.settle_incoming_payment_for_did(
                "test-net:recovered-proposal",
                &did,
                3.25,
                Some("recovered-proposal"),
            )
            .unwrap();
        }
        assert_eq!(db.get_user_credits(&username).unwrap(), 3.25);
        assert_eq!(
            db.get_payment_request_by_hash("recovered-proposal")
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );
    }
}
