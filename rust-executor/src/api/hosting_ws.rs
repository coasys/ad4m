//! Hosting WS-native handlers.

use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::*;
use crate::types::RequestContext;

use super::guards::Guard;
use super::types::*;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};

async fn get_hosting_info(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let global_free = crate::db_backend::db_backend()
        .get_free_hosting_enabled()
        .unwrap_or(true);
    // The account of the session's managed agent, addressed by its DID. The email is optional
    // data on it: an account made with a device key has none.
    let account = ctx.user_did().and_then(|did| {
        crate::db_backend::db_backend()
            .get_user_by_did(did)
            .ok()
            .flatten()
    });
    let user_info = if let Some(account) = account {
        let did = account.did.clone();
        let credits = crate::db_backend::db_backend().get_agent_credits(&did).ok();
        let hot_wallet_address = crate::db_backend::db_backend()
            .get_agent_hot_wallet(&did)
            .ok()
            .flatten();
        let free_access = if global_free {
            true
        } else {
            crate::billing::account_is_free(&did).unwrap_or(false)
        };
        Some(HostingInfoUser {
            did,
            email: account.email,
            credits,
            hot_wallet_address,
            free_access,
        })
    } else {
        None
    };

    let rates = crate::db_backend::db_backend().get_host_rates().ok();

    let (dna_hash, build_version) = crate::unyt_service::version_info();
    let version = HostingVersionInfo {
        dna_hash,
        build_version,
    };

    Ok(serde_json::to_value(HostingInfoResult {
        user_info,
        rates,
        version,
    })?)
}

async fn get_hosting_wallet(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let balance = match crate::unyt_service::get_ledger().await {
        Ok(ledger) => Some(ledger),
        Err(e) => {
            log::warn!("Failed to get hot wallet balance: {}", e);
            None
        }
    };

    let pubkey = crate::unyt_service::get_or_create_agent_key().await.ok();

    Ok(serde_json::to_value(HostingWalletResult {
        balance,
        pubkey,
    })?)
}

async fn get_hosting_wallet_history(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let history = crate::unyt_service::get_history(None, 50)
        .await
        .map_err(|e| {
            if e.is::<crate::unyt_service::HolochainNotRunning>() {
                WsRpcError {
                    data: None,
                    code: 503,
                    message: e.to_string(),
                }
            } else {
                WsRpcError::internal(e.to_string())
            }
        })?;

    Ok(history)
}

struct ProposalFailure {
    error: WsRpcError,
    definite: bool,
}

impl From<WsRpcError> for ProposalFailure {
    fn from(error: WsRpcError) -> Self {
        Self {
            error,
            definite: false,
        }
    }
}

async fn request_payment(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    request_payment_prepared_with(
        params,
        ctx,
        || async {
            crate::unyt_service::payment_requests::prepare()
                .await
                .map_err(|e| WsRpcError::internal(crate::unyt_service::proposal_error_message(&e)))
        },
        |cell, amount, wallet, note| async move {
            crate::unyt_service::create_proposal(cell, &amount, &wallet, Some(&note))
                .await
                .map_err(|e| proposal_failure(&e))
        },
        |intent, hash| crate::db_backend::db_backend().attach_payment_proposal(intent, hash),
    )
    .await
}

fn proposal_failure(e: &deno_core::anyhow::Error) -> ProposalFailure {
    ProposalFailure {
        definite: crate::unyt_service::proposal_definitely_rejected(e),
        error: WsRpcError::internal(crate::unyt_service::proposal_error_message(e)),
    }
}

#[cfg(test)]
fn test_cell(dna: u8, agent: u8) -> holochain::prelude::CellId {
    holochain::prelude::CellId::new(
        holochain::prelude::DnaHash::from_raw_32(vec![dna; 32]),
        holochain::prelude::AgentPubKey::from_raw_32(vec![agent; 32]),
    )
}

// Keep the external calls replaceable in tests; validation and durable tracking are the
// same path as the real handler, not a second implementation of the payment flow.
#[cfg(test)]
async fn request_payment_with<F, Fut, T>(
    params: Value,
    ctx: Arc<RequestContext>,
    create_proposal: F,
    track_request: T,
) -> Result<Value, WsRpcError>
where
    F: FnOnce(String, String, String) -> Fut + Send + 'static,
    Fut: std::future::Future<Output = Result<String, WsRpcError>> + Send + 'static,
    T: FnOnce(&str, &str) -> crate::db::Ad4mDbResult<()> + Send + 'static,
{
    request_payment_prepared_with(
        params,
        ctx,
        || async { Ok(test_cell(1, 1)) },
        |_, amount, wallet, note| async move {
            create_proposal(amount, wallet, note)
                .await
                .map_err(ProposalFailure::from)
        },
        track_request,
    )
    .await
}

async fn request_payment_prepared_with<P, Prep, F, Fut, T>(
    params: Value,
    ctx: Arc<RequestContext>,
    prepare: P,
    create_proposal: F,
    track_request: T,
) -> Result<Value, WsRpcError>
where
    P: FnOnce() -> Prep,
    Prep: std::future::Future<Output = Result<holochain::prelude::CellId, WsRpcError>>,
    F: FnOnce(holochain::prelude::CellId, String, String, String) -> Fut + Send + 'static,
    Fut: std::future::Future<Output = Result<String, ProposalFailure>> + Send + 'static,
    T: FnOnce(&str, &str) -> crate::db::Ad4mDbResult<()> + Send + 'static,
{
    let body: RequestPaymentRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let db = crate::db_backend::db_backend();
    if db
        .get_free_hosting_enabled()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
    {
        return Err(WsRpcError::bad_request(
            "Payments are disabled — this host is configured for free access.",
        ));
    }
    let did = ctx.user_did().ok_or_else(|| {
        WsRpcError::forbidden("Payment requests require multi-user authentication")
    })?;
    let amount = body.amount_hot.trim();
    if !crate::unyt_service::is_positive_decimal_amount(amount) {
        return Err(WsRpcError::bad_request(
            "amountHOT must be a positive decimal number, like 12 or 0.5",
        ));
    }
    let wallet = db
        .get_agent_hot_wallet(did)
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .map(|address| address.trim().to_string())
        .filter(|address| !address.is_empty())
        .ok_or_else(|| {
            WsRpcError::bad_request("Set your HoloFuel wallet address before requesting a payment.")
        })?;
    check_wallet_address(&wallet)?;
    // The note goes to the counterparty and the network: it names the DID (public on the
    // network anyway), never the user's email.
    // Definite pre-dispatch failures (offline, not joined, or syncing) create no intent.
    let cell = prepare().await?;
    let identity = crate::unyt_service::payment_requests::cell_identity_of(&cell);
    let amount = crate::unyt_service::normalize_payment_amount(amount).expect("validated amount");
    let did = did.to_string();
    // The durable intent predates dispatch. A retry reuses an outstanding request,
    // including one whose proposal exists but whose hash has not yet been attached.
    let (intent, fresh, mut claim) =
        crate::unyt_service::payment_requests::reserve(&did, &amount, &identity)
            .map_err(|e| WsRpcError::internal(format!("Failed to reserve payment request: {e}")))?;
    if !fresh {
        if crate::unyt_service::payment_requests::is_intent(&intent) {
            return Err(WsRpcError::internal("Your payment request is still being reconciled. Try again later; no additional proposal was created."));
        }
        return Ok(serde_json::to_value(HostingRequestPaymentResult {
            success: true,
            amount_hot: amount,
        })?);
    }
    let note = crate::unyt_service::payment_requests::intent_note(&intent, &did, &amount);
    // After authorized dispatch this task, not the cancellable RPC future, owns both
    // creation and attachment. The intent remains recoverable even if attachment fails.
    tokio::spawn(async move {
        let result = async {
            let hash = match create_proposal(cell, amount.clone(), wallet, note).await {
                Ok(hash) => hash,
                Err(failure) => {
                    if failure.definite {
                        if let Some(ref mut claim) = claim { claim.complete(); }
                        crate::db_backend::db_backend().reject_payment_request(&intent)
                            .map_err(|e| WsRpcError::internal(format!("Failed to release rejected payment intent: {e}")))?;
                    } else if let Some(ref mut claim) = claim {
                        claim.ambiguous();
                    }
                    return Err(failure.error);
                }
            };
            if let Some(ref mut claim) = claim { claim.complete(); }
            track_request(&intent, &hash).map_err(|e| WsRpcError::internal(format!(
                "Payment proposal created but failed to persist: {e}"
            )))?;
            Ok(serde_json::to_value(HostingRequestPaymentResult {
                success: true,
                amount_hot: amount,
            })?)
        }.await;
        if result.is_err() {
            log::error!("Hosting payment request did not finish; durable intent retained for reconciliation");
        }
        drop(claim);
        result
    }).await.map_err(|_| WsRpcError::internal("Hosting payment service task failed"))?
}

/// A HoloFuel wallet address is the owner's agent public key in base64 form. Anything else
/// makes the zome fail with an error no user can read, so it never gets stored or used.
fn check_wallet_address(address: &str) -> Result<(), WsRpcError> {
    holochain::prelude::AgentPubKey::try_from(address)
        .map(|_| ())
        .map_err(|_| WsRpcError::bad_request("That is not a HoloFuel wallet address."))
}

async fn set_hot_wallet(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SetHotWalletAddressRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let did = ctx
        .user_did()
        .ok_or_else(|| WsRpcError::forbidden("A hosted account is required"))?;

    // A blank address clears the wallet; anything else must be an agent key.
    if !body.address.trim().is_empty() {
        check_wallet_address(body.address.trim())?;
    }

    crate::db_backend::db_backend()
        .set_agent_hot_wallet(did, body.address.trim())
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

// ── Automatic payout ───────────────────────────────────────────────────────

use crate::hosting_payout::{self as payout, DbStore};

fn payout_err(e: String) -> WsRpcError {
    WsRpcError::bad_request(e)
}

async fn get_payout_config(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Ok(serde_json::to_value(
        payout::load_config(&DbStore).map_err(WsRpcError::internal)?,
    )?)
}

async fn set_payout_config(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    super::runtime_ws::require_admin_credential(&ctx)?;
    let body: payout::SetPayoutConfigParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let config = payout::change_config(
        &DbStore,
        &payout::UnytWallet,
        body,
        |a| check_wallet_address(a).is_ok(),
        chrono::Utc::now(),
    )
    .map_err(payout_err)?;
    Ok(serde_json::to_value(config)?)
}

async fn get_payout_status(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let status = payout::status(&DbStore, chrono::Utc::now()).map_err(WsRpcError::internal)?;
    Ok(serde_json::to_value(status)?)
}

async fn get_payout_log(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: payout::PayoutLogParams = if params.is_null() {
        Default::default()
    } else {
        serde_json::from_value(params)
            .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?
    };
    let offset = body.offset.unwrap_or(0) as usize;
    let limit = body.limit.unwrap_or(20).min(payout::LOG_CAP as u32) as usize;
    let page: Vec<_> = payout::load_log(&DbStore)
        .map_err(WsRpcError::internal)?
        .into_iter()
        .skip(offset)
        .take(limit)
        .collect();
    Ok(serde_json::to_value(page)?)
}

async fn payout_now(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    super::runtime_ws::require_admin_credential(&ctx)?;
    let config = payout::load_config(&DbStore).map_err(WsRpcError::internal)?;
    if config.address.is_none() {
        return Err(WsRpcError::bad_request("Set a payout address first."));
    }
    let entry = payout::pay_now(config)
        .await
        .map_err(WsRpcError::internal)?;
    Ok(serde_json::to_value(entry)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The executor's rates and version, and the caller's own record for a user session.
    map.method::<NoParams, HostingInfoResult>("hosting.info", get_hosting_info)
        .read()
        .guard(Guard::Cap(RUNTIME_HOSTING_READ_CAPABILITY.clone()));
    // The executor's own ledger: reading it can also create the executor's ledger key.
    map.method::<NoParams, HostingWalletResult>("hosting.wallet", get_hosting_wallet)
        .read()
        .guard(Guard::Executor(RUNTIME_HOSTING_READ_CAPABILITY.clone()));
    // The Unyt zome's `get_history` output, passed through unparsed.
    map.method::<NoParams, Value>("hosting.walletHistory", get_hosting_wallet_history)
        .read()
        .guard(Guard::Executor(RUNTIME_HOSTING_READ_CAPABILITY.clone()));
    // Requests a proposal in the caller's wallet; credit follows settlement, not creation.
    // Spends the user's HoloFuel, so it holds the hosting domain's UPDATE, as the resolver
    // did before it.
    map.method::<RequestPaymentRequest, HostingRequestPaymentResult>(
        "hosting.requestPayment",
        request_payment,
    )
    .guard(Guard::Cap(RUNTIME_HOSTING_UPDATE_CAPABILITY.clone()));
    // Sets the caller's own wallet address. The handler refuses a session without a user
    // (403): the operator and apps have no hosting record.
    map.method::<SetHotWalletAddressRequest, bool>("hosting.setHotWallet", set_hot_wallet)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // Automatic payout of the executor's HoloFuel to the host owner. Reads are the
    // operator's; changing the config and paying out move funds, so they also need the
    // admin credential (as `runtime.unytSendHot`).
    map.method::<NoParams, payout::PayoutConfig>("hosting.payoutConfig", get_payout_config)
        .read()
        .guard(Guard::Operator);
    map.method::<payout::SetPayoutConfigParams, payout::PayoutConfig>(
        "hosting.setPayoutConfig",
        set_payout_config,
    )
    .local_only()
    .guard(Guard::Operator);
    map.method::<NoParams, payout::PayoutStatus>("hosting.payoutStatus", get_payout_status)
        .read()
        .guard(Guard::Operator);
    map.method::<payout::PayoutLogParams, Vec<payout::PayoutLogEntry>>(
        "hosting.payoutLog",
        get_payout_log,
    )
    .read()
    .guard(Guard::Operator);
    map.method::<NoParams, payout::PayoutLogEntry>("hosting.payoutNow", payout_now)
        .long()
        .local_only()
        .guard(Guard::Operator);
}

// ── Contracts ───────────────────────────────────────────────────────────────

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostingInfoResult {
    /// `null` outside multi-user mode.
    pub user_info: Option<HostingInfoUser>,
    /// `[token, rate]` pairs; `null` when the rates cannot be read.
    pub rates: Option<Vec<(String, f64)>>,
    pub version: HostingVersionInfo,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostingInfoUser {
    /// The managed agent's DID: the key of every account record.
    pub did: String,
    /// `null` for an account made without an email.
    pub email: Option<String>,
    /// `null` when the credits cannot be read.
    pub credits: Option<f64>,
    pub hot_wallet_address: Option<String>,
    pub free_access: bool,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostingVersionInfo {
    /// The installed Unyt DNA version; `null` before installation.
    pub dna_hash: Option<String>,
    pub build_version: String,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostingWalletResult {
    /// The Unyt zome's `get_ledger` output (open JSON); `null` on failure.
    pub balance: Option<Value>,
    pub pubkey: Option<String>,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct HostingRequestPaymentResult {
    pub success: bool,
    #[serde(rename = "amountHOT")]
    pub amount_hot: String,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::Ad4mDb;
    use serde_json::json;

    // Serializes the tests that write global state: the free-hosting flag and the
    // membrane proof in the shared database, and the global Holochain service.
    static PAYMENT_TEST_LOCK: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

    /// Free hosting off while it lives: the flag is global state, restored on drop.
    struct PaidHosting {
        was_free: bool,
    }

    impl PaidHosting {
        fn on() -> Self {
            let db = crate::db_backend::db_backend();
            let was_free = db.get_free_hosting_enabled().unwrap();
            db.set_free_hosting_enabled(false).unwrap();
            Self { was_free }
        }
    }

    impl Drop for PaidHosting {
        fn drop(&mut self) {
            let _ = crate::db_backend::db_backend().set_free_hosting_enabled(self.was_free);
        }
    }

    fn payer_key() -> String {
        holochain::prelude::AgentPubKey::from_raw_32(vec![7; 32]).to_string()
    }

    /// A paying user's session plus the `PaidHosting` guard that keeps the flag's restore
    /// bound to the test's scope.
    fn payment_context() -> (Arc<RequestContext>, PaidHosting) {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let db = crate::db_backend::db_backend();
        let paid = PaidHosting::on();
        Ad4mDb::with_global_instance(|db| db.clear_hosting_test_requests());
        // An account without an email: payments are addressed by DID alone.
        if db
            .get_user_by_did("did:key:hosting-payment-test")
            .unwrap()
            .is_none()
        {
            db.add_user("did:key:hosting-payment-test", None, None)
                .unwrap();
        }
        db.set_agent_hot_wallet(
            "did:key:hosting-payment-test",
            &format!(" {} ", payer_key()),
        )
        .unwrap();
        (
            Arc::new(RequestContext::user_for_test(
                "did:key:hosting-payment-test",
                vec![RUNTIME_HOSTING_UPDATE_CAPABILITY.clone()],
            )),
            paid,
        )
    }

    async fn proposal_must_not_run(_: String, _: String, _: String) -> Result<String, WsRpcError> {
        panic!("validation must precede the zome call")
    }

    fn track_must_not_run(_: &str, _: &str) -> crate::db::Ad4mDbResult<()> {
        panic!("the tracking write follows a created proposal")
    }

    fn track_in_db(intent: &str, hash: &str) -> crate::db::Ad4mDbResult<()> {
        crate::db_backend::db_backend().attach_payment_proposal(intent, hash)
    }

    /// The dispatch the real closure makes, with a live cell the test controls: the same
    /// refusal (`ensure_proposal_cell`) and the same failure classification.
    async fn dispatch_on_live(
        live: &std::sync::Mutex<holochain::prelude::CellId>,
        dispatched_on: &std::sync::Mutex<Vec<holochain::prelude::CellId>>,
        cell: holochain::prelude::CellId,
    ) -> Result<String, ProposalFailure> {
        let live = live.lock().unwrap().clone();
        crate::unyt_service::ensure_proposal_cell(&cell, &live)
            .map_err(|e| proposal_failure(&e))?;
        dispatched_on.lock().unwrap().push(cell);
        Ok("cell-bound-proposal".to_string())
    }

    fn pending_intent_of(did: &str) -> Option<String> {
        crate::db_backend::db_backend()
            .get_pending_payment_requests()
            .unwrap()
            .into_iter()
            .find(|r| r.agent_did == did)
            .and_then(|r| r.proposal_action_hash)
    }

    #[tokio::test]
    async fn replacement_between_prepare_and_dispatch_refuses_and_releases_the_intent() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let did = "did:key:hosting-payment-test";
        let (a, b) = (test_cell(1, 1), test_cell(2, 1));
        let live = Arc::new(std::sync::Mutex::new(a.clone()));
        let dispatched_on = Arc::new(std::sync::Mutex::new(Vec::new()));
        let bound_at_dispatch = Arc::new(std::sync::Mutex::new(None));
        let err = request_payment_prepared_with(
            json!({"amountHOT":"4"}),
            ctx,
            {
                let (live, a) = (live.clone(), a.clone());
                move || async move {
                    // The conductor replaces the cell after prepare observed A.
                    *live.lock().unwrap() = b;
                    Ok(a)
                }
            },
            {
                let (live, dispatched_on, bound) = (
                    live.clone(),
                    dispatched_on.clone(),
                    bound_at_dispatch.clone(),
                );
                move |cell, _, _, _| async move {
                    let intent = pending_intent_of("did:key:hosting-payment-test").unwrap();
                    *bound.lock().unwrap() = crate::db_backend::db_backend()
                        .payment_intent_cell(&intent)
                        .unwrap();
                    dispatch_on_live(&live, &dispatched_on, cell).await
                }
            },
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert!(err.message.contains("could not create"), "{}", err.message);
        assert!(dispatched_on.lock().unwrap().is_empty(), "no proposal on B");
        assert_eq!(
            bound_at_dispatch.lock().unwrap().as_deref(),
            Some(crate::unyt_service::payment_requests::cell_identity_of(&a).as_str()),
            "the intent stayed bound to the prepared cell"
        );
        assert!(
            pending_intent_of(did).is_none(),
            "the refusal released the intent"
        );
    }

    #[tokio::test]
    async fn attachment_failure_leaves_the_intent_bound_to_the_cell_the_proposal_was_made_on() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let did = "did:key:hosting-payment-test";
        let a = test_cell(1, 1);
        let live = Arc::new(std::sync::Mutex::new(a.clone()));
        let dispatched_on = Arc::new(std::sync::Mutex::new(Vec::new()));
        let err =
            request_payment_prepared_with(
                json!({"amountHOT":"9"}),
                ctx,
                {
                    let a = a.clone();
                    move || async move { Ok(a) }
                },
                {
                    let (live, dispatched_on) = (live.clone(), dispatched_on.clone());
                    move |cell, _, _, _| async move {
                        dispatch_on_live(&live, &dispatched_on, cell).await
                    }
                },
                |_, _| Err(deno_core::anyhow::anyhow!("disk")),
            )
            .await
            .unwrap_err();
        assert!(err.message.contains("failed to persist"), "{}", err.message);
        let created_on = dispatched_on.lock().unwrap().clone();
        assert_eq!(created_on, vec![a]);
        let intent = pending_intent_of(did).expect("the intent stays for recovery");
        assert_eq!(
            crate::db_backend::db_backend()
                .payment_intent_cell(&intent)
                .unwrap()
                .as_deref(),
            Some(crate::unyt_service::payment_requests::cell_identity_of(&created_on[0]).as_str()),
            "the durable row names the cell of the created proposal"
        );
    }

    #[tokio::test]
    async fn payment_validation_refuses_free_host_missing_identity_invalid_amount_and_wallet() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let db = crate::db_backend::db_backend();
        db.set_free_hosting_enabled(true).unwrap();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx.clone(),
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert!(err.message.contains("free access"));
        db.set_free_hosting_enabled(false).unwrap();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            Arc::new(RequestContext::operator_for_test()),
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert_eq!(err.code, 403);
        for amount in [
            "",
            "oops",
            "0",
            "0.0",
            "-1",
            "NaN",
            "inf",
            "-inf",
            "1e999",
            "1e3",
            "1.",
            ".5",
            "1.2.3",
            "1,5",
            "0.123456789",
        ] {
            let err = request_payment_with(
                json!({"amountHOT":amount}),
                ctx.clone(),
                proposal_must_not_run,
                track_must_not_run,
            )
            .await
            .unwrap_err();
            assert!(err.message.contains("positive decimal"), "{}", err.message);
        }
        db.set_agent_hot_wallet("did:key:hosting-payment-test", " ")
            .unwrap();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx,
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert!(err.message.contains("wallet address"));
    }

    #[tokio::test]
    async fn payment_proposal_is_tracked_by_did_and_settles_exactly_once() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let result = request_payment_with(
            json!({"amountHOT":" 12.5 "}),
            ctx,
            |amount, wallet, note| async move {
                assert_eq!(amount, "12.5");
                assert_eq!(wallet, payer_key());
                assert!(note.contains("did:key:hosting-payment-test"));
                assert!(!note.contains("hosting-payment@test"));
                Ok("hosting-test-proposal".to_string())
            },
            track_in_db,
        )
        .await
        .unwrap();
        assert_eq!(result, json!({"success":true,"amountHOT":"12.5"}));
        let db = crate::db_backend::db_backend();
        let request = db
            .get_payment_request_by_hash("hosting-test-proposal")
            .unwrap()
            .unwrap();
        assert_eq!(request.agent_did, "did:key:hosting-payment-test");
        assert_eq!(request.amount_hot, "12.5");
        assert_eq!(request.status, "pending");
        db.set_agent_credits("did:key:hosting-payment-test", 0.0)
            .unwrap();
        db.record_unyt_settlement("test-net:hosting-test-proposal", "test-net", "{}")
            .unwrap();
        for _ in 0..2 {
            db.settle_incoming_payment(
                "test-net:hosting-test-proposal",
                &request.agent_did,
                12.5,
                Some("hosting-test-proposal"),
            )
            .unwrap();
        }
        assert_eq!(
            db.get_agent_credits("did:key:hosting-payment-test")
                .unwrap(),
            12.5
        );
        assert_eq!(
            db.get_payment_request_by_hash("hosting-test-proposal")
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );
    }

    #[tokio::test]
    async fn network_preparation_failure_creates_no_intent_or_proposal() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let err = request_payment_prepared_with(
            json!({"amountHOT":"6"}),
            ctx,
            || async { Err(WsRpcError::internal("host still syncing")) },
            |_, a, w, n| async move {
                proposal_must_not_run(a, w, n)
                    .await
                    .map_err(ProposalFailure::from)
            },
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert_eq!(err.message, "host still syncing");
        assert!(!crate::db_backend::db_backend()
            .get_pending_payment_requests()
            .unwrap()
            .iter()
            .any(|r| r.agent_did == "did:key:hosting-payment-test"));
    }

    #[tokio::test]
    async fn definite_proposal_refusal_releases_the_amount_for_retry() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let err = request_payment_prepared_with(
            json!({"amountHOT":"5.0"}),
            ctx.clone(),
            || async { Ok(test_cell(1, 1)) },
            |_, _, _, _| async {
                Err(ProposalFailure {
                    error: WsRpcError::internal("conductor rejected proposal"),
                    definite: true,
                })
            },
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert_eq!(err.message, "conductor rejected proposal");
        assert!(!crate::db_backend::db_backend()
            .get_pending_payment_requests()
            .unwrap()
            .iter()
            .any(|r| r.agent_did == "did:key:hosting-payment-test"));
        let result = request_payment_with(
            json!({"amountHOT":"005.000"}),
            ctx.clone(),
            |amount, _, note| async move {
                assert_eq!(amount, "5");
                assert!(note.starts_with("AD4M hosting top-up: 5 HF"));
                Ok("retry-after-rejection".into())
            },
            track_in_db,
        )
        .await
        .unwrap();
        assert_eq!(result, json!({"success":true,"amountHOT":"5"}));
        request_payment_with(
            json!({"amountHOT":"5.0"}),
            ctx,
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn wallet_storage_uses_the_same_trimmed_value_as_validation() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        set_hot_wallet(
            json!({"address":format!("  {} ", payer_key())}),
            ctx.clone(),
        )
        .await
        .unwrap();
        let db = crate::db_backend::db_backend();
        assert_eq!(
            db.get_agent_hot_wallet("did:key:hosting-payment-test")
                .unwrap(),
            Some(payer_key())
        );
        set_hot_wallet(json!({"address":"   "}), ctx).await.unwrap();
        assert_eq!(
            db.get_agent_hot_wallet("did:key:hosting-payment-test")
                .unwrap(),
            Some(String::new())
        );
    }

    #[tokio::test]
    async fn payment_proposal_failure_is_not_reported_as_success() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx,
            |_, _, _| async { Err(WsRpcError::internal("Unyt unavailable")) },
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert!(err.message.contains("Unyt unavailable"));
    }

    // A proposal that exists but whose tracking row never lands must not read as a
    // success: the settle path would never credit it.
    #[tokio::test]
    async fn payment_tracking_failure_is_reported_as_a_persist_failure() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx.clone(),
            |_, _, _| async { Ok("persist-test-proposal".to_string()) },
            |_, _| Err(deno_core::anyhow::anyhow!("disk is full")),
        )
        .await
        .unwrap_err();
        assert_eq!(
            err.message,
            "Payment proposal created but failed to persist: disk is full"
        );
        let pending = crate::db_backend::db_backend()
            .get_pending_payment_requests()
            .unwrap();
        assert!(pending
            .iter()
            .any(|r| r.agent_did == "did:key:hosting-payment-test"
                && r.proposal_action_hash
                    .as_deref()
                    .is_some_and(crate::unyt_service::payment_requests::is_intent)));
        let retry = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx,
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert!(retry.message.contains("still being reconciled"));
    }

    // The call spends the user's HoloFuel, so the guard is the hosting domain's UPDATE —
    // the capability the resolver held before it — not agent.update, which it briefly had.
    #[tokio::test]
    async fn explicit_rpc_cancel_after_dispatch_preserves_tracking_but_before_dispatch_does_not_create(
    ) {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        for cancel_after_dispatch in [false, true] {
            let (ctx, _paid) = payment_context();
            let dispatched = Arc::new(tokio::sync::Notify::new());
            let release = Arc::new(tokio::sync::Notify::new());
            let tracked = Arc::new(tokio::sync::Notify::new());
            let creates = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let mut map = HandlerMap::new();
            let (d, r, t, c) = (
                dispatched.clone(),
                release.clone(),
                tracked.clone(),
                creates.clone(),
            );
            map.method::<RequestPaymentRequest, HostingRequestPaymentResult>(
                "hosting.requestPayment",
                move |params, ctx| {
                    let (d, r, t, c) = (d.clone(), r.clone(), t.clone(), c.clone());
                    async move {
                        request_payment_with(
                            params,
                            ctx,
                            move |_, _, _| async move {
                                c.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                                d.notify_one();
                                r.notified().await;
                                Ok("cancel-safe-proposal".into())
                            },
                            move |intent, hash| {
                                let result = track_in_db(intent, hash);
                                t.notify_one();
                                result
                            },
                        )
                        .await
                    }
                },
            )
            .guard(Guard::Cap(RUNTIME_HOSTING_UPDATE_CAPABILITY.clone()));
            let (tx, mut replies) = tokio::sync::mpsc::unbounded_channel();
            let conn = super::super::ws_rpc::Connection::new(Arc::new(map), ctx, tx);
            conn.handle_text(
                &json!({"id":"payment","type":"hosting.requestPayment","params":{"amountHOT":"4"}})
                    .to_string(),
            )
            .await;
            if cancel_after_dispatch {
                tokio::time::timeout(std::time::Duration::from_secs(2), dispatched.notified())
                    .await
                    .expect("proposal dispatched");
                let rows = crate::db_backend::db_backend()
                    .get_pending_payment_requests()
                    .unwrap();
                assert!(rows
                    .iter()
                    .any(|r| r.agent_did == "did:key:hosting-payment-test"
                        && r.proposal_action_hash
                            .as_deref()
                            .is_some_and(crate::unyt_service::payment_requests::is_intent)));
            }
            // No yield between handle_text and cancel in the before-dispatch case.
            conn.handle_text(
                &json!({"id":"cancel","type":"request.cancel","params":{"targetId":"payment"}})
                    .to_string(),
            )
            .await;
            let mut payment_reply = Value::Null;
            for _ in 0..2 {
                let reply: Value = serde_json::from_str(
                    &tokio::time::timeout(std::time::Duration::from_secs(2), replies.recv())
                        .await
                        .expect("RPC reply")
                        .unwrap(),
                )
                .unwrap();
                if reply["id"] == "payment" {
                    payment_reply = reply;
                }
            }
            assert_eq!(payment_reply["error"]["code"], 499, "{payment_reply}");
            if cancel_after_dispatch {
                release.notify_one();
                tokio::time::timeout(std::time::Duration::from_secs(2), tracked.notified())
                    .await
                    .expect("tracking survived cancellation");
                let row = crate::db_backend::db_backend()
                    .get_payment_request_by_hash("cancel-safe-proposal")
                    .unwrap()
                    .unwrap();
                assert_eq!(row.agent_did, "did:key:hosting-payment-test");
                assert_eq!(row.amount_hot, "4");
                assert_eq!(creates.load(std::sync::atomic::Ordering::SeqCst), 1);
            } else {
                assert_eq!(creates.load(std::sync::atomic::Ordering::SeqCst), 0);
                assert!(crate::db_backend::db_backend()
                    .get_payment_request_by_hash("cancel-safe-proposal")
                    .unwrap()
                    .is_none());
            }
        }
    }

    #[tokio::test]
    async fn retry_reuses_pending_proposal_without_dispatching_again() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        request_payment_with(
            json!({"amountHOT":"5"}),
            ctx.clone(),
            |_, _, _| async { Ok("retry-proposal".into()) },
            track_in_db,
        )
        .await
        .unwrap();
        let result = request_payment_with(
            json!({"amountHOT":"5"}),
            ctx,
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap();
        assert_eq!(result, json!({"success":true,"amountHOT":"5"}));
    }

    #[tokio::test]
    async fn payment_requires_hosting_update_capability() {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let err = map
            .dispatch(
                "hosting.requestPayment",
                json!({"amountHOT":"1"}),
                Arc::new(RequestContext::user_for_test(
                    "did:key:hosting-payment-test",
                    vec![AGENT_UPDATE_CAPABILITY.clone()],
                )),
            )
            .await
            .unwrap_err();
        assert_eq!(err.code, 403);
        assert!(err.message.contains("runtime.hosting"), "{}", err.message);
    }

    // With a membrane proof stored, the proposal reaches the conductor check and fails
    // with exactly the not-running message — "has not joined" would mean the proof was lost.
    #[tokio::test]
    async fn payment_without_a_conductor_returns_a_clear_error() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        crate::unyt_service::set_membrane_proof("cHJvb2Y=").unwrap();
        // An earlier test may have left a conductor running: set it aside, put it back after.
        let running = crate::holochain_service::interface::take_holochain_service().await;
        let err = tokio::time::timeout(
            std::time::Duration::from_secs(2),
            request_payment(json!({"amountHOT":"1"}), ctx),
        )
        .await
        .expect("hosting.requestPayment must not wait for a conductor that does not run")
        .unwrap_err();
        assert_eq!(
            err.message,
            "The host could not create the payment request. Try again later, or ask the host operator."
        );
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
    }

    // A wallet read answers 503 at once when the Holochain conductor does not run, even
    // with a membrane proof stored: the request does not wait for the conductor.
    #[tokio::test]
    async fn wallet_history_without_conductor_answers_503() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        crate::unyt_service::set_membrane_proof("cHJvb2Y=").unwrap();
        // An earlier test may have left a conductor running: set it aside, put it back after.
        let running = crate::holochain_service::interface::take_holochain_service().await;

        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let err = tokio::time::timeout(
            std::time::Duration::from_secs(2),
            map.dispatch(
                "hosting.walletHistory",
                json!({}),
                Arc::new(RequestContext::operator_for_test()),
            ),
        )
        .await
        .expect("hosting.walletHistory must not wait for a conductor that does not run")
        .unwrap_err();
        assert_eq!(err.code, 503, "{}", err.message);
        assert!(
            err.message.contains("Holochain is not running"),
            "{}",
            err.message
        );
        if let Some(service) = running {
            crate::holochain_service::interface::set_holochain_service(service).await;
        }
    }

    // The guard admits every session that holds AGENT_UPDATE; only a user has a wallet
    // address to set, so the handler refuses the rest before it writes anything.
    #[tokio::test]
    async fn only_a_user_session_sets_a_hot_wallet_address() {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        for ctx in [
            RequestContext::operator_for_test(),
            RequestContext::app_for_test(vec![AGENT_UPDATE_CAPABILITY.clone()]),
        ] {
            let err = map
                .dispatch(
                    "hosting.setHotWallet",
                    json!({ "address": "a" }),
                    Arc::new(ctx),
                )
                .await
                .unwrap_err();
            assert_eq!(err.code, 403, "{}", err.message);
            assert!(
                err.message.contains("hosted account is required"),
                "{}",
                err.message
            );
        }
    }

    // An account made without an email is still a hosted account: info, credits and gating
    // all find it by its DID.
    #[tokio::test]
    async fn an_account_without_an_email_has_hosting_info_credits_and_gating_by_did() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let did = "did:key:hosting-payment-test";
        let db = crate::db_backend::db_backend();
        db.set_agent_credits(did, 4.5).unwrap();
        db.set_agent_free_access(did, false).unwrap();

        let info = get_hosting_info(Value::Null, ctx.clone()).await.unwrap();
        let user = &info["userInfo"];
        assert_eq!(user["did"], did);
        assert!(user["email"].is_null(), "{user}");
        assert_eq!(user["credits"], 4.5);
        assert_eq!(user["freeAccess"], false);
        assert_eq!(
            user["hotWalletAddress"].as_str().map(str::trim),
            Some(payer_key().as_str())
        );

        // Gating: the account pays from its credits and is refused when they run out.
        crate::billing::bill_compute(did, 1.5, "prompt", None).unwrap();
        assert_eq!(db.get_agent_credits(did).unwrap(), 3.0);
        // A balance above zero is charged and floors at zero; an empty one is refused.
        db.set_agent_credits(did, 0.5).unwrap();
        crate::billing::bill_compute(did, 1.5, "prompt", None).unwrap();
        assert_eq!(db.get_agent_credits(did).unwrap(), 0.0);
        assert!(crate::billing::bill_compute(did, 1.5, "prompt", None).is_err());
        db.set_agent_free_access(did, true).unwrap();
        crate::billing::bill_compute(did, 1.5, "prompt", None).unwrap();
        db.set_agent_free_access(did, false).unwrap();
    }

    #[tokio::test]
    async fn a_wallet_address_that_is_not_an_agent_key_is_refused_everywhere() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        let (ctx, _paid) = payment_context();
        let db = crate::db_backend::db_backend();
        let plain = "That is not a HoloFuel wallet address.";
        let err = set_hot_wallet(json!({"address":"uhCAktestwallettenant1"}), ctx.clone())
            .await
            .unwrap_err();
        assert_eq!(err.code, 400);
        assert_eq!(err.message, plain);
        // Nothing was stored: the key from the fixture is still the wallet.
        assert_eq!(
            db.get_agent_hot_wallet("did:key:hosting-payment-test")
                .unwrap()
                .unwrap()
                .trim(),
            payer_key()
        );

        let other = holochain::prelude::AgentPubKey::from_raw_32(vec![9; 32]).to_string();
        assert_eq!(
            set_hot_wallet(json!({ "address": other }), ctx.clone())
                .await
                .unwrap(),
            Value::Bool(true)
        );
        assert_eq!(
            db.get_agent_hot_wallet("did:key:hosting-payment-test")
                .unwrap()
                .unwrap(),
            other
        );

        // An address stored before the check gets the same plain message, not a zome error.
        db.set_agent_hot_wallet("did:key:hosting-payment-test", "uhCAktestwallettenant1")
            .unwrap();
        let err = request_payment_with(
            json!({"amountHOT":"1"}),
            ctx,
            proposal_must_not_run,
            track_must_not_run,
        )
        .await
        .unwrap_err();
        assert_eq!(err.code, 400);
        assert_eq!(err.message, plain);
    }

    /// The device key `identity_agents` records as this executor's main agent for one test.
    /// Restores the service and drops that binding, even when the test panics.
    struct MainAgent {
        previous: Option<crate::agent::AgentService>,
    }

    const MAIN_DID: &str = "did:key:z6MkOpFreeMain";

    impl MainAgent {
        /// The main agent speaks for `scid`, or for no identity when `scid` is `None`.
        fn speaking_for(scid: Option<&str>) -> Self {
            if Ad4mDb::global_instance().lock().unwrap().is_none() {
                Ad4mDb::init_global_instance(":memory:").unwrap();
            }
            let previous = crate::agent::AgentService::global_instance()
                .lock()
                .expect("agent service")
                .clone();
            if previous.is_none() {
                crate::agent::AgentService::init_global_instance(
                    "operator-free-access-test".into(),
                );
            }
            crate::agent::AgentService::with_mutable_global_instance(|service| {
                service.did = Some(MAIN_DID.to_string());
            });
            Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(MAIN_DID)).unwrap();
            if let Some(scid) = scid {
                crate::db_backend::db_backend()
                    .set_agent_identity(MAIN_DID, scid, 1)
                    .unwrap();
            }
            Self { previous }
        }
    }

    impl Drop for MainAgent {
        fn drop(&mut self) {
            let _ = Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(MAIN_DID));
            if let Ok(mut service) = crate::agent::AgentService::global_instance().lock() {
                *service = self.previous.take();
            }
        }
    }

    /// Puts `operator_record` back as this test found it.
    struct SavedOperator {
        scid: Option<String>,
    }

    impl SavedOperator {
        fn set(scid: Option<&str>) -> Self {
            let previous = crate::db_backend::db_backend()
                .operator_record()
                .unwrap()
                .map(|row| row.scid);
            Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(scid)).unwrap();
            Self { scid: previous }
        }
    }

    impl Drop for SavedOperator {
        fn drop(&mut self) {
            let scid = self.scid.clone();
            let _ =
                Ad4mDb::with_global_instance(|db| db.set_operator_record_for_test(scid.as_deref()));
        }
    }

    fn ensure_db() {
        if Ad4mDb::global_instance().lock().unwrap().is_none() {
            Ad4mDb::init_global_instance(":memory:").unwrap();
        }
    }

    /// Drops the test tenants' identity bindings.
    struct ClearBindings;

    impl Drop for ClearBindings {
        fn drop(&mut self) {
            for did in [OPERATOR_TENANT, OTHER_TENANT] {
                let _ = Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(did));
            }
        }
    }

    const OPERATOR_SCID: &str = "QmOpFreePerson000000000000000000000001";
    const OTHER_SCID: &str = "QmOpFreeOther0000000000000000000000002";
    const OPERATOR_TENANT: &str = "did:key:z6MkOpFreeSelf";
    const OTHER_TENANT: &str = "did:key:z6MkOpFreeOther";

    /// A hosted account with no credits and the free-access flag off, bound to `scid`
    /// when one is given (what `host.join` records for the tenant's device key).
    fn broke_tenant(did: &str, scid: Option<&str>) {
        let db = crate::db_backend::db_backend();
        if db.get_user_by_did(did).unwrap().is_none() {
            db.add_user(did, None, None).unwrap();
        }
        db.set_agent_credits(did, 0.0).unwrap();
        db.set_agent_free_access(did, false).unwrap();
        Ad4mDb::with_global_instance(|db| db.clear_agent_identity_for_test(did)).unwrap();
        if let Some(scid) = scid {
            db.set_agent_identity(did, scid, 1).unwrap();
        }
    }

    async fn shown_free_access(did: &str) -> bool {
        let ctx = Arc::new(RequestContext::user_for_test(
            did,
            vec![RUNTIME_HOSTING_READ_CAPABILITY.clone()],
        ));
        let info = get_hosting_info(Value::Null, ctx).await.unwrap();
        let user = &info["userInfo"];
        assert_eq!(user["did"], did, "{info}");
        user["freeAccess"]
            .as_bool()
            .unwrap_or_else(|| panic!("freeAccess is not a bool: {user}"))
    }

    fn credit_check(did: &str) -> Result<(), anyhow::Error> {
        crate::billing::check_credits_cover(did, 0.0)
    }

    // The person the main agent speaks for, signed in as a tenant of this node, is not a
    // paying customer: hosting.info says free and a credit check passes on an empty balance.
    // The stored free-access flag stays off. The operator record is empty, so the exemption
    // is the main agent's identity, not that record.
    #[tokio::test]
    async fn the_operators_identity_as_a_tenant_is_free_with_no_credits() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        ensure_db();
        let _paid = PaidHosting::on();
        let _main = MainAgent::speaking_for(Some(OPERATOR_SCID));
        let _record = SavedOperator::set(None);
        let _bindings = ClearBindings;
        broke_tenant(OPERATOR_TENANT, Some(OPERATOR_SCID));

        assert!(
            shown_free_access(OPERATOR_TENANT).await,
            "the operator's own identity is free"
        );
        credit_check(OPERATOR_TENANT).expect("a credit check passes with 0 credits");
        assert!(
            !crate::db_backend::db_backend()
                .get_agent_free_access(OPERATOR_TENANT)
                .unwrap(),
            "the exemption is not a stored flag"
        );
    }

    // A different person on the same node keeps today's answer: not free, and no credits.
    #[tokio::test]
    async fn another_tenant_with_no_credits_is_refused() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        ensure_db();
        let _paid = PaidHosting::on();
        let _main = MainAgent::speaking_for(Some(OPERATOR_SCID));
        let _record = SavedOperator::set(None);
        let _bindings = ClearBindings;
        broke_tenant(OTHER_TENANT, Some(OTHER_SCID));

        assert!(!shown_free_access(OTHER_TENANT).await);
        let err = credit_check(OTHER_TENANT).unwrap_err();
        assert!(
            err.to_string().contains("Insufficient compute credits"),
            "{err}"
        );
    }

    // The main agent speaks for nobody. An operator record naming the tenant's person does
    // not stand in: nobody is exempt.
    #[tokio::test]
    async fn a_main_agent_with_no_identity_exempts_nobody() {
        let _serial = PAYMENT_TEST_LOCK.lock().await;
        ensure_db();
        let _paid = PaidHosting::on();
        let _main = MainAgent::speaking_for(None);
        let _record = SavedOperator::set(Some(&ad4m_identity_core::did_of(OPERATOR_SCID)));
        let _bindings = ClearBindings;
        broke_tenant(OPERATOR_TENANT, Some(OPERATOR_SCID));

        assert!(!shown_free_access(OPERATOR_TENANT).await);
        let err = credit_check(OPERATOR_TENANT).unwrap_err();
        assert!(
            err.to_string().contains("Insufficient compute credits"),
            "{err}"
        );
    }
}
