//! Hosting index WS handlers (AR-07 4.6).
//!
//! `index.*` are the operator's calls: the executor makes the HTTP calls to the index
//! (`crate::hosting::index_client`) with its main device key; the caller only presses the
//! buttons. What the index reads at each health check is `host.info` (`host_ws`).

use std::sync::Arc;

use serde::{Deserialize, Serialize};
use serde_json::Value;
use tokio::sync::Mutex;
use ts_rs::TS;

use crate::agent::AgentContext;
use crate::hosting::index_client::{
    rates_hash, republish_due, IndexClient, IndexConfig, IndexError, IndexSession, ListedModel,
    ListingDraft, ListingText, LocalListing, OwnListing, PendingChange, PricingItem,
};
use crate::identity::device::WalletSigner;
use crate::types::{ModelType, RequestContext};

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};

/// The `settings` row of [`IndexConfig`].
const CONFIG_KEY: &str = "hosting_index.config";

/// The `settings` row of [`LocalListing`].
const LISTING_KEY: &str = "index_listing";

/// The republisher looks at the models and rates this often.
const REPUBLISH_TICK: std::time::Duration = std::time::Duration::from_secs(20);

/// While listed, the republisher reads the index's view of the listing this often, so a change of
/// state (unreachable, delisted) reaches the operator as `index-listing-changed` without the
/// operator asking.
const REFRESH_S: u64 = 60 * 60;

/// After a failed index call the republisher waits this long before the next one (the index
/// limits a listing to 10 publishes an hour).
const RETRY_HOLD_S: u64 = 10 * 60;

/// The open index session. In memory only (AR-07 4.3.3): a restart signs in again.
static SESSION: Mutex<Option<IndexSession>> = Mutex::const_new(None);

/// Held while a call changes the listing at the index and the stored record with it (a
/// publish, a republish, a withdraw), so the two cannot be reordered against each other.
static LISTING_LOCK: Mutex<()> = Mutex::const_new(());

fn now() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

pub fn load_config() -> Result<IndexConfig, WsRpcError> {
    let raw = crate::db_backend::db_backend()
        .get_setting(CONFIG_KEY)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    match raw {
        None => Ok(IndexConfig::default()),
        Some(raw) => serde_json::from_str(&raw)
            .map_err(|e| WsRpcError::internal(format!("the stored index config: {e}"))),
    }
}

/// Stores the config file's `hosting_index` as the executor's index config (AR-07 4.13: the
/// file's value is the runtime copy at each start). A URL the client would not use is refused.
pub fn seed_config(config: &IndexConfig) -> Result<(), String> {
    store_config(config.clone())
        .map(|_| ())
        .map_err(|e| e.message)
}

/// The config with its URL trimmed; a URL the client would not use is refused.
fn checked_config(config: IndexConfig) -> Result<IndexConfig, WsRpcError> {
    let config = IndexConfig {
        url: config.url.trim().to_string(),
        enabled: config.enabled,
    };
    if config.enabled || !config.url.is_empty() {
        IndexClient::new(&config.url).map_err(url_failure)?;
    }
    Ok(config)
}

/// The check `runtime.setConfig` runs on a `hosting_index` value before it writes the file, so
/// a value the next start would refuse is refused now.
pub fn check_config_value(value: Value) -> Result<(), String> {
    let config: IndexConfig = serde_json::from_value(value).map_err(|e| e.to_string())?;
    checked_config(config).map(|_| ()).map_err(|e| e.message)
}

/// Validates and stores the index config: a URL the client would not use is refused here, not
/// at the first publish; the URL is trimmed. Returns what was stored.
fn store_config(config: IndexConfig) -> Result<IndexConfig, WsRpcError> {
    let config = checked_config(config)?;
    crate::db_backend::db_backend()
        .set_setting(
            CONFIG_KEY,
            &serde_json::to_string(&config).map_err(|e| WsRpcError::internal(e.to_string()))?,
        )
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(config)
}

/// What this executor remembers of its listing; `None` before the first publish.
pub fn load_local() -> Result<Option<LocalListing>, WsRpcError> {
    let raw = crate::db_backend::db_backend()
        .get_setting(LISTING_KEY)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    raw.map(|raw| {
        serde_json::from_str(&raw)
            .map_err(|e| WsRpcError::internal(format!("the stored listing: {e}")))
    })
    .transpose()
}

/// Whether the executor is listed (or may be: a publish is in flight or unconfirmed) while the
/// index switch is on. `host.info` names the operator and the main device key only then: they
/// are what the index's health check compares, and nobody else needs them.
pub fn is_listed() -> bool {
    load_config().is_ok_and(|c| c.enabled)
        && load_local()
            .ok()
            .flatten()
            .is_some_and(|k| k.may_be_listed())
}

/// Forgets the record: the index holds no listing it could withdraw.
fn drop_local() -> Result<(), WsRpcError> {
    crate::db_backend::db_backend()
        .delete_setting(LISTING_KEY)
        .map_err(|e| WsRpcError::internal(e.to_string()))
}

fn store_local(local: &LocalListing) -> Result<(), WsRpcError> {
    crate::db_backend::db_backend()
        .set_setting(
            LISTING_KEY,
            &serde_json::to_string(local).map_err(|e| WsRpcError::internal(e.to_string()))?,
        )
        .map_err(|e| WsRpcError::internal(e.to_string()))
}

/// Tells the operator the listing changed (`index-listing-changed`).
fn emit_listing(listing: &OwnListing) {
    crate::pubsub::get_global_pubsub_sync().publish_event(crate::events::Event::new(
        crate::events::Topic::IndexListingChanged,
        crate::events::Audience::Operator,
        listing,
    ));
}

/// The operator's text as the index shows it.
fn listing_text(listing: &OwnListing) -> ListingText {
    ListingText {
        name: listing.name.clone(),
        description: listing.description.clone(),
        location: listing.location.clone(),
        url: listing.url.clone(),
    }
}

/// Keeps the listing the index answered: the stored record follows its state, reason, listing id
/// and text (what the index shows is what was last sent), and the operator hears of a change
/// (`force`: whatever the stored record says, as after a publish or a withdraw). Returns whether
/// the listing changed.
fn observe(listing: &OwnListing, force: bool, index_url: &str) -> Result<bool, WsRpcError> {
    let known = load_local()?;
    // The record belongs to the index it was published to: another index's answer is not its.
    if known.as_ref().is_some_and(|k| !k.is_at(index_url)) {
        return Ok(false);
    }
    // A withdrawal that has begun ends only with the index's word that it is withdrawn: an
    // answer that still lists it must not make the record renewable again.
    if known
        .as_ref()
        .is_some_and(|k| k.state == "withdrawing" && listing.state != "withdrawn")
    {
        return Ok(false);
    }
    let changed = force
        || known.as_ref().is_none_or(|k| {
            k.state != listing.state
                || k.reason != listing.reason
                || k.listing_id != listing.listing_id
                || k.draft != listing_text(listing)
        });
    if !changed {
        return Ok(false);
    }
    let local = match known {
        // The index's word on the listing, including the id it assigned: an answer from the
        // record's own index confirms the record (a listing id is never empty once it has spoken).
        Some(known) => LocalListing {
            listing_id: listing.listing_id.clone(),
            draft: listing_text(listing),
            state: listing.state.clone(),
            reason: listing.reason.clone(),
            ..known
        },
        // A listing the index has and this executor has no record of (the settings were lost):
        // what the index shows is what was last sent.
        None => LocalListing {
            index_url: index_url.to_string(),
            listing_id: listing.listing_id.clone(),
            draft: listing_text(listing),
            state: listing.state.clone(),
            reason: listing.reason.clone(),
            published_at: now(),
            rates_hash: rates_hash(&listing.ai_models, &listing.rates),
        },
    };
    store_local(&local)?;
    emit_listing(listing);
    Ok(true)
}

/// The client of the index `config` names; refuses while none is set or it is off.
fn client_for(config: &IndexConfig) -> Result<IndexClient, WsRpcError> {
    if !config.enabled {
        return Err(WsRpcError::bad_request(
            "the hosting index is off; call index.configure with a url and enabled: true",
        ));
    }
    if config.url.is_empty() {
        return Err(WsRpcError::bad_request("no hosting index URL is set"));
    }
    IndexClient::new(&config.url).map_err(url_failure)
}

/// The client of the configured index.
fn configured_client() -> Result<IndexClient, WsRpcError> {
    client_for(&load_config()?)
}

/// The identity this executor lists for: the operator record's `did:scid`.
fn operator_scid() -> Result<String, WsRpcError> {
    crate::db_backend::db_backend()
        .operator_record()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .map(|r| r.scid)
        .ok_or_else(|| {
            WsRpcError::bad_request(
                "this executor has no operator; start it with `ad4m-executor init --operator <did:scid>`",
            )
        })
}

/// An index URL the client would not use is the caller's to fix (400); anything else the client
/// fails to build is the executor's.
fn url_failure(e: IndexError) -> WsRpcError {
    match e {
        IndexError::Malformed(_) => WsRpcError::bad_request(e.to_string()),
        e => index_failure(e),
    }
}

/// Maps an index failure to a status: the index's refusals keep their meaning, a down index is
/// 502.
fn index_failure(e: IndexError) -> WsRpcError {
    let (code, data) = match &e {
        IndexError::Refused { status, code, .. } => (
            match *status {
                401 | 403 => 403,
                400 | 422 => 422,
                429 => 429,
                _ => 502,
            },
            Some(serde_json::json!({ "indexStatus": status, "indexCode": code })),
        ),
        IndexError::Signing(_) => (500, None),
        _ => (502, None),
    };
    WsRpcError {
        code,
        message: e.to_string(),
        data,
    }
}

/// A live session, signing in when there is none.
async fn session(client: &IndexClient, fresh: bool) -> Result<IndexSession, WsRpcError> {
    let mut slot = SESSION.lock().await;
    if !fresh {
        if let Some(open) = slot
            .as_ref()
            .filter(|s| s.is_for(client) && s.is_live(now()))
        {
            return Ok(open.clone());
        }
    }
    let scid = operator_scid()?;
    let signer = WalletSigner::new(&AgentContext::Main).map_err(WsRpcError::internal)?;
    let opened = client.sign_in(&signer, &scid, now()).await;
    signer
        .check()
        .map_err(|e| WsRpcError::internal(format!("the wallet could not sign: {e}")))?;
    let opened = opened.map_err(index_failure)?;
    *slot = Some(opened.clone());
    Ok(opened)
}

/// Runs `call` with a session; when the index says the session is not valid, signs in once more
/// and runs it again.
async fn with_session<T, F, Fut>(client: &IndexClient, call: F) -> Result<T, WsRpcError>
where
    F: Fn(IndexSession) -> Fut,
    Fut: std::future::Future<Output = Result<T, IndexError>>,
{
    match call(session(client, false).await?).await {
        Err(e) if e.is_unauthorized() => call(session(client, true).await?)
            .await
            .map_err(index_failure),
        other => other.map_err(index_failure),
    }
}

/// The AI models and per-operation rates this executor shows in a listing (AR-07 4.6: the
/// operator does not type them).
fn models_and_rates() -> Result<(Vec<ListedModel>, Vec<PricingItem>), WsRpcError> {
    let backend = crate::db_backend::db_backend();
    let models = backend
        .get_models()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .into_iter()
        .filter_map(|m| {
            let kind = match m.model_type {
                ModelType::Llm => "llm",
                ModelType::Embedding => "embedding",
                ModelType::Transcription => "transcription",
                // The index lists no speech models.
                ModelType::Speech => return None,
            };
            Some(ListedModel {
                name: m.name,
                kind: kind.into(),
            })
        })
        .collect();
    let rates = backend
        .get_host_rates()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .into_iter()
        .map(|(description, price_in_hot)| PricingItem {
            description,
            price_in_hot,
            unit: "credits".into(),
        })
        .collect();
    Ok((models, rates))
}

// ── index.* ────────────────────────────────────────────────────────────────

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct IndexStatus {
    pub config: IndexConfig,
    /// The operator identity this executor lists for; `null` without an operator record.
    pub scid: Option<String>,
    /// The executor's main device key (`did:key`), the listing's `executorDid`.
    pub executor_did: Option<String>,
    /// `null` while the index is off. Else whether the index admits the operator.
    pub allowed: Option<bool>,
    /// The listing as the index shows it; `null` when there is none (or the index is off).
    pub listing: Option<OwnListing>,
    /// What this executor remembers of its listing: the operator's text and the last state the
    /// index answered. Shown while the index is down; `null` before the first publish.
    pub local: Option<LocalListing>,
    /// Why the index could not be asked (down, a refused sign-in, no operator); `null` when it
    /// answered or is off. `allowed` and `listing` are `null` then; `local` is what is known.
    pub index_error: Option<String>,
}

async fn index_configure(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let config: IndexConfig = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {e}")))?;
    let _held = LISTING_LOCK.lock().await;
    let config = store_config(config)?;
    // The session of another index is not carried over. The record of the listing stays bound to
    // the index it was published to: nothing renews it at the new one (the republisher compares
    // the two), and `index.withdraw` still reaches the old one.
    *SESSION.lock().await = None;
    Ok(serde_json::to_value(config)?)
}

async fn index_status(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // One config and one record: the answer is read with the lock a configure, a publish and a
    // withdrawal hold.
    let _held = LISTING_LOCK.lock().await;
    let config = load_config()?;
    let scid = crate::db_backend::db_backend()
        .operator_record()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .map(|r| r.scid);
    let executor_did = crate::agent::did_for_context(&AgentContext::Main).ok();
    let mut status = IndexStatus {
        config: config.clone(),
        scid,
        executor_did,
        allowed: None,
        listing: None,
        local: load_local()?,
        index_error: None,
    };
    if config.enabled {
        let client = client_for(&config)?;
        let asked = with_session(&client, |s| {
            let client = &client;
            async move { client.me(&s).await }
        })
        .await;
        match asked {
            Ok(me) => {
                status.allowed = Some(me.allowed);
                match &me.listing {
                    Some(listing) => {
                        observe(listing, false, client.url())?;
                    }
                    // The index holds none: a record of this index it never answered for stands
                    // for nothing, and would block a move to another index.
                    None => {
                        if load_local()?
                            .is_some_and(|k| k.is_at(client.url()) && k.listing_id.is_empty())
                        {
                            drop_local()?;
                        }
                    }
                }
                status.local = load_local()?;
                status.listing = me.listing;
            }
            // The operator's identity is not on the allow list: a state, not a failure.
            Err(e)
                if e.data
                    .as_ref()
                    .is_some_and(|d| d["indexCode"] == "not-allowed") =>
            {
                status.allowed = Some(false);
            }
            // The index cannot be asked: the status still shows what is known.
            Err(e) => status.index_error = Some(e.message),
        }
    }
    Ok(serde_json::to_value(status)?)
}

/// Publishes (or updates) the listing with `text` and this executor's models and rates, and
/// keeps what the index answered.
async fn publish_listing(text: ListingText) -> Result<OwnListing, WsRpcError> {
    let _held = LISTING_LOCK.lock().await;
    publish_locked(text).await
}

/// [`publish_listing`] for a caller that holds [`LISTING_LOCK`].
async fn publish_locked(text: ListingText) -> Result<OwnListing, WsRpcError> {
    let client = configured_client()?;
    let (ai_models, rates) = models_and_rates()?;
    let sent_hash = rates_hash(&ai_models, &rates);
    let old = load_local()?;
    // The old index may still hold a listing: the record is the only way to withdraw it. The
    // record may move only when it cannot be holding one (`may_be_listed`).
    if let Some(old) = old
        .as_ref()
        .filter(|k| !k.is_at(client.url()) && k.may_be_listed())
    {
        return Err(WsRpcError::bad_request(format!(
            "the listing is still at {}; call index.withdraw first (it withdraws there)",
            old.index_url
        )));
    }
    // Signed in first: a sign-in that fails sent nothing, so it leaves no record behind.
    session(&client, false).await?;
    // Before every send the record names this index and the text about to be sent, so a publish
    // the index takes but whose answer is lost is withdrawn here, read by `index.status` and the
    // next renewal tick here, blocks a move to another index until this one has answered, and is
    // never renewed with older text. The listing id stays only when this index confirmed a
    // listing that is not withdrawn or being withdrawn; else it is empty (unconfirmed) and the
    // state `publishing`, which is not renewed until the index says otherwise. So a publish that
    // replaces a withdrawal and whose answer is lost is adopted by the next read of the index.
    let live = old.as_ref().filter(|k| {
        k.is_at(client.url()) && !matches!(k.state.as_str(), "withdrawn" | "withdrawing")
    });
    store_local(&LocalListing {
        index_url: client.url().to_string(),
        listing_id: live.map(|k| k.listing_id.clone()).unwrap_or_default(),
        draft: text.clone(),
        state: live.map_or_else(|| "publishing".into(), |k| k.state.clone()),
        reason: live.and_then(|k| k.reason.clone()),
        published_at: old.as_ref().map_or_else(now, |k| k.published_at),
        // A live listing keeps what it last sent until the send succeeds, so a failed one is
        // still due again.
        rates_hash: live.map_or_else(|| sent_hash.clone(), |k| k.rates_hash.clone()),
    })?;
    let draft = ListingDraft {
        text,
        ai_models,
        rates,
    };
    let sent = with_session(&client, |s| {
        let (client, draft) = (&client, &draft);
        async move { client.publish(&s, draft).await }
    })
    .await;
    let listing = match sent {
        Ok(listing) => listing,
        // A 4xx is the index's definite refusal: it took nothing, so the record is what it was.
        Err(e) if definite_refusal(&e) => {
            match &old {
                Some(old) => store_local(old)?,
                None => drop_local()?,
            }
            return Err(e);
        }
        Err(e) => return Err(e),
    };
    store_local(&LocalListing {
        index_url: client.url().to_string(),
        listing_id: listing.listing_id.clone(),
        draft: draft.text,
        state: listing.state.clone(),
        reason: listing.reason.clone(),
        published_at: now(),
        rates_hash: sent_hash,
    })?;
    emit_listing(&listing);
    Ok(listing)
}

/// Whether the index answered with a 4xx: it refused the request and took nothing.
fn definite_refusal(e: &WsRpcError) -> bool {
    e.data
        .as_ref()
        .and_then(|d| d["indexStatus"].as_u64())
        .is_some_and(|status| (400..500).contains(&status))
}

/// The automatic publish: sends the stored text again, unless a withdrawal (or anything else
/// that took the listing off) completed since the republisher looked.
async fn republish_listing(
    pending: &mut Option<PendingChange>,
    now: u64,
) -> Result<bool, WsRpcError> {
    let _held = LISTING_LOCK.lock().await;
    // The record is read again under the lock, and so are the triggers: a publish that finished
    // while this waited has renewed the listing already.
    let Some(local) = load_local()?.filter(|local| {
        matches!(local.state.as_str(), "listed" | "unreachable")
            // Only the index the listing was published to is renewed.
            && configured_client().is_ok_and(|c| local.is_at(c.url()))
    }) else {
        return Ok(false);
    };
    let (models, rates) = models_and_rates()?;
    if !republish_due(&local, &rates_hash(&models, &rates), pending, now) {
        return Ok(false);
    }
    publish_locked(local.draft).await.map(|_| true)
}

async fn index_publish(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let text: ListingText = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {e}")))?;
    Ok(serde_json::to_value(publish_listing(text).await?)?)
}

/// The index's view of the listing, kept: `Some` when there is one.
async fn refresh_listing(
    client: &IndexClient,
    force: bool,
) -> Result<Option<OwnListing>, WsRpcError> {
    let me = with_session(client, |s| async move { client.me(&s).await }).await?;
    match &me.listing {
        Some(listing) => {
            observe(listing, force, client.url())?;
        }
        // The index holds none: a publish of this index it never answered for stands for
        // nothing.
        None => {
            if load_local()?.is_some_and(|k| {
                k.is_at(client.url()) && k.listing_id.is_empty() && k.state == "publishing"
            }) {
                drop_local()?;
            }
        }
    }
    Ok(me.listing)
}

async fn index_withdraw(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let _held = LISTING_LOCK.lock().await;
    // An index that is off is not called, whichever listing it holds. The listing stands at the
    // index it was published to, which may no longer be the configured one: the withdrawal
    // goes there.
    let configured = configured_client()?;
    let client = match load_local()? {
        Some(known) if !known.is_at(configured.url()) => {
            IndexClient::new(&known.index_url).map_err(url_failure)?
        }
        _ => configured,
    };
    // The renewal stops first: when the index's answer is lost, nothing publishes again. A later
    // withdraw or status completes it. With no record (the settings were lost), the marker names
    // the index and no listing id, so a later read of the index does not adopt its listing as
    // one to renew: only an explicit `index.publish` does.
    match load_local()? {
        Some(known) if known.state == "withdrawn" => {}
        Some(known) => store_local(&LocalListing {
            state: "withdrawing".into(),
            ..known
        })?,
        None => store_local(&LocalListing {
            index_url: client.url().to_string(),
            listing_id: String::new(),
            draft: ListingText {
                name: String::new(),
                description: String::new(),
                location: String::new(),
                url: String::new(),
            },
            state: "withdrawing".into(),
            reason: None,
            published_at: now(),
            rates_hash: String::new(),
        })?,
    }
    with_session(&client, |s| {
        let client = &client;
        async move { client.withdraw(&s).await }
    })
    .await?;
    // The record stays `withdrawing` until the index's own view (`/me`) confirms: a read-back
    // that fails, or that still shows a listing which is not withdrawn, leaves it so (nothing
    // renews it, a move to another index waits) and a later withdraw or status completes it.
    let back = refresh_listing(&client, true).await?;
    if back.as_ref().is_some_and(|l| l.state != "withdrawn") {
        return Err(WsRpcError::internal(
            "the index still shows the listing after the withdrawal; it stays withdrawing",
        ));
    }
    // No listing stands at the index. A record that never had an id from it (a publish whose
    // answer was lost, never taken) is dropped, so none is kept that would block a move to
    // another index; any other record says withdrawn. A listing the index shows as withdrawn
    // was stored by the read-back.
    if back.is_none() {
        match load_local()? {
            Some(k) if k.listing_id.is_empty() => drop_local()?,
            Some(k) => store_local(&LocalListing {
                state: "withdrawn".into(),
                reason: None,
                ..k
            })?,
            None => {}
        }
    }
    Ok(Value::Bool(true))
}

// ── Republishing (AR-07 4.6) ───────────────────────────────────────────────

/// What the republisher carries from one look to the next.
#[derive(Default)]
struct RepublishState {
    pending: Option<PendingChange>,
    /// No index call before this (unix seconds), after a failed one.
    hold_until: u64,
    /// When the index's view of the listing was last read.
    refreshed_at: u64,
}

/// One look: publishes again when the models or rates changed and stayed so for 60 s, or a day
/// has passed since the last publish; else reads the index's view once an hour. Does nothing
/// while the index is off or nothing was ever published.
async fn republish_tick(state: &mut RepublishState, now: u64) {
    let Ok(config) = load_config() else { return };
    if !config.enabled || config.url.is_empty() {
        state.pending = None;
        return;
    }
    let Ok(Some(local)) = load_local() else {
        return;
    };
    // A listing published to another index is not renewed here, nor read from here.
    if !local.is_at(&config.url) {
        state.pending = None;
        return;
    }
    if now < state.hold_until {
        return;
    }
    let Ok((models, rates)) = models_and_rates() else {
        return;
    };
    let current = rates_hash(&models, &rates);
    let outcome = if republish_due(&local, &current, &mut state.pending, now) {
        republish_listing(&mut state.pending, now)
            .await
            .map(|published| {
                if published {
                    state.pending = None;
                    state.refreshed_at = now;
                }
            })
    } else if local.state != "withdrawn"
        // An unconfirmed publish is read on the next tick, not the next hour.
        && (local.state == "publishing" || now.saturating_sub(state.refreshed_at) >= REFRESH_S)
    {
        // The read and its observation are one step against a publish or a withdraw, and the
        // config and the record are read again under the lock: a configure or a withdrawal that
        // ran while this waited ends the read.
        let _held = LISTING_LOCK.lock().await;
        match (configured_client(), load_local()) {
            (Ok(client), Ok(Some(k))) if k.state != "withdrawn" && k.is_at(client.url()) => {
                state.refreshed_at = now;
                refresh_listing(&client, false).await.map(|_| ())
            }
            _ => Ok(()),
        }
    } else {
        Ok(())
    };
    if let Err(e) = outcome {
        log::warn!("hosting index: {e}");
        state.hold_until = now + RETRY_HOLD_S;
    }
}

/// Starts the republisher: it keeps the listing current with this executor's models and rates
/// for as long as the executor runs.
pub fn spawn_republisher() {
    tokio::spawn(async {
        let mut state = RepublishState::default();
        loop {
            tokio::time::sleep(REPUBLISH_TICK).await;
            republish_tick(&mut state, now()).await;
        }
    });
}

// ── host.info ──────────────────────────────────────────────────────────────

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The operator sets which index to use and whether to call it. Off stops every call, a
    // withdrawal included: withdraw first, then turn it off.
    // It waits for the listing lock, which a call below holds across its index requests.
    map.method::<IndexConfig, IndexConfig>("index.configure", index_configure)
        .long()
        .guard(Guard::Operator);
    // The three calls below may sign in (three requests) and then send one, each up to 15 s.
    // Reads the listing from the index (signing in when needed).
    map.method::<NoParams, IndexStatus>("index.status", index_status)
        .read()
        .long()
        .guard(Guard::Operator);
    // Publishes the listing, or updates it: models and rates come from this executor.
    map.method::<ListingText, OwnListing>("index.publish", index_publish)
        .long()
        .guard(Guard::Operator);
    map.method::<NoParams, bool>("index.withdraw", index_withdraw)
        .long()
        .guard(Guard::Operator);
}

#[cfg(test)]
mod tests;
