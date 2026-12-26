//! The HTTP routes (listed in `identity-store/AGENTS.md`), base path `/v1`, JSON bodies.

use std::collections::HashMap;
use std::sync::Arc;

use ad4m_identity_core::link::{Claim, SignedOffer};
use ad4m_identity_core::record::SealedRecord;
use ad4m_identity_core::requests::PostedRequest;
use ad4m_ldk::identity::{AgentRecord, AppendRequest, InboxWrite, PowParams};
use axum::body::Bytes;
use axum::extract::rejection::BytesRejection;
use axum::extract::{DefaultBodyLimit, Path, Query, State};
use axum::http::{header, HeaderMap, HeaderValue, Method, StatusCode, Uri};
use axum::response::{IntoResponse, Response};
use axum::routing::{delete, get, post, put};
use axum::{Json, Router};
use rusqlite::params;
use serde::de::DeserializeOwned;
use serde_json::{json, Value};
use tower_http::cors::{AllowOrigin, CorsLayer};

use crate::db::{from_sql, to_sql};
use crate::error::ApiError;
use crate::inbox::{joined_address, PRE_INBOX_HEADER};
use crate::offers::ClaimAnswer;
use crate::request::{Incoming, Signer, REQUEST_HEADER};
use crate::{Store, Topic, MAX_WAIT_S};

/// The largest body a route takes.
pub const MAX_BODY: usize = ad4m_ldk::identity::MAX_STORE_BODY;
/// `Cache-Control` of a log page that ends below the head: those events never change.
pub const CACHE_SETTLED: &str = "public, max-age=31536000, immutable";
/// `Cache-Control` of the log page that holds the head: the next append extends it.
pub const CACHE_AT_HEAD: &str = "public, max-age=10";
/// `Cache-Control` of a log the store does not hold (yet).
pub const CACHE_NONE: &str = "no-store";
/// Feed items per page.
pub const FEED_PAGE: u32 = 256;

type Shared = State<Arc<Store>>;
type Answer = Result<Response, ApiError>;

/// The store's routes on `store`.
pub fn router(store: Arc<Store>) -> Router {
    // `*` allows any origin: an agent language in a browser (the web executor) writes from
    // whatever page hosts it. No route reads a cookie, so the origin grants nothing.
    let origins = &store.settings.cors_origins;
    let allow_origin = if origins.iter().any(|o| o == "*") {
        AllowOrigin::any()
    } else {
        AllowOrigin::list(
            origins
                .iter()
                .filter_map(|o| HeaderValue::from_str(o).ok())
                .collect::<Vec<_>>(),
        )
    };
    let cors = CorsLayer::new()
        .allow_origin(allow_origin)
        .allow_methods([Method::GET, Method::POST, Method::PUT, Method::DELETE])
        .allow_headers([
            header::CONTENT_TYPE,
            header::HeaderName::from_static(REQUEST_HEADER),
            header::HeaderName::from_static(PRE_INBOX_HEADER),
        ]);
    // The public did:scid host profile: anyone may read a log and its head from any origin,
    // so a browser or another resolver needs no AD4M. Writes keep the configured origins.
    let public_reads = Router::new()
        .route("/v1/logs/{scid}", get(log_page))
        .route("/v1/heads/{scid}", get(head))
        .layer(
            CorsLayer::new()
                .allow_origin(AllowOrigin::any())
                .allow_methods([Method::GET]),
        );
    let app = Router::new()
        .route("/v1/health", get(health))
        .route("/v1/pow", get(pow_params))
        .route("/v1/logs/{scid}/events", post(append))
        .route("/v1/keys/{multikey}", get(key_owner))
        .route("/v1/notes/{scid}", post(attach_note))
        .route("/v1/agents/{did}", get(agent).put(put_agent))
        .route("/v1/offers/{scid}", post(open_offer).get(list_offers))
        .route("/v1/offers/{scid}/{offer_id}", delete(cancel_offer))
        .route("/v1/offers/{scid}/{offer_id}/claim", post(claim_offer))
        .route("/v1/offers/{scid}/{offer_id}/state", get(offer_state))
        .route(
            "/v1/inbox/pre/{address}",
            put(inbox_put_pre).get(inbox_list_pre),
        )
        .route("/v1/inbox/pre/{address}/{id}", delete(inbox_ack_pre))
        .route(
            "/v1/inbox/{scid}/{key_id}",
            put(inbox_put_joined).get(inbox_list_joined),
        )
        .route("/v1/inbox/{scid}/{key_id}/{id}", delete(inbox_ack_joined))
        .route("/v1/private/{scid}", get(get_record).put(put_record))
        .route("/v1/requests/{scid}", post(post_request).get(list_requests))
        .route("/v1/requests/{scid}/{id}", delete(delete_request))
        .route("/v1/feed", get(feed));
    #[cfg(feature = "format-2")]
    let app = app
        .route(
            "/v1/logs/{scid}/pending",
            post(post_pending).get(list_pending),
        )
        .route("/v1/logs/{scid}/pending/{id}/cancel", post(cancel_pending));
    app.layer(cors)
        .merge(public_reads)
        .layer(DefaultBodyLimit::max(MAX_BODY))
        .with_state(store)
}

fn body(bytes: Result<Bytes, BytesRejection>) -> Result<Bytes, ApiError> {
    bytes.map_err(|e| {
        if e.status() == StatusCode::PAYLOAD_TOO_LARGE {
            ApiError::too_large()
        } else {
            ApiError::invalid("malformed", e.body_text())
        }
    })
}

fn json_body<T: DeserializeOwned>(bytes: &[u8]) -> Result<T, ApiError> {
    serde_json::from_slice(bytes).map_err(|e| ApiError::invalid("malformed", e.to_string()))
}

fn number(query: &HashMap<String, String>, name: &str) -> Result<Option<u64>, ApiError> {
    query
        .get(name)
        .map(|v| {
            v.parse::<u64>()
                .map_err(|_| ApiError::invalid("malformed", format!("{name} is a whole number")))
        })
        .transpose()
}

fn wait_of(query: &HashMap<String, String>) -> Result<u64, ApiError> {
    let wait = number(query, "wait")?.unwrap_or(0);
    if wait > MAX_WAIT_S {
        return Err(ApiError::invalid(
            "malformed",
            format!("wait is 0 to {MAX_WAIT_S} seconds"),
        ));
    }
    Ok(wait)
}

fn incoming<'a>(
    headers: &'a HeaderMap,
    method: &'a Method,
    uri: &'a Uri,
    body: &'a [u8],
) -> Incoming<'a> {
    Incoming {
        header: headers.get(REQUEST_HEADER).and_then(|v| v.to_str().ok()),
        method: method.as_str(),
        path: uri.path(),
        body,
    }
}

fn ok(value: impl serde::Serialize) -> Answer {
    Ok(Json(value).into_response())
}

/// The store's version and interface number, and the delays a client shows a person before it
/// asks for them: how long a change waits (`changeDelayS`) and the range a `recover` may name
/// (`minRecoverDelayS`, `maxRecoverDelayS`).
async fn health(State(store): Shared) -> Answer {
    ok(json!({
        "ok": true,
        "version": env!("CARGO_PKG_VERSION"),
        "protocol": ad4m_ldk::identity::STORE_PROTOCOL,
        "changeDelayS": store.settings.change_delay_s,
        "minRecoverDelayS": store.settings.min_recover_delay_s,
        "maxRecoverDelayS": store.settings.max_recover_delay_s,
    }))
}

async fn pow_params(State(store): Shared) -> Answer {
    ok(PowParams {
        bits: store.settings.pow_bits,
        previous_bits: store.settings.pow_bits,
        changed_at: store.started_at(),
    })
}

async fn log_page(
    State(store): Shared,
    Path(scid): Path<String>,
    Query(q): Query<HashMap<String, String>>,
) -> Answer {
    let from = number(&q, "from")?.unwrap_or(0);
    let (mut answer, cache) = match store.log_page_vouched(&scid, from).await? {
        Some(mut page) => {
            let cache = page_cache(from, page.events.len() as u64, page.head.seq);
            if cache == CACHE_SETTLED {
                // A settled page is cached for a year, and a note may come later (or the store
                // may stop trusting its voucher): the note and `vouched` travel only on the
                // short-lived page that holds the head, as the current head does.
                page.note = None;
                page.vouched = false;
            }
            (ok(page)?, cache)
        }
        None => (
            ApiError::not_found(format!("no log {scid}")).into_response(),
            CACHE_NONE,
        ),
    };
    answer
        .headers_mut()
        .insert(header::CACHE_CONTROL, HeaderValue::from_static(cache));
    Ok(answer)
}

/// The `Cache-Control` of the page of `events` events from `from` on a log whose head is
/// `head_seq`: settled when its last event is below the head (a log only grows, so those
/// events and their `appendedAt` never change), short-lived when it holds the head or is
/// empty (the next append changes it).
pub fn page_cache(from: u64, events: u64, head_seq: u64) -> &'static str {
    // The last event is `from + events - 1`; below the head when `from + events <= head`.
    if events > 0 && from.saturating_add(events) <= head_seq {
        CACHE_SETTLED
    } else {
        CACHE_AT_HEAD
    }
}

async fn append(
    State(store): Shared,
    Path(scid): Path<String>,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let req: AppendRequest = json_body(&bytes)?;
    let head = store.append(&scid, &req, &bytes).await?;
    ok(json!({ "head": head }))
}

/// `POST /v1/logs/{scid}/pending`: a `guard` or `recover` waits in the store (`pending.rs`).
#[cfg(feature = "format-2")]
async fn post_pending(
    State(store): Shared,
    Path(scid): Path<String>,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let pending = store.accept_pending(&scid, &bytes)?;
    Ok((StatusCode::ACCEPTED, Json(pending)).into_response())
}

/// `GET /v1/logs/{scid}/pending`: the pending events of the identity, to a signed request by
/// any of its keys.
#[cfg(feature = "format-2")]
async fn list_pending(
    State(store): Shared,
    Path(scid): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    ok(store.list_pending(&scid, &incoming(&headers, &method, &uri, &[]))?)
}

/// `POST /v1/logs/{scid}/pending/{id}/cancel`: the current master key cancels a pending event.
#[cfg(feature = "format-2")]
async fn cancel_pending(
    State(store): Shared,
    Path((scid, id)): Path<(String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    ok(store.cancel_pending(&scid, &id, &incoming(&headers, &method, &uri, &bytes))?)
}

async fn head(State(store): Shared, Path(scid): Path<String>) -> Answer {
    match store.head(&scid)? {
        Some(head) => ok(head),
        None => Err(ApiError::not_found(format!("no log {scid}"))),
    }
}

async fn key_owner(
    State(store): Shared,
    Path(multikey): Path<String>,
    Query(q): Query<HashMap<String, String>>,
) -> Answer {
    let wait = wait_of(&q)?;
    let found = store
        .wait_for(Topic::key(&multikey), wait, || store.key_entry(&multikey))
        .await?;
    match found {
        Some(entry) => ok(entry),
        None => Err(ApiError::not_found("the key is in no log")),
    }
}

/// `POST /v1/notes/{scid}`. The signed request must come from a non-bot
/// device key valid at the head, or from the current master key; then the store redeems the
/// token with the vouching service and keeps the note: `201` with the note, `409
/// already-vouched` when the log has one (`vouch.rs`).
async fn attach_note(
    State(store): Shared,
    Path(scid): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let note = store
        .attach_note(&scid, &incoming(&headers, &method, &uri, &bytes))
        .await?;
    Ok((StatusCode::CREATED, Json(note)).into_response())
}

async fn agent(State(store): Shared, Path(did): Path<String>) -> Answer {
    match store.agent(&did)? {
        Some(record) => ok(record),
        None => Err(ApiError::not_found("no record")),
    }
}

async fn put_agent(
    State(store): Shared,
    Path(did): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let record: AgentRecord = json_body(&bytes)?;
    store.put_agent(&did, &record, &incoming(&headers, &method, &uri, &bytes))?;
    ok(json!({}))
}

async fn open_offer(
    State(store): Shared,
    Path(scid): Path<String>,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let signed: SignedOffer = json_body(&bytes)?;
    let opened = store.open_offer(&scid, &signed)?;
    Ok((StatusCode::CREATED, Json(opened)).into_response())
}

async fn list_offers(
    State(store): Shared,
    Path(scid): Path<String>,
    Query(q): Query<HashMap<String, String>>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    let wait = wait_of(&q)?;
    let did = ad4m_identity_core::did_of(&scid);
    store.verify_request(
        &incoming(&headers, &method, &uri, &[]),
        Some(&did),
        Signer::Master,
    )?;
    let first = store.list_offers(&scid)?;
    if wait == 0 {
        return ok(first);
    }
    let changed = store
        .wait_for(Topic::offers(&scid), wait, || {
            let now = store.list_offers(&scid)?;
            Ok((now != first).then_some(now))
        })
        .await?;
    match changed {
        Some(list) => ok(list),
        None => ok(store.list_offers(&scid)?),
    }
}

async fn cancel_offer(
    State(store): Shared,
    Path((scid, offer_id)): Path<(String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    store.cancel_offer(&scid, &offer_id, &incoming(&headers, &method, &uri, &[]))?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

async fn claim_offer(
    State(store): Shared,
    Path((scid, offer_id)): Path<(String, String)>,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let claim: Claim = json_body(&bytes)?;
    match store.claim_offer(&scid, &offer_id, &claim)? {
        ClaimAnswer::Claimed(receipt) => Ok((StatusCode::CREATED, Json(receipt)).into_response()),
        ClaimAnswer::Repeat(receipt) => ok(receipt),
    }
}

async fn offer_state(
    State(store): Shared,
    Path((scid, offer_id)): Path<(String, String)>,
    Query(q): Query<HashMap<String, String>>,
) -> Answer {
    let wait = wait_of(&q)?;
    let key = q
        .get("key")
        .cloned()
        .ok_or_else(|| ApiError::invalid("malformed", "key names the claiming device key"))?;
    let first = store
        .offer_progress(&scid, &offer_id, &key)?
        .ok_or_else(|| ApiError::not_found("no outcome for this key"))?;
    let live = first["state"] == "claimed" || first["state"] == "open";
    if wait == 0 || !live {
        return ok(first);
    }
    let changed = store
        .wait_for(Topic::offer_state(&scid), wait, || {
            let now = store.offer_progress(&scid, &offer_id, &key)?;
            Ok(now.filter(|n| *n != first))
        })
        .await?;
    ok(changed.unwrap_or(first))
}

async fn inbox_put_pre(
    State(store): Shared,
    Path(address): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let write: InboxWrite = json_body(&bytes)?;
    let stored =
        store.inbox_put_pre(&address, &write, &incoming(&headers, &method, &uri, &bytes))?;
    Ok((StatusCode::CREATED, Json(stored)).into_response())
}

async fn inbox_put_joined(
    State(store): Shared,
    Path((scid, key_id)): Path<(String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let write: InboxWrite = json_body(&bytes)?;
    let stored = store.inbox_put_joined(
        &scid,
        &key_id,
        &write,
        &incoming(&headers, &method, &uri, &bytes),
    )?;
    Ok((StatusCode::CREATED, Json(stored)).into_response())
}

fn pre_header(headers: &HeaderMap) -> Option<&str> {
    headers.get(PRE_INBOX_HEADER).and_then(|v| v.to_str().ok())
}

/// One page of the live messages at `address` after the cursor `after`; with `wait`, held
/// until one is there or the time is up. No wait reads the page at once.
async fn messages(store: &Store, address: &str, after: u64, wait: u64) -> Answer {
    if wait == 0 {
        return ok(store.inbox_list(address, after)?);
    }
    let found = store
        .wait_for(Topic::inbox(address), wait, || {
            let list = store.inbox_list(address, after)?;
            Ok((!list.is_empty()).then_some(list))
        })
        .await?;
    ok(found.unwrap_or_default())
}

async fn inbox_list_pre(
    State(store): Shared,
    Path(address): Path<String>,
    Query(q): Query<HashMap<String, String>>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    let wait = wait_of(&q)?;
    let after = number(&q, "after")?.unwrap_or(0);
    let text =
        store.check_pre_reader(&address, pre_header(&headers), method.as_str(), uri.path())?;
    messages(&store, &text, after, wait).await
}

async fn inbox_list_joined(
    State(store): Shared,
    Path((scid, key_id)): Path<(String, String)>,
    Query(q): Query<HashMap<String, String>>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    let wait = wait_of(&q)?;
    let after = number(&q, "after")?.unwrap_or(0);
    store.check_joined_reader(&scid, &key_id, &incoming(&headers, &method, &uri, &[]))?;
    messages(&store, &joined_address(&scid, &key_id), after, wait).await
}

async fn inbox_ack_pre(
    State(store): Shared,
    Path((address, id)): Path<(String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    store.inbox_ack_pre(
        &address,
        pre_header(&headers),
        method.as_str(),
        uri.path(),
        &id,
    )?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

async fn inbox_ack_joined(
    State(store): Shared,
    Path((scid, key_id, id)): Path<(String, String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    store.inbox_ack_joined(&scid, &key_id, &incoming(&headers, &method, &uri, &[]), &id)?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

async fn get_record(
    State(store): Shared,
    Path(scid): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    match store.get_record(&scid, &incoming(&headers, &method, &uri, &[]))? {
        Some(record) => ok(record),
        None => Err(ApiError::not_found("no record yet")),
    }
}

async fn put_record(
    State(store): Shared,
    Path(scid): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let record: SealedRecord = json_body(&bytes)?;
    ok(store.put_record(&scid, &record, &incoming(&headers, &method, &uri, &bytes))?)
}

async fn post_request(
    State(store): Shared,
    Path(scid): Path<String>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    bytes: Result<Bytes, BytesRejection>,
) -> Answer {
    let bytes = body(bytes)?;
    let post: PostedRequest = json_body(&bytes)?;
    let posted = store.post_request(&scid, &post, &incoming(&headers, &method, &uri, &bytes))?;
    Ok((StatusCode::CREATED, Json(posted)).into_response())
}

async fn list_requests(
    State(store): Shared,
    Path(scid): Path<String>,
    Query(q): Query<HashMap<String, String>>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    let since = number(&q, "since")?.unwrap_or(0);
    ok(store.list_requests(&scid, since, &incoming(&headers, &method, &uri, &[]))?)
}

async fn delete_request(
    State(store): Shared,
    Path((scid, id)): Path<(String, String)>,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
) -> Answer {
    store.delete_request(&scid, &id, &incoming(&headers, &method, &uri, &[]))?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

/// `a == b` in a time that depends on the lengths only, so the feed token cannot be guessed
/// byte by byte from response times.
fn same_secret(a: &str, b: &str) -> bool {
    a.len() == b.len()
        && a.bytes()
            .zip(b.bytes())
            .fold(0u8, |diff, (x, y)| diff | (x ^ y))
            == 0
}

async fn feed(
    State(store): Shared,
    headers: HeaderMap,
    Query(q): Query<HashMap<String, String>>,
) -> Answer {
    let token = headers
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "));
    match (&store.settings.feed_token, token) {
        (Some(want), Some(got)) if same_secret(want, got) => {}
        _ => return Err(ApiError::unauthorized()),
    }
    let after = number(&q, "after")?.unwrap_or(0);
    let conn = store.db.lock()?;
    let mut stmt = conn.prepare_cached(
        "SELECT cursor, scid, seq, hash FROM feed WHERE cursor > ?1 ORDER BY cursor LIMIT ?2",
    )?;
    let items = stmt
        .query_map(params![to_sql(after)?, FEED_PAGE], |r| {
            Ok(json!({
                "cursor": from_sql(r.get(0)?),
                "scid": r.get::<_, String>(1)?,
                "seq": from_sql(r.get(2)?),
                "hash": r.get::<_, String>(3)?,
            }))
        })?
        .collect::<Result<Vec<Value>, _>>()?;
    let next = items
        .last()
        .and_then(|i| i["cursor"].as_u64())
        .unwrap_or(after);
    ok(json!({ "items": items, "next": next }))
}

#[cfg(test)]
mod tests {
    use super::{page_cache, same_secret, CACHE_AT_HEAD, CACHE_SETTLED};

    #[test]
    fn a_page_is_settled_only_when_it_ends_below_the_head() {
        assert_eq!(page_cache(0, 256, 300), CACHE_SETTLED);
        assert_eq!(page_cache(0, 256, 256), CACHE_SETTLED);
        assert_eq!(page_cache(0, 256, 255), CACHE_AT_HEAD);
        assert_eq!(page_cache(256, 45, 300), CACHE_AT_HEAD);
        assert_eq!(page_cache(0, 1, 0), CACHE_AT_HEAD);
        assert_eq!(page_cache(9, 0, 3), CACHE_AT_HEAD);
        assert_eq!(page_cache(u64::MAX, 0, 3), CACHE_AT_HEAD);
    }

    #[test]
    fn the_feed_token_matches_only_itself() {
        assert!(same_secret("tok-123", "tok-123"));
        assert!(!same_secret("tok-123", "tok-124"));
        assert!(!same_secret("tok-123", "tok-12"));
        assert!(!same_secret("", "x"));
    }
}
