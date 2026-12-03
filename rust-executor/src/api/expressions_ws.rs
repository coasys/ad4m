//! Expression WS-native handlers.

use serde_json::Value;
use std::future::Future;
use std::sync::Arc;

use crate::agent::capabilities::*;
use crate::helpers::build_expression_rendered;
use crate::languages::LanguageController;
use crate::types::*;

use super::guards::Guard;
use super::perspectives_ws::guarded_perspective;
use super::types::*;
use super::ws_handler::{HandlerMap, ParamExt, WsRpcError};

/// `expression.get`: the rendered expression, or `null` when unknown.
async fn get_expression(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    read_expression(params, false).await
}

/// `expression.getRaw`: the stored expression as a JSON string, or `null` when unknown.
async fn get_raw_expression(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    read_expression(params, true).await
}

async fn read_expression(params: Value, raw: bool) -> Result<Value, WsRpcError> {
    let url = params.require_str("url")?;
    Ok(
        match resolve_expression(url, loaded_language_expression).await? {
            Some((_, expr_json)) if raw => {
                Value::String(serde_json::to_string(&expr_json).unwrap_or_default())
            }
            Some((lang_address, expr_json)) => {
                serde_json::to_value(build_expression_rendered(&expr_json, &lang_address))?
            }
            None => Value::Null,
        },
    )
}

/// `perspective.getLinkedExpression { uuid, url }`: what `expression.get` answers for `url`,
/// when a link of the perspective names `url` as its source or target; else 404. The read a
/// bot has: its grant names spaces, and `expression.get` names none.
///
/// Only a link that counts (`proof.valid`) names an address, so a link claiming another
/// author opens nothing. A predicate does not count: it names the relation, not content.
/// The guard checks the perspective; the expression capability is checked here, so querying a
/// perspective alone reads no expression.
async fn get_linked_expression(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    ctx.require(&EXPRESSION_READ_CAPABILITY)
        .map_err(WsRpcError::forbidden)?;
    let url = params.require_str("url")?;
    let perspective = guarded_perspective(&params).await?;
    let named_as = [
        LinkQuery {
            source: Some(url.clone()),
            ..Default::default()
        },
        LinkQuery {
            target: Some(url.clone()),
            ..Default::default()
        },
    ];
    for query in &named_as {
        let links = perspective
            .get_links(query)
            .await
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
        if links.iter().any(|link| link.counts()) {
            return read_expression(params, false).await;
        }
    }
    Err(WsRpcError::not_found(format!(
        "No link of the perspective names {url}"
    )))
}

/// Most URLs one `expression.getMany` call may name.
pub(crate) const MAX_EXPRESSIONS_GET_MANY: usize = 200;

/// Most expression lookups one `expression.getMany` call runs at once.
const GET_MANY_CONCURRENCY: usize = 16;

/// `expression.getMany { urls }` → one entry per URL, in order: what
/// `expression.get` returns for it, or `{ code, message }` where it fails.
/// More than [`MAX_EXPRESSIONS_GET_MANY`] URLs → 400.
async fn get_many_expressions(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: ExpressionManyRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    if body.urls.len() > MAX_EXPRESSIONS_GET_MANY {
        return Err(WsRpcError::bad_request(format!(
            "`urls` holds {} entries; the limit is {}",
            body.urls.len(),
            MAX_EXPRESSIONS_GET_MANY
        )));
    }
    Ok(serde_json::to_value(
        get_many_entries(body.urls, loaded_language_expression).await,
    )?)
}

/// `get_many_expressions` over any `lookup`: entry `i` is `resolve_expression(urls[i])`.
// Owned URLs and a `Clone` lookup: a stream over borrowed URLs makes the
// handler future lifetime-generic, which the `Send` bound on handlers rejects.
async fn get_many_entries<F, Fut>(urls: Vec<String>, lookup: F) -> Vec<Option<ExpressionManyEntry>>
where
    F: Fn(String, String) -> Fut + Clone,
    Fut: Future<Output = Result<Option<Value>, String>>,
{
    use futures::stream::StreamExt;
    futures::stream::iter(urls.into_iter().map(|url| {
        let fut = resolve_expression(url, lookup.clone());
        async move {
            match fut.await {
                Ok(Some((lang_address, expr_json))) => Some(ExpressionManyEntry::Found(
                    build_expression_rendered(&expr_json, &lang_address),
                )),
                Ok(None) => None,
                Err(e) => Some(ExpressionManyEntry::Failed(ExpressionLookupError {
                    code: e.code,
                    message: e.message,
                })),
            }
        }
    }))
    .buffered(GET_MANY_CONCURRENCY)
    .collect()
    .await
}

/// The stored expression at `url` (URL-decoded first) with its language
/// address, read through `lookup(language, address)`; `None` when the URL does
/// not parse or `lookup` finds nothing. A failed lookup is a 500 naming the URL.
async fn resolve_expression<F, Fut>(
    url: String,
    lookup: F,
) -> Result<Option<(String, Value)>, WsRpcError>
where
    F: FnOnce(String, String) -> Fut,
    Fut: Future<Output = Result<Option<Value>, String>>,
{
    let decoded_url = urlencoding::decode(&url)
        .map(|s| s.into_owned())
        .unwrap_or(url);
    let Ok((lang_address, expression_address)) = LanguageController::parse_expr_url(&decoded_url)
    else {
        return Ok(None);
    };
    match lookup(lang_address.clone(), expression_address).await {
        Ok(found) => Ok(found.map(|expr_json| (lang_address, expr_json))),
        Err(e) => Err(WsRpcError::internal(format!(
            "Failed to get expression {}: {}",
            decoded_url, e
        ))),
    }
}

/// The expression at `address` in a loaded language (or a literal); `None`
/// when the language is not loaded.
async fn loaded_language_expression(
    lang_address: String,
    address: String,
) -> Result<Option<Value>, String> {
    let controller = LanguageController::global_instance();
    if lang_address != "literal" && !controller.is_language_loaded(&lang_address).await {
        return Ok(None);
    }
    controller
        .get_expression(&lang_address, &address)
        .await
        .map_err(|e| e.to_string())
}

async fn create_expression(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: CreateExpressionRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let controller = LanguageController::global_instance();
    let content_json: serde_json::Value =
        serde_json::from_str(&body.content).unwrap_or(Value::String(body.content));
    let agent_context = ctx.acts_as();

    let url = controller
        .expression_create(&body.language_address, content_json, &agent_context)
        .await
        .map_err(|e| {
            WsRpcError::internal(format!(
                "Failed to create expression on {}: {}",
                body.language_address, e
            ))
        })?;

    Ok(Value::String(url))
}

async fn get_interactions(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let url = params.require_str("url")?;
    let decoded_url = urlencoding::decode(&url)
        .map(|s| s.into_owned())
        .unwrap_or(url);

    let controller = LanguageController::global_instance();
    if let Ok((lang_address, _)) = LanguageController::parse_expr_url(&decoded_url) {
        if controller.is_language_loaded(&lang_address).await {
            let interactions = controller
                .expression_interactions(&decoded_url)
                .await
                .map_err(|e| {
                    WsRpcError::internal(format!(
                        "Failed to get expression interactions for {}: {}",
                        decoded_url, e
                    ))
                })?;
            return Ok(serde_json::to_value(interactions)?);
        }
    }

    Ok(serde_json::to_value(Vec::<InteractionMeta>::new())?)
}

async fn interact_expression(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let url = params.require_str("url")?;
    let body: InteractionCallWrapper = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let decoded_url = urlencoding::decode(&url)
        .map(|s| s.into_owned())
        .unwrap_or(url.clone());

    let controller = LanguageController::global_instance();
    if let Ok((lang_address, _)) = LanguageController::parse_expr_url(&decoded_url) {
        if controller.is_language_loaded(&lang_address).await {
            match controller
                .expression_interact(&decoded_url, &body.interaction_call, &ctx.acts_as())
                .await
            {
                Ok(Some(result)) => return Ok(Value::String(result)),
                Ok(None) => return Ok(Value::String("null".to_string())),
                Err(e) => {
                    return Err(WsRpcError::internal(format!(
                        "expression_interact failed for {}: {}",
                        decoded_url, e
                    )));
                }
            }
        }
    }

    Err(WsRpcError::not_found(format!(
        "Language not loaded for expression URL: {}",
        decoded_url
    )))
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    let read = || Guard::Cap(EXPRESSION_READ_CAPABILITY.clone());
    map.method::<ExpressionUrlRequest, Option<ExpressionRendered>>(
        "expression.get",
        get_expression,
    )
    .read()
    .guard(read());
    map.method::<ExpressionUrlRequest, Option<String>>("expression.getRaw", get_raw_expression)
        .read()
        .guard(read());
    map.method::<ExpressionManyRequest, Vec<Option<ExpressionManyEntry>>>(
        "expression.getMany",
        get_many_expressions,
    )
    .read()
    .guard(read());
    map.method::<PerspectiveLinkedExpressionRequest, Option<ExpressionRendered>>(
        "perspective.getLinkedExpression",
        get_linked_expression,
    )
    .read()
    .guard(Guard::perspective(perspective_query_capability));
    // The caller signs the new expression as itself (`ctx.acts_as()`).
    map.method::<CreateExpressionRequest, String>("expression.create", create_expression)
        .guard(Guard::Cap(EXPRESSION_CREATE_CAPABILITY.clone()));
    map.method::<ExpressionUrlRequest, Vec<InteractionMeta>>(
        "expression.interactions",
        get_interactions,
    )
    .read()
    .guard(read());
    // The interaction's result, JSON-encoded (`"null"` when it returns nothing).
    map.method::<ExpressionInteractRequest, String>("expression.interact", interact_expression)
        .guard(Guard::Cap(EXPRESSION_UPDATE_CAPABILITY.clone()));
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// `good` stores one expression per address, `missing` stores none and
    /// `broken` fails every read.
    async fn fake_lookup(language: String, address: String) -> Result<Option<Value>, String> {
        match language.as_str() {
            "good" => Ok(Some(json!({
                "author": "did:key:alice",
                "timestamp": "2026-10-14T00:00:00Z",
                "data": { "address": address },
                "proof": { "key": "k", "signature": "s", "valid": true },
            }))),
            "missing" => Ok(None),
            _ => Err(format!("{language} is broken")),
        }
    }

    /// What one `expression.get` call answers for `url`, as a `getMany` entry.
    async fn get_one(url: &str) -> Value {
        match resolve_expression(url.to_string(), fake_lookup).await {
            Ok(Some((language, expr))) => {
                serde_json::to_value(build_expression_rendered(&expr, &language)).unwrap()
            }
            Ok(None) => Value::Null,
            Err(e) => json!({ "code": e.code, "message": e.message }),
        }
    }

    #[tokio::test]
    async fn get_many_answers_what_get_answers_per_url() {
        let urls: Vec<String> = [
            "good://a",
            "good%3A%2F%2Fencoded%20address",
            "missing://x",
            "broken://y",
            "broken%3A%2F%2Fz",
            "no-scheme",
            "good://a",
        ]
        .iter()
        .map(|u| u.to_string())
        .collect();

        let many = serde_json::to_value(get_many_entries(urls.clone(), fake_lookup).await).unwrap();
        let mut each = Vec::new();
        for url in &urls {
            each.push(get_one(url).await);
        }
        assert_eq!(many, Value::Array(each));

        // The encoded URL is decoded before the lookup, as `expression.get` does.
        assert_eq!(many[1]["data"], json!("{\"address\":\"encoded address\"}"));
        assert_eq!(many[2], Value::Null);
        assert_eq!(
            many[4],
            json!({ "code": 500, "message": "Failed to get expression broken://z: broken is broken" })
        );
        assert_eq!(many[5], Value::Null);
    }

    /// Entries come back in URL order even when later lookups finish first.
    #[tokio::test]
    async fn get_many_keeps_url_order_when_later_lookups_finish_first() {
        let urls: Vec<String> = (0..6).map(|i| format!("good://{i}")).collect();
        let slower_first = |language: String, address: String| async move {
            let i: u64 = address.parse().unwrap();
            tokio::time::sleep(std::time::Duration::from_millis((6 - i) * 10)).await;
            fake_lookup(language, address).await
        };

        let many = serde_json::to_value(get_many_entries(urls, slower_first).await).unwrap();
        let addresses: Vec<Value> = (0..6)
            .map(|i| json!(format!("{{\"address\":\"{i}\"}}")))
            .collect();
        assert_eq!(
            many.as_array()
                .unwrap()
                .iter()
                .map(|e| e["data"].clone())
                .collect::<Vec<_>>(),
            addresses
        );
    }

    #[test]
    fn a_failed_entry_round_trips_as_failed() {
        let wire = json!([null, { "code": 500, "message": "m" }]);
        let entries: Vec<Option<ExpressionManyEntry>> = serde_json::from_value(wire).unwrap();
        assert!(entries[0].is_none());
        assert!(matches!(
            &entries[1],
            Some(ExpressionManyEntry::Failed(e)) if *e == ExpressionLookupError { code: 500, message: "m".into() }
        ));
    }
}
