//! Agent WS-native handlers.
//!
//! 19 handlers covering agent info, auth, trust, entanglement, and profile.

use serde::Deserialize;
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::*;
use crate::agent::grants::{GrantError, Grants};
use crate::agent::{
    did_document_for_context, AgentContext, AgentService, AgentSignature as InternalAgentSignature,
};
use crate::entanglement_service::{
    add_entanglement_proofs, delete_entanglement_proof, get_entanglement_proofs, sign_device_key,
};
use crate::events::Event;
use crate::holochain_service::conductor_startup::spawn_conductor_startup;
use crate::languages::LanguageController;
use crate::pubsub::get_global_pubsub;
use crate::types::domain::Perspective as DomainPerspective;
use crate::types::*;

use super::guards::{Guard, IdParam, Owner};
use super::types::*;
use super::ws_handler::{HandlerMap, NoParams, ParamExt, WsRpcError};

/// Convert a client-supplied profile link into the decorated form, **deriving
/// the validity verdict on this replica** rather than believing the caller.
///
/// The wire type [`ExpressionProof`] carries only `key` and `signature`: it has
/// no validity field, precisely so that a peer cannot assert one.
/// `LinkExpressionInput` does carry `valid`/`invalid`, and copying them across
/// re-introduces by hand the field the wire format deliberately omits — a
/// caller could then hand us a garbage signature with `valid: true` and we
/// would store that verdict. Routing through
/// `DecoratedLinkExpression::from((LinkExpression, LinkStatus))` runs
/// `verify()` here and fails closed when verification errors, which is what
/// every other ingest path already does.
///
/// A missing key or signature is still accepted, as before — it simply cannot
/// verify, so it lands as `valid: false`. This is deliberately not an error:
/// rejecting the write would change which profile updates succeed, and the
/// defect being fixed is the trustworthiness of the verdict, not the
/// tolerance of the endpoint.
fn link_expression_input_to_decorated(lei: &LinkExpressionInput) -> DecoratedLinkExpression {
    let unverified = LinkExpression {
        author: lei.author.clone(),
        timestamp: lei.timestamp.clone(),
        data: Link {
            source: lei.data.source.clone(),
            target: lei.data.target.clone(),
            predicate: lei.data.predicate.clone(),
        },
        proof: ExpressionProof {
            key: lei.proof.key.clone().unwrap_or_default(),
            signature: lei.proof.signature.clone().unwrap_or_default(),
            anchor: lei.proof.anchor,
        },
        status: lei.status.clone(),
    };
    // `LinkStatus::Shared` is the enum's own `#[default]`, and the conversion
    // stores `Some(status)`. Profile links from a client that sent no status
    // therefore become `SHARED` instead of staying `None`, which matches what
    // every other link in the store looks like.
    let status = lei.status.clone().unwrap_or_default();
    DecoratedLinkExpression::from((unverified, status))
}

// ── Handlers ────────────────────────────────────────────────────────────────

/// agent.get — current agent info + status + lock state
async fn get_agent(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // Multi-user mode: extract user DID from JWT token if present
    if let Some(did) = ctx.user_did().map(str::to_string) {
        AgentService::wallet_key_for_did(&did)
            .map_err(|e| WsRpcError::internal(format!("User agent not available: {}", e)))?;

        let agent = match AgentService::load_managed_agent_profile(&did) {
            Ok(Some(profile)) => profile,
            Ok(None) | Err(_) => Agent {
                did,
                direct_message_language: None,
                perspective: Some(DomainPerspective { links: vec![] }),
            },
        };
        return Ok(serde_json::to_value(with_identity(agent).await)?);
    }

    // Fallback to main agent for admin/legacy mode.
    let agent = AgentService::with_mutable_global_instance(|agent_service| {
        agent_service.ensure_main_agent_loaded();
        let mut agent = agent_service
            .agent
            .clone()
            .ok_or_else(|| WsRpcError::not_found("Agent not found"))?;
        if agent.perspective.is_some() {
            if let Some(p) = agent.perspective.as_mut() {
                p.verify_link_signatures()
            }
        }
        Ok::<Agent, WsRpcError>(agent)
    })?;

    Ok(serde_json::to_value(with_identity(agent).await)?)
}

/// `agent.get`'s answer: the profile, and the `did:scid` its device key speaks for (`null` once
/// a revocation of the key reaches the log's trusted seq).
async fn with_identity(agent: Agent) -> crate::identity::types::AgentWithIdentity {
    let identity = crate::identity::service::identity_of_agent(&agent.did).await;
    crate::identity::types::AgentWithIdentity { agent, identity }
}

/// agent.apps — the grants of the agent the caller acts as: a user lists the apps (and
/// logins) on their own agent, the operator and main-agent apps those on the main agent.
async fn get_apps(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    apps_of(&ctx)
}

/// The app list of the agent the caller acts as, as clients see it: no tokens. An
/// operator-role grant shows to the operator alone; an app on the main agent it sits on
/// must not learn its request id (`Owns` refuses it there too).
fn apps_of(ctx: &RequestContext) -> Result<Value, WsRpcError> {
    let apps: Vec<crate::types::Apps> = Grants::global()
        .list(&ctx.acts_as())
        .iter()
        .filter(|grant| !grant.is_operator() || ctx.is_operator())
        .map(|grant| grant.as_app())
        .collect();
    Ok(serde_json::to_value(apps)?)
}

/// agent.byDid — get agent by DID
async fn get_agent_by_did(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let did = params.require_str("did")?;
    agent_by_did(&did).await
}

/// Most DIDs one `agent.byDIDs` call may name.
pub(crate) const MAX_AGENTS_BY_DIDS: usize = 200;

/// Most agent-language lookups one `agent.byDIDs` call runs at once.
pub(crate) const AGENTS_BY_DIDS_CONCURRENCY: usize = 16;

/// `agent.byDIDs { dids }` → one entry per input DID, in input order: the
/// agent as `agent.byDid` returns it, or `null` when the DID is unknown.
/// A lookup that fails fails the whole call (500 naming the DID), as it
/// fails `agent.byDid`. Each distinct DID is looked up once. More than
/// [`MAX_AGENTS_BY_DIDS`] DIDs → 400.
async fn get_agents_by_dids(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: AgentsByDidsRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    if body.dids.len() > MAX_AGENTS_BY_DIDS {
        return Err(WsRpcError::bad_request(format!(
            "`dids` holds {} entries; the limit is {}",
            body.dids.len(),
            MAX_AGENTS_BY_DIDS
        )));
    }

    let agents =
        lookup_agents_by_dids(&body.dids, |did| async move { agent_by_did(&did).await }).await?;
    Ok(Value::Array(agents))
}

/// Looks up each distinct DID of `dids` once through `lookup`, at most
/// [`AGENTS_BY_DIDS_CONCURRENCY`] at a time, and returns one entry per input
/// DID in input order. The first failed lookup fails the call with a 500
/// naming the DID; `Ok(Value::Null)` (unknown DID) stays `null`.
async fn lookup_agents_by_dids<F, Fut>(dids: &[String], lookup: F) -> Result<Vec<Value>, WsRpcError>
where
    F: Fn(String) -> Fut,
    Fut: std::future::Future<Output = Result<Value, WsRpcError>>,
{
    use futures::stream::{StreamExt, TryStreamExt};

    let mut unique: Vec<&str> = Vec::new();
    for did in dids {
        if !unique.contains(&did.as_str()) {
            unique.push(did);
        }
    }
    // Owned DIDs: a stream over `&str` makes the handler future's
    // closure lifetime-generic, which the `Send` bound on handlers rejects.
    let owned: Vec<String> = unique.iter().map(|did| did.to_string()).collect();
    let found: Vec<Value> = futures::stream::iter(owned.into_iter().map(|did: String| {
        let fut = lookup(did.clone());
        async move {
            fut.await.map_err(|e| {
                WsRpcError::internal(format!(
                    "agent.byDIDs: lookup of {did} failed: {}",
                    e.message
                ))
            })
        }
    }))
    .buffered(AGENTS_BY_DIDS_CONCURRENCY)
    .try_collect()
    .await?;
    let by_did: std::collections::HashMap<&str, Value> = unique.into_iter().zip(found).collect();
    Ok(dids
        .iter()
        .map(|did| by_did[did.as_str()].clone())
        .collect())
}

/// Shared body of `agent.byDid` and `agent.byDIDs`.
async fn agent_by_did(did: &str) -> Result<Value, WsRpcError> {
    let did = did.to_string();

    // Check if DID matches main agent
    let did_match = {
        let agent_instance = AgentService::global_instance();
        let agent_service = agent_instance
            .lock()
            .map_err(|_| WsRpcError::internal("Agent service unavailable"))?;
        let agent_ref = agent_service
            .as_ref()
            .ok_or_else(|| WsRpcError::internal("Agent not initialized"))?;
        match &agent_ref.did {
            Some(existing) => did == *existing,
            None => false,
        }
    };

    if !did_match {
        let controller = LanguageController::global_instance();
        let agent_lang = controller.get_agent_language().await;
        if let Ok(lang) = agent_lang {
            let lang_address = lang.address().to_string();
            match controller.get_expression(&lang_address, &did).await {
                Ok(Some(expr_json)) => {
                    let agent: Option<Agent> = serde_json::from_value(
                        expr_json.get("data").cloned().unwrap_or(Value::Null),
                    )
                    .ok();
                    let agent = agent.map(|mut a| {
                        if a.perspective.is_some() {
                            if let Some(p) = a.perspective.as_mut() {
                                p.verify_link_signatures()
                            }
                        }
                        a
                    });
                    Ok(serde_json::to_value(agent)?)
                }
                Ok(None) => Ok(Value::Null),
                Err(e) => {
                    log::warn!("agentByDID: failed to get expression for {}: {}", did, e);
                    Err(WsRpcError::internal(format!(
                        "agentByDID: failed to get expression for {}: {}",
                        did, e
                    )))
                }
            }
        } else {
            Ok(Value::Null)
        }
    } else {
        let agent = AgentService::with_mutable_global_instance(|agent_service| {
            agent_service.ensure_main_agent_loaded();
            agent_service.agent.clone()
        });
        Ok(serde_json::to_value(agent)?)
    }
}

/// agent.updateProfile — update DM language and/or public perspective
async fn update_profile(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: UpdateProfileRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    // A user session updates the user's own profile, never the main agent's.
    if let Some(did) = ctx.user_did().map(str::to_string) {
        let agent = update_user_profile(did, body).await?;
        publish_agent_updated(&agent).await;
        return Ok(serde_json::to_value(agent)?);
    }

    if let Some(dm_lang) = body.dm_language {
        AgentService::with_mutable_global_instance(|agent_service| {
            if let Some(ref mut agent) = agent_service.agent {
                agent.direct_message_language = Some(dm_lang.clone());
                if let Some(ref passphrase) = agent_service.passphrase {
                    agent_service.save(passphrase.clone());
                }
            }
        });

        if let Err(e) = AgentService::publish_agent_to_language(&AgentContext::main_agent()).await {
            log::warn!(
                "Failed to publish agent expression after DM language update: {}",
                e
            );
        }
    }

    if let Some(pub_persp) = body.public_perspective {
        let decorated_links: Vec<DecoratedLinkExpression> = pub_persp
            .links
            .iter()
            .map(link_expression_input_to_decorated)
            .collect();

        AgentService::with_mutable_global_instance(|agent_service| {
            if let Some(ref mut agent) = agent_service.agent {
                agent.perspective = Some(DomainPerspective {
                    links: decorated_links,
                });
                if let Some(ref passphrase) = agent_service.passphrase {
                    agent_service.save(passphrase.clone());
                }
            }
        });

        if let Err(e) = AgentService::publish_agent_to_language(&AgentContext::main_agent()).await {
            log::warn!(
                "Failed to publish agent expression after profile update: {}",
                e
            );
        }
    }

    let agent = AgentService::with_global_instance(|agent_service| {
        agent_service
            .agent
            .clone()
            .ok_or_else(|| WsRpcError::not_found("Agent not found"))
    })?;
    publish_agent_updated(&agent).await;
    Ok(serde_json::to_value(agent)?)
}

/// Applies an `agent.updateProfile` request to a user's own profile: one load, one store,
/// one publish. Fields the request leaves out keep their stored values. The DID is the
/// session's agent, never the stored profile's.
async fn update_user_profile(did: String, body: UpdateProfileRequest) -> Result<Agent, WsRpcError> {
    AgentService::wallet_key_for_did(&did)
        .map_err(|e| WsRpcError::internal(format!("User agent not available: {}", e)))?;
    let stored = AgentService::load_managed_agent_profile(&did)
        .map_err(|e| WsRpcError::internal(format!("Failed to load user profile: {}", e)))?
        .unwrap_or_default();

    let agent = Agent {
        did: did.clone(),
        direct_message_language: body.dm_language.or(stored.direct_message_language),
        perspective: match body.public_perspective {
            Some(perspective) => Some(DomainPerspective {
                links: perspective
                    .links
                    .iter()
                    .map(link_expression_input_to_decorated)
                    .collect(),
            }),
            None => stored.perspective,
        },
    };
    AgentService::store_managed_agent_profile(&did, &agent)
        .map_err(|e| WsRpcError::internal(format!("Failed to store user profile: {}", e)))?;

    if let Err(e) = AgentService::publish_agent_to_language(&AgentContext::managed(did)).await {
        log::warn!(
            "Failed to publish updated user profile to agent language: {}",
            e
        );
    }
    Ok(agent)
}

/// Announces a changed profile on `agent-updated`, to the agent whose profile it is.
async fn publish_agent_updated(agent: &Agent) {
    get_global_pubsub()
        .await
        .publish_event(Event::agent_updated(agent));
}

/// Publishes the main agent to the agent language without holding up the caller, and wakes
/// the read of its device inbox (the wallet is unlocked now).
///
/// The publish is best-effort (a failure is only logged) and reaches a remote
/// server, so awaiting it made generate/unlock take as long as that server took
/// to answer or time out. `publish_agent_to_language` serializes publishes, so a
/// profile update made right after this still wins.
fn spawn_main_agent_publish() {
    crate::identity::inbox::wake();
    crate::rt::spawn(async {
        if let Err(e) = AgentService::publish_agent_to_language(&AgentContext::main_agent()).await {
            log::warn!("Error publishing agent expression: {}", e);
        }
    });
}

/// agent.generate — create the main agent's keys and DID on first run.
/// Refuses (409) when the agent is already initialised — the notion
/// `agent.status` reports as `isInitialized`; unlock it instead. Always the
/// main agent: the `Executor` guard keeps sessions acting as a managed user
/// out entirely.
async fn generate_agent(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: GenerateAgentRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    // The agent's direct message language comes from the seed. A folder without
    // `mainnet_seed.seed` starts with no seed loaded: refuse before any key is made, rather
    // than panic inside the agent lock with the keys half written.
    if !crate::runtime_service::RuntimeService::is_loaded() {
        return Err(WsRpcError::conflict(
            "no bootstrap seed is loaded: the data folder has no mainnet_seed.seed. \
             Run `ad4m-executor init` on it, then restart the executor",
        ));
    }

    let mut agent = AgentService::with_mutable_global_instance(|agent_service| {
        // Inside the lock so a concurrent generate cannot slip between the
        // check and the write: re-generating would replace the agent's keys
        // (and its DID) under a caller that only found it uninitialised a
        // moment ago.
        if agent_service.is_initialized() {
            return Err(WsRpcError::conflict(
                "the agent is already initialised; unlock it with agent.unlock instead",
            ));
        }
        agent_service.create_new_keys();

        let dm_language = crate::runtime_service::RuntimeService::with_global_instance(|rt| {
            rt.get_direct_message_language()
        });
        if let Some(ref mut agent) = agent_service.agent {
            agent.direct_message_language = Some(dm_language);
        }

        agent_service.save(body.passphrase.clone());
        agent_service.passphrase = Some(body.passphrase.clone());

        Ok(agent_service.dump().clone())
    })?
    .with_identity()
    .await;

    let mut init_errors: Vec<String> = Vec::new();
    let config = crate::config::get_global_config();
    let language_language_only = config.language_language_only.unwrap_or(false);

    if config.run_holochain.unwrap_or(true) {
        let startup = spawn_conductor_startup(body.passphrase.clone());
        if let Err(e) = startup.load_core_languages(language_language_only).await {
            log::error!("Error loading system languages: {:?}", e);
            init_errors.push(format!("Failed to load system languages: {}", e));
        } else {
            log::info!("System languages loaded");
        }
    } else {
        log::info!("Skipping Holochain conductor (run_holochain=false)");
        if let Err(e) = LanguageController::global_instance()
            .load_core_system_languages(language_language_only)
            .await
        {
            log::error!("Error loading system languages: {:?}", e);
            init_errors.push(format!("Failed to load system languages: {}", e));
        } else {
            log::info!("System languages loaded");
        }
    }

    spawn_main_agent_publish();

    if !init_errors.is_empty() {
        agent.error = Some(init_errors.join("; "));
    }

    get_global_pubsub()
        .await
        .publish_event(Event::agent_status(&agent));

    log::info!("AD4M init complete");
    Ok(serde_json::to_value(agent)?)
}

/// agent.lock — lock agent. The passphrase is the one the executor was unlocked
/// with; another one is refused (403) and changes nothing.
async fn lock_agent(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: LockAgentRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent = AgentService::with_mutable_global_instance(|agent_service| {
        agent_service
            .lock(body.passphrase.clone())
            .map(|_| agent_service.dump().clone())
    })
    .map_err(|e| WsRpcError::forbidden(e.to_string()))?
    .with_identity()
    .await;

    get_global_pubsub()
        .await
        .publish_event(Event::agent_status(&agent));

    Ok(serde_json::to_value(agent)?)
}

/// agent.unlock — unlock agent
async fn unlock_agent(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: UnlockAgentRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent = unlock_main_agent(body.passphrase).await?;
    Ok(serde_json::to_value(agent)?)
}

/// Unlocks the main agent's wallet with `passphrase`, then starts what an
/// unlocked agent needs (system languages, the Holochain conductor, the
/// agent's profile publish) and announces the new status. Shared by
/// `agent.unlock` and the executor's own unlock at startup
/// ([`crate::unlock_agent_at_startup`]). Errs when the wallet rejects the
/// passphrase; the returned status carries `error` when the wallet stayed
/// locked or a service failed to start.
pub(crate) async fn unlock_main_agent(passphrase: String) -> Result<AgentStatus, WsRpcError> {
    let agent_instance = AgentService::global_instance();
    {
        let mut agent_service = agent_instance
            .lock()
            .map_err(|_| WsRpcError::internal("Agent service unavailable"))?;
        let agent_ref = agent_service
            .as_mut()
            .ok_or_else(|| WsRpcError::internal("Agent not initialized"))?;
        agent_ref
            .unlock(passphrase.clone())
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
    }

    let mut init_errors: Vec<String> = Vec::new();

    let is_unlocked = agent_instance
        .lock()
        .map_err(|_| WsRpcError::internal("Agent service unavailable"))?
        .as_ref()
        .ok_or_else(|| WsRpcError::internal("Agent not initialized"))?
        .is_unlocked();

    if is_unlocked {
        // The wallet now lists the retired keys: finish the moves of a re-key the process
        // did not live through, once the perspectives are open.
        crate::identity::rekey::finish_moves_at_start();

        let config = crate::config::get_global_config();
        let language_language_only = config.language_language_only.unwrap_or(false);

        if config.run_holochain.unwrap_or(true) {
            let startup = spawn_conductor_startup(passphrase);
            if let Err(e) = startup.load_core_languages(language_language_only).await {
                log::error!("Error loading system languages: {:?}", e);
                init_errors.push(format!("Failed to load system languages: {}", e));
            } else {
                log::info!("System languages loaded");
            }
        } else {
            log::info!("Skipping Holochain conductor (run_holochain=false)");
            if let Err(e) = LanguageController::global_instance()
                .load_core_system_languages(language_language_only)
                .await
            {
                log::error!("Error loading system languages: {:?}", e);
                init_errors.push(format!("Failed to load system languages: {}", e));
            } else {
                log::info!("System languages loaded");
            }
        }

        log::info!("AD4M init complete");

        // The main agent's profile, then every managed user's, so the profiles an earlier
        // agent language held reach the configured store.
        crate::rt::spawn(async {
            if let Err(e) =
                AgentService::publish_agent_to_language(&AgentContext::main_agent()).await
            {
                log::warn!("Error publishing agent expression: {}", e);
            }
            AgentService::publish_managed_profiles().await;
        });
    }

    let mut agent = {
        let agent_service = agent_instance
            .lock()
            .map_err(|_| WsRpcError::internal("Agent service unavailable"))?;
        let agent_ref = agent_service
            .as_ref()
            .ok_or_else(|| WsRpcError::internal("Agent not initialized"))?;
        agent_ref.dump().clone()
    }
    .with_identity()
    .await;

    if !is_unlocked {
        agent.error = Some("Failed to unlock agent".to_string());
    } else if !init_errors.is_empty() {
        agent.error = Some(init_errors.join("; "));
    }

    get_global_pubsub()
        .await
        .publish_event(Event::agent_status(&agent));

    Ok(agent)
}

/// agent.sign — sign a message
async fn sign_message(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SignMessageRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    // A user session signs as the user, never as the main agent.
    let sig = InternalAgentSignature::from_message_for_context(body.message, &ctx.acts_as())
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    let out: AgentSignature = sig.into();
    Ok(serde_json::to_value(out)?)
}

/// The grant `agent.removeApp` removes: its `id` param, a token or a request id.
const REMOVED_GRANT: IdParam = IdParam::Field(&["id"]);

/// The grant `agent.revokeToken` revokes: its `token` param, a token or a request id.
const REVOKED_GRANT: IdParam = IdParam::Field(&["token"]);

/// agent.removeApp — deletes an app's grant: its token stops working at once (a missing grant
/// refuses as a revoked one does, #396) and leaves the app list. The guard (`Owns { Grant }`)
/// checked that the caller's agent owns it, or that the caller is the operator.
async fn remove_app(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let request_id = REMOVED_GRANT.require(&params)?;
    Grants::global()
        .remove(&Grants::global().find(&request_id))
        .map_err(grant_error)?;
    apps_of(&ctx)
}

// ── Auth ──

/// agent.requestCapability — an app asks to act as an agent: the main agent, or the managed
/// agent that `agent` names (#1399). Returns the request id that `agent.generateJwt` redeems.
async fn request_capability(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: RequestCapabilityRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let target = requested_agent(body.agent.as_deref()).map_err(WsRpcError::bad_request)?;
    let auth_info: AuthInfo = body
        .auth_info
        .try_into()
        .map_err(|e: String| WsRpcError::bad_request(e))?;
    // Dev-mode auto-permit speaks for the operator, who owns only the main agent: a request
    // on a managed agent always waits for that agent's owner (#1399).
    let operator_owns_target = target.is_main_agent();
    let request_id = crate::agent::capabilities::request_capability(auth_info.clone(), target)
        .await
        .map_err(|e| match e {
            RequestCapabilityError::Invalid(e) => WsRpcError::bad_request(e),
            RequestCapabilityError::Busy(e) => WsRpcError::too_many_requests(e),
        })?;

    if operator_owns_target && crate::config::auto_permit_cap_requests() {
        log::debug!(
            "🔐 auto-permitting capability request (request_id={}, app_name={:?})",
            request_id,
            auth_info.app_name
        );
        let random_number_challenge =
            crate::agent::capabilities::permit_capability(AuthInfoExtended {
                request_id: request_id.clone(),
                auth: auth_info,
            })
            .map_err(WsRpcError::internal)?;

        // Dev-mode auto-permit needs `rand` to call agent.generateJwt.
        // Print it to stdout ONLY when AD4M_LOG_SECRETS=1 (dev opt-in),
        // matching the gate used by the MCP auth tools. Wire response
        // stays Value::String(request_id) so existing clients and the
        // integration tests are unaffected. Non-opt-in operators still see
        // a diagnostic log line telling them how to obtain the value.
        if std::env::var("AD4M_LOG_SECRETS")
            .map(|v| v == "1")
            .unwrap_or(false)
        {
            println!(
                "AD4M_LOG_SECRETS=1: auto-permitted request_id={} rand={}",
                request_id, random_number_challenge
            );
        } else {
            log::debug!(
                "🔐 capability request auto-permitted (request_id={}, rand=<redacted; set AD4M_LOG_SECRETS=1 to print>)",
                request_id
            );
        }
        // Fall through to Value::String(request_id) below.
    }

    Ok(Value::String(request_id))
}

/// agent.permitCapability — the owner of the agent a request names approves it, with the
/// capabilities in `auth` (which may be fewer than the app asked for), and gets the code
/// the app redeems. The guard (`Owns { Request }`, D12) checked that the caller is the
/// operator or acts as that agent with AGENT_PERMIT; a request for another agent is 404.
/// An approver grants no more than it holds itself (`permit_capability_within`).
async fn permit_capability_handler(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    // The request the guard checked.
    let request_id = PERMITTED_REQUEST_ID.require(&params)?;
    let body: PermitCapabilityRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let mut auth: AuthInfoExtended = serde_json::from_str(&body.auth)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid auth info: {}", e)))?;
    // Defence in depth: the handler acts on the id the guard checked. A body with two
    // `requestId` keys never gets here, because serde's derive refuses the duplicate (400).
    auth.request_id = request_id;
    let missing = || {
        WsRpcError::not_found(
            "No pending request has this id; it may have expired. The app must request access \
             again",
        )
    };
    // An approver grants no more than it holds itself.
    let held = ctx.session.capabilities();
    if let Some(approved) = &auth.auth.capabilities {
        if crate::agent::capabilities::caps_within(&held, approved).is_empty() {
            return Err(WsRpcError::forbidden(
                "None of the approved capabilities is within this session's own",
            ));
        }
    }
    // A key-bound session's approval binds the grant the same way (delegated): the app's
    // token ends with the device and the identity, as the approving session's would.
    let random_number_challenge = crate::agent::capabilities::permit_capability_within(
        auth,
        &held,
        ctx.session.grant().map(|g| &**g),
    )
    .map_err(|_| missing())?;
    Ok(Value::String(random_number_challenge))
}

/// The request `agent.permitCapability` approves: `requestId` in its `auth` param, a JSON
/// string. Missing (400) when `auth` is not a JSON object with a string `requestId`.
const PERMITTED_REQUEST_ID: IdParam = IdParam::InJson {
    param: "auth",
    field: "requestId",
};

/// agent.generateJwt — generate JWT
async fn generate_jwt(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: GenerateJwtRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let cap_token = generate_capability_token(body.request_id, body.rand)
        .await
        .map_err(WsRpcError::internal)?;
    Ok(Value::String(cap_token.expose_once()))
}

/// agent.revokeToken — revokes a grant: its token stops working and its sockets close. The
/// guard (`Owns { Grant }`) checked that the caller's agent owns it, or that the caller is the
/// operator: a value that names no grant the caller may manage is 404, not a silent success
/// (#1060).
async fn revoke_token(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // The SDK sends the app's request id here; the field name promises the JWT. Both work,
    // for an app's grant and a login's.
    let token = REVOKED_GRANT.require(&params)?;
    Grants::global()
        .revoke(&Grants::global().find(&token))
        .map_err(grant_error)?;
    apps_of(&ctx)
}

/// A grant that went away between the guard and the handler is 404, as a missing one is.
fn grant_error(e: GrantError) -> WsRpcError {
    match e {
        GrantError::NotFound => WsRpcError::not_found(e.to_string()),
        GrantError::Store(_) => WsRpcError::internal(e.to_string()),
    }
}

// ── Status ──

/// agent.status — agent status
async fn get_agent_status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // Multi-user mode
    if let Some(did) = ctx.user_did().map(str::to_string) {
        let agent_context = AgentContext::managed(did.clone());
        let did_document = did_document_for_context(&agent_context).map_err(|e| {
            WsRpcError::internal(format!("Failed to get DID document for user: {}", e))
        })?;

        return Ok(serde_json::to_value(
            AgentStatus {
                did: Some(did),
                did_document: Some(serde_json::Value::String(
                    serde_json::to_string(&did_document).map_err(|e| {
                        WsRpcError::internal(format!("Failed to serialize DID document: {}", e))
                    })?,
                )),
                error: None,
                is_initialized: true,
                is_unlocked: true,
                identity: None,
            }
            .with_identity()
            .await,
        )?);
    }

    // Fallback to main agent status
    let status = AgentService::with_global_instance(|agent_service| agent_service.dump());
    Ok(serde_json::to_value(status.with_identity().await)?)
}

/// agent.isLocked — check if agent is locked
async fn is_locked(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let locked = AgentService::with_mutable_global_instance(|agent_service| {
        agent_service.ensure_main_agent_loaded();
        agent_service
            .agent
            .clone()
            .ok_or_else(|| WsRpcError::not_found("Agent not found"))?;
        Ok::<bool, WsRpcError>(!agent_service.is_unlocked())
    })?;
    Ok(Value::Bool(locked))
}

// ── Trust ──

/// agent.getTrustedAgents — list trusted agents
async fn get_trusted_agents(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let agents = crate::runtime_service::RuntimeService::trusted_agents();
    Ok(serde_json::to_value(agents)?)
}

/// agent.addTrustedAgents — add trusted agents
async fn add_trusted_agents(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: TrustedAgentsWrapper = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    crate::runtime_service::RuntimeService::with_global_instance(|runtime| {
        runtime.add_trusted_agent(body.agents);
    });

    let result = crate::runtime_service::RuntimeService::trusted_agents();
    Ok(serde_json::to_value(result)?)
}

/// agent.deleteTrustedAgents — remove trusted agents
async fn delete_trusted_agents(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: TrustedAgentsWrapper = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    crate::runtime_service::RuntimeService::with_global_instance(|runtime| {
        runtime.remove_trusted_agent(body.agents);
    });

    let result = crate::runtime_service::RuntimeService::trusted_agents();
    Ok(serde_json::to_value(result)?)
}

// ── Entanglement ──

/// agent.getEntanglementProofs — list
async fn get_entanglement(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let proofs = get_entanglement_proofs();
    Ok(serde_json::to_value(
        proofs
            .into_iter()
            .map(|p| serde_json::to_value(p).unwrap_or_default())
            .collect::<Vec<_>>(),
    )?)
}

/// agent.addEntanglementProofs — add
async fn add_entanglement(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: AgentAddEntanglementProofsParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    if body.preflight.unwrap_or(false) {
        let signed = sign_device_key(
            body.proofs
                .first()
                .map(|b| b.device_key.clone())
                .unwrap_or_default(),
            body.proofs
                .first()
                .map(|b| b.device_key_type.clone())
                .unwrap_or_default(),
        );
        return Ok(serde_json::to_value(vec![
            serde_json::to_value(signed).unwrap_or_default()
        ])?);
    }

    let agent_did = AgentService::with_global_instance(|a| a.did.clone().unwrap_or_default());
    let agent_key_id =
        AgentService::with_global_instance(|a| a.signing_key_id.clone().unwrap_or_default());
    let domain_proofs: Vec<EntanglementProof> = body
        .proofs
        .into_iter()
        .map(|p| EntanglementProof {
            device_key: p.device_key,
            device_key_type: p.device_key_type,
            device_key_signed_by_did: p.device_key_signed_by_did,
            did_signed_by_device_key: p.did_signed_by_device_key,
            did: agent_did.clone(),
            did_signing_key_id: agent_key_id.clone(),
        })
        .collect();
    add_entanglement_proofs(domain_proofs.clone());

    Ok(serde_json::to_value(
        domain_proofs
            .into_iter()
            .map(|p| serde_json::to_value(p).unwrap_or_default())
            .collect::<Vec<_>>(),
    )?)
}

/// agent.deleteEntanglementProofs — delete
async fn delete_entanglement(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: EntanglementProofsWrapper = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let agent_did = AgentService::with_global_instance(|a| a.did.clone().unwrap_or_default());
    let agent_key_id =
        AgentService::with_global_instance(|a| a.signing_key_id.clone().unwrap_or_default());
    let domain_proofs: Vec<EntanglementProof> = body
        .proofs
        .into_iter()
        .map(|p| EntanglementProof {
            device_key: p.device_key,
            device_key_type: p.device_key_type,
            device_key_signed_by_did: p.device_key_signed_by_did,
            did_signed_by_device_key: p.did_signed_by_device_key,
            did: agent_did.clone(),
            did_signing_key_id: agent_key_id.clone(),
        })
        .collect();
    delete_entanglement_proof(domain_proofs);

    let remaining = get_entanglement_proofs();
    Ok(serde_json::to_value(
        remaining
            .into_iter()
            .map(|p| serde_json::to_value(p).unwrap_or_default())
            .collect::<Vec<_>>(),
    )?)
}

/// agent.import — import agent from keystore
async fn import_agent(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Err(WsRpcError::not_implemented(
        "Agent import not yet implemented",
    ))
}

/// agent.entanglementProofPreflight — pre-flight check
async fn entanglement_proof_preflight(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: EntanglementProofPreflightRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let signed = sign_device_key(body.device_key, body.device_key_type);
    Ok(serde_json::to_value(signed).unwrap_or_default())
}

// ── Registration ────────────────────────────────────────────────────────────

/// Register all agent WS handlers.
///
/// Message types match the client SDK's `apiClient.call()` type strings.
pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The caller's own agent: a user's, else the main agent.
    map.method::<NoParams, crate::identity::types::AgentWithIdentity>("agent.get", get_agent)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // The grants on the caller's own agent (without tokens).
    map.method::<NoParams, Vec<Apps>>("agent.getApps", get_apps)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    map.method::<AgentByDidParams, Option<Agent>>("agent.byDid", get_agent_by_did)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    map.method::<AgentsByDidsRequest, Vec<Option<Agent>>>("agent.byDIDs", get_agents_by_dids)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    map.method::<UpdateProfileRequest, Agent>("agent.updateProfile", update_profile)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // `agent.generate`, `agent.import` and `agent.lock` are not local only: the operator calls
    // them from anywhere, an operator from a key login included.
    map.method::<GenerateAgentRequest, AgentStatus>("agent.generate", generate_agent)
        .long()
        .guard(Guard::Executor(AGENT_CREATE_CAPABILITY.clone()));
    // Always fails (not implemented); the result type is the SDK's `AgentStatus`.
    map.method::<ImportAgentRequest, AgentStatus>("agent.import", import_agent)
        .guard(Guard::Cap(AGENT_CREATE_CAPABILITY.clone()));
    map.method::<LockAgentRequest, AgentStatus>("agent.lock", lock_agent)
        .guard(Guard::Executor(AGENT_UPDATE_CAPABILITY.clone()));
    // The passphrase that opens the executor's own key is typed only on this machine.
    map.method::<UnlockAgentRequest, AgentStatus>("agent.unlock", unlock_agent)
        .long()
        .local_only()
        .guard(Guard::Executor(AGENT_SIGN_CAPABILITY.clone()));
    map.method::<SignMessageRequest, AgentSignature>("agent.sign", sign_message)
        .guard(Guard::Cap(AGENT_SIGN_CAPABILITY.clone()));
    // A grant belongs to its agent's owner: a user removes the grants on their own agent, the
    // operator any (D14); another agent's grant is 404.
    map.method::<AgentRemoveAppParams, Vec<Apps>>("agent.removeApp", remove_app)
        .guard(Guard::Owns {
            cap: |_| AGENT_UPDATE_CAPABILITY.clone(),
            id: REMOVED_GRANT,
            owner: Owner::Grant,
        });
    // An app without a token asks for one.
    map.method::<RequestCapabilityRequest, String>("agent.requestCapability", request_capability)
        .guard(Guard::Cap(AGENT_AUTH_CAPABILITY.clone()));
    // The owner of the request's target agent approves it (D12): the operator, or a session
    // acting as that agent with AGENT_PERMIT. Another agent's request is 404.
    map.method::<PermitCapabilityRequest, String>(
        "agent.permitCapability",
        permit_capability_handler,
    )
    .guard(Guard::Owns {
        cap: |_| AGENT_PERMIT_CAPABILITY.clone(),
        id: PERMITTED_REQUEST_ID,
        owner: Owner::Request,
    });
    map.method::<GenerateJwtRequest, String>("agent.generateJwt", generate_jwt)
        .guard(Guard::Cap(AGENT_AUTH_CAPABILITY.clone()));
    // As agent.removeApp: the grants on the caller's own agent, or any for the operator.
    map.method::<AgentRevokeTokenParams, Vec<Apps>>("agent.revokeToken", revoke_token)
        .guard(Guard::Owns {
            cap: |_| AGENT_UPDATE_CAPABILITY.clone(),
            id: REVOKED_GRANT,
            owner: Owner::Grant,
        });
    map.method::<NoParams, AgentStatus>("agent.status", get_agent_status)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Every caller may ask, with or without capabilities.
    map.method::<NoParams, bool>("agent.isLocked", is_locked)
        .read()
        .guard(Guard::Open);
    // The executor's trust list, which users read too.
    map.method::<NoParams, Vec<String>>("agent.getTrustedAgents", get_trusted_agents)
        .read()
        .guard(Guard::Cap(RUNTIME_TRUSTED_AGENTS_READ_CAPABILITY.clone()));
    // The executor's trust list decides whose languages this executor installs and runs.
    map.method::<TrustedAgentsWrapper, Vec<String>>("agent.addTrustedAgents", add_trusted_agents)
        .guard(Guard::Executor(
            RUNTIME_TRUSTED_AGENTS_CREATE_CAPABILITY.clone(),
        ));
    map.method::<TrustedAgentsWrapper, Vec<String>>(
        "agent.deleteTrustedAgents",
        delete_trusted_agents,
    )
    .guard(Guard::Executor(
        RUNTIME_TRUSTED_AGENTS_DELETE_CAPABILITY.clone(),
    ));
    // The proofs belong to the executor's main agent.
    map.method::<NoParams, Vec<EntanglementProof>>("agent.getEntanglementProofs", get_entanglement)
        .read()
        .guard(Guard::Executor(AGENT_READ_CAPABILITY.clone()));
    map.method::<AgentAddEntanglementProofsParams, Vec<EntanglementProof>>(
        "agent.addEntanglementProofs",
        add_entanglement,
    )
    .guard(Guard::Executor(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<EntanglementProofsWrapper, Vec<EntanglementProof>>(
        "agent.deleteEntanglementProofs",
        delete_entanglement,
    )
    .guard(Guard::Executor(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<EntanglementProofPreflightRequest, EntanglementProof>(
        "agent.entanglementProofPreflight",
        entanglement_proof_preflight,
    )
    .read()
    .guard(Guard::Executor(AGENT_READ_CAPABILITY.clone()));
}

// ── Contracts ───────────────────────────────────────────────────────────────

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct AgentByDidParams {
    pub did: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct AgentRemoveAppParams {
    pub id: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct AgentRevokeTokenParams {
    pub token: String,
}

/// `{ proofs }`, plus `preflight: true` to sign the first proof's device key
/// instead of storing the proofs.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct AgentAddEntanglementProofsParams {
    pub proofs: Vec<EntanglementProofInput>,
    #[ts(optional)]
    pub preflight: Option<bool>,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::types::domain::{ExpressionProofInput, LinkInput};

    /// Build the wire input a client sends, with whatever verdict it cares to claim.
    fn input_claiming(
        author: &str,
        timestamp: &str,
        signature: &str,
        claimed_valid: Option<bool>,
    ) -> LinkExpressionInput {
        LinkExpressionInput {
            author: author.to_string(),
            timestamp: timestamp.to_string(),
            data: LinkInput {
                source: "did:key:alice".into(),
                target: "literal://string:hello".into(),
                predicate: Some("ad4m://has_name".into()),
            },
            proof: ExpressionProofInput {
                key: Some("#z6Mk-key".into()),
                signature: Some(signature.to_string()),
                valid: claimed_valid,
                invalid: claimed_valid.map(|v| !v),
                anchor: None,
            },
            status: None,
        }
    }

    /// The defect: a caller could assert `valid: true` over a signature that
    /// does not verify, and the executor stored that verdict verbatim.
    #[test]
    fn a_forged_valid_verdict_is_overruled_by_local_verification() {
        let signer = TestSigner::generate();
        let input = input_claiming(
            &signer.did,
            "2026-09-17T06:00:00.000Z",
            // Well-formed hex so `verify` gets past `hex::decode` and actually
            // checks the signature — a non-hex string would fail earlier and
            // pass this test for the wrong reason.
            &"ab".repeat(64),
            Some(true),
        );

        let decorated = link_expression_input_to_decorated(&input);

        assert_eq!(
            decorated.proof.valid,
            Some(false),
            "a signature that does not verify must be recorded invalid no matter what the caller claimed"
        );
        assert_eq!(decorated.proof.invalid, Some(true));
    }

    /// The other direction, and the reason this pair is a contract rather than
    /// a mirror: a fix that simply hardcoded `valid: false` would satisfy the
    /// test above. A genuinely signed link must come out valid even when the
    /// caller claims the opposite, which pins that the verdict is *computed*
    /// and that the caller's field is ignored in both directions.
    #[test]
    fn a_genuine_signature_is_honoured_even_when_the_caller_claims_invalid() {
        let signer = TestSigner::generate();
        let link = Link {
            source: "did:key:alice".into(),
            target: "literal://string:hello".into(),
            predicate: Some("ad4m://has_name".into()),
        }
        .normalize();
        let signed = signer.sign(link.clone());

        let mut input = input_claiming(
            &signed.author,
            &signed.timestamp,
            &signed.proof.signature,
            Some(false),
        );
        input.data = LinkInput {
            source: link.source.clone(),
            target: link.target.clone(),
            predicate: link.predicate.clone(),
        };

        let decorated = link_expression_input_to_decorated(&input);

        assert_eq!(
            decorated.proof.valid,
            Some(true),
            "a signature that verifies must be recorded valid even though the caller said invalid"
        );
        assert_eq!(decorated.proof.invalid, Some(false));
    }

    /// A client that sends no status gets the store's default rather than a
    /// hole, matching every other link in the system.
    #[test]
    fn a_missing_status_becomes_shared() {
        let signer = TestSigner::generate();
        let input = input_claiming(
            &signer.did,
            "2026-09-17T06:00:00.000Z",
            &"ab".repeat(64),
            None,
        );
        assert_eq!(
            link_expression_input_to_decorated(&input).status,
            Some(LinkStatus::Shared)
        );
    }
}

#[cfg(test)]
mod agents_by_dids_tests {
    use super::{lookup_agents_by_dids, AGENTS_BY_DIDS_CONCURRENCY};
    use crate::api::ws_handler::WsRpcError;
    use serde_json::{json, Value};
    use std::sync::atomic::{AtomicUsize, Ordering};

    fn dids(list: &[&str]) -> Vec<String> {
        list.iter().map(|d| d.to_string()).collect()
    }

    #[tokio::test]
    async fn a_failed_lookup_fails_the_call_instead_of_reading_as_null() {
        let err =
            lookup_agents_by_dids(&dids(&["did:key:ok", "did:key:broken"]), |did| async move {
                if did == "did:key:broken" {
                    Err(WsRpcError::internal("agent language unreachable"))
                } else {
                    Ok(json!({ "did": did }))
                }
            })
            .await
            .expect_err("a failed lookup is not an unknown DID");
        assert_eq!(err.code, 500);
        assert!(err.message.contains("did:key:broken"), "{}", err.message);
        assert!(
            err.message.contains("agent language unreachable"),
            "{}",
            err.message
        );
    }

    #[tokio::test]
    async fn an_unknown_did_is_null_in_input_order() {
        let calls = AtomicUsize::new(0);
        let calls = &calls;
        let reply = lookup_agents_by_dids(
            &dids(&["did:key:a", "did:key:unknown", "did:key:a"]),
            |did| async move {
                calls.fetch_add(1, Ordering::SeqCst);
                Ok(if did == "did:key:unknown" {
                    Value::Null
                } else {
                    json!({ "did": did })
                })
            },
        )
        .await
        .unwrap();
        assert_eq!(
            reply,
            vec![
                json!({ "did": "did:key:a" }),
                Value::Null,
                json!({ "did": "did:key:a" })
            ]
        );
        assert_eq!(calls.load(Ordering::SeqCst), 2, "each distinct DID once");
    }

    #[tokio::test]
    async fn lookups_run_at_most_the_concurrency_limit_at_once() {
        let in_flight = AtomicUsize::new(0);
        let peak = AtomicUsize::new(0);
        let (in_flight, peak) = (&in_flight, &peak);
        let input: Vec<String> = (0..AGENTS_BY_DIDS_CONCURRENCY * 4)
            .map(|i| format!("did:key:{i}"))
            .collect();
        let reply = lookup_agents_by_dids(&input, |did| async move {
            let now = in_flight.fetch_add(1, Ordering::SeqCst) + 1;
            peak.fetch_max(now, Ordering::SeqCst);
            for _ in 0..4 {
                tokio::task::yield_now().await;
            }
            in_flight.fetch_sub(1, Ordering::SeqCst);
            Ok(json!(did))
        })
        .await
        .unwrap();
        let expected: Vec<Value> = input.iter().map(|d| json!(d)).collect();
        assert_eq!(reply, expected, "input order is kept");
        assert_eq!(peak.load(Ordering::SeqCst), AGENTS_BY_DIDS_CONCURRENCY);
    }
}

#[cfg(test)]
mod revoke_token_tests {
    use crate::agent::capabilities::*;
    use crate::agent::grants::Grants;
    use crate::agent::session::TokenId;
    use crate::api::ws_handler::build_handler_map;
    use crate::types::RequestContext;
    use serde_json::json;
    use std::sync::Arc;

    fn operator() -> Arc<RequestContext> {
        Arc::new(RequestContext::operator_for_test())
    }

    /// An approved app, as `agent.generateJwt` leaves it: its request id and its token.
    fn approved_app() -> (String, String) {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let token = crate::test_utils::granted_token(AuthInfo {
            app_name: "revoke test".to_string(),
            ..AuthInfo::default()
        });
        let request_id = Grants::global().find(&token)[0].request_id.clone();
        (request_id, token)
    }

    async fn call_as(
        op: &str,
        params: serde_json::Value,
        ctx: Arc<RequestContext>,
    ) -> Result<serde_json::Value, (u16, String)> {
        build_handler_map()
            .dispatch(op, params, ctx)
            .await
            .map_err(|e| (e.code, e.message))
    }

    async fn revoke(value: &str) -> Result<serde_json::Value, (u16, String)> {
        call_as("agent.revokeToken", json!({ "token": value }), operator()).await
    }

    fn id_of(token: &str) -> TokenId {
        TokenId(read_stored_claims(token).unwrap().nonce().to_string())
    }

    fn is_refused(token: &str) -> bool {
        Grants::global().get(&id_of(token)).is_none()
    }

    fn request_ids(reply: &serde_json::Value) -> Vec<String> {
        reply
            .as_array()
            .expect("the reply lists the apps")
            .iter()
            .map(|app| app["requestId"].as_str().unwrap().to_string())
            .collect()
    }

    // #1060: revoking by the JWT, as the field name says, reported success and revoked
    // nothing.
    #[tokio::test]
    async fn revoking_by_the_jwt_revokes_the_app() {
        let (_, token) = approved_app();
        assert!(!is_refused(&token));
        revoke(&token).await.expect("the JWT names the app");
        assert!(is_refused(&token));
    }

    #[tokio::test]
    async fn revoking_by_the_request_id_still_works() {
        let (request_id, token) = approved_app();
        let reply = revoke(&request_id)
            .await
            .expect("the SDK sends the request id");
        assert!(is_refused(&token));
        let app = reply
            .as_array()
            .unwrap()
            .iter()
            .find(|app| app["requestId"] == request_id.as_str())
            .expect("a revoked app stays listed")
            .clone();
        assert_eq!(app["revoked"], true);
    }

    // #396: `removeApp` deleted the record that held the revocation. A removed app has no
    // grant, and a token without one is refused, revoked first or not.
    #[tokio::test]
    async fn a_removed_apps_token_stays_refused() {
        for revoke_first in [true, false] {
            let (request_id, token) = approved_app();
            if revoke_first {
                revoke(&request_id).await.unwrap();
            }
            let reply = call_as("agent.removeApp", json!({ "id": request_id }), operator())
                .await
                .unwrap();
            assert!(!request_ids(&reply).contains(&request_id));
            assert!(is_refused(&token));
            assert!(crate::agent::session::Session::open(
                &token,
                &Some("admin".into()),
                ListenerReach::Network
            )
            .is_err());
        }
    }

    #[tokio::test]
    async fn a_value_that_names_no_app_is_an_error() {
        let err = revoke("names-no-app").await.unwrap_err();
        assert_eq!(err.0, 404, "{}", err.1);
        let err = call_as(
            "agent.removeApp",
            json!({ "id": "names-no-app" }),
            operator(),
        )
        .await
        .unwrap_err();
        // 404 as for revokeToken (the handler answered 500 before the guard checked the grant).
        assert_eq!(err.0, 404, "{}", err.1);
        assert!(err.1.contains("not found"), "{}", err.1);
    }

    // A failed write must not read as "no such app": the operator would stop looking, and a
    // restart would bring the app back.
    #[tokio::test]
    async fn a_revoke_that_cannot_be_saved_is_a_server_error() {
        let (request_id, token) = approved_app();
        let db = crate::db::Ad4mDb::global_instance();
        let taken = db.lock().unwrap().take();
        let result = revoke(&request_id).await;
        *db.lock().unwrap() = taken;

        let err = result.unwrap_err();
        assert_eq!(err.0, 500, "{}", err.1);
        assert!(is_refused(&token), "the app stays revoked in memory");
    }

    // The reply lists every app; with tokens in it, the caller could act as any of them.
    #[tokio::test]
    async fn the_revoke_reply_carries_no_token() {
        let (request_id, _token) = approved_app();
        let reply = revoke(&request_id)
            .await
            .expect("the request id names the app");
        let apps = reply.as_array().expect("the reply lists the apps");
        assert!(apps
            .iter()
            .any(|app| app["requestId"] == request_id.as_str()));
        assert!(
            apps.iter()
                .all(|app| app["token"].as_str().unwrap_or_default().is_empty()),
            "{reply}"
        );
    }

    /// A user with one login, and that user's session.
    fn user_with_login(name: &str) -> (String, String, Arc<RequestContext>) {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let email = crate::test_utils::managed_user(name);
        let token = crate::user_management::generate_user_jwt(&email, name).unwrap();
        let ctx = Arc::new(
            RequestContext::open(&token, &Some("admin".into()), ListenerReach::Network).unwrap(),
        );
        (email, token, ctx)
    }

    // D14, and closes a leak: any user listed the operator's apps. Each caller lists the
    // grants of the agent it acts as.
    #[tokio::test]
    async fn get_apps_lists_the_grants_of_the_callers_agent() {
        let (app_request, _) = approved_app();
        let (_, alice_token, alice) = user_with_login("apps-alice");
        let (_, bob_token, bob) = user_with_login("apps-bob");
        let alice_login = id_of(&alice_token).0;
        let bob_login = id_of(&bob_token).0;

        let listed = request_ids(&call_as("agent.getApps", json!({}), alice).await.unwrap());
        assert_eq!(
            listed,
            std::slice::from_ref(&alice_login),
            "alice sees her own login only"
        );

        let listed = request_ids(&call_as("agent.getApps", json!({}), bob).await.unwrap());
        assert_eq!(listed, std::slice::from_ref(&bob_login));

        let listed = request_ids(
            &call_as("agent.getApps", json!({}), operator())
                .await
                .unwrap(),
        );
        assert!(
            listed.contains(&app_request),
            "the operator sees the main agent's apps"
        );
        assert!(!listed.contains(&alice_login) && !listed.contains(&bob_login));
    }

    // D14: a user revokes and removes their own grants, never another user's or the main
    // agent's; the operator revokes any.
    #[tokio::test]
    async fn a_user_revokes_only_their_own_grants() {
        let (app_request, app_token) = approved_app();
        let (alice_email, alice_token, alice) = user_with_login("own-alice");
        let (_, bob_token, _) = user_with_login("own-bob");
        let second = crate::user_management::generate_user_jwt(&alice_email, "phone").unwrap();

        for value in [app_request.clone(), app_token.clone(), bob_token.clone()] {
            let err = call_as(
                "agent.revokeToken",
                json!({ "token": value }),
                alice.clone(),
            )
            .await
            .unwrap_err();
            assert_eq!(err.0, 404, "{}", err.1);
        }
        let err = call_as(
            "agent.removeApp",
            json!({ "id": app_request }),
            alice.clone(),
        )
        .await
        .unwrap_err();
        assert!(err.1.contains("not found"), "{}", err.1);
        assert!(!is_refused(&app_token) && !is_refused(&bob_token));

        // Her phone's login, by its request id (the id the app list shows).
        let reply = call_as(
            "agent.revokeToken",
            json!({ "token": id_of(&second).0 }),
            alice.clone(),
        )
        .await
        .unwrap();
        assert!(is_refused(&second));
        assert!(!is_refused(&alice_token), "her other login works");
        assert_eq!(
            request_ids(&reply).len(),
            2,
            "the reply lists her grants only"
        );

        // The operator revokes another user's grant.
        revoke(&bob_token).await.unwrap();
        assert!(is_refused(&bob_token));
    }

    // D14: an app on the main agent acts as the main agent, not as the operator. With every
    // capability it still neither revokes nor removes a user's login.
    #[tokio::test]
    async fn a_main_agent_app_revokes_no_users_grant() {
        let (_, alice_token, _) = user_with_login("main-app-alice");
        let app = Arc::new(
            RequestContext::open(
                &crate::test_utils::granted_token(AuthInfo {
                    app_name: "main-agent app with every capability".to_string(),
                    capabilities: Some(vec![ALL_CAPABILITY.clone()]),
                    ..AuthInfo::default()
                }),
                &Some("admin".into()),
                ListenerReach::Network,
            )
            .unwrap(),
        );
        assert!(!app.is_operator());
        let login = id_of(&alice_token).0;

        let err = call_as("agent.revokeToken", json!({ "token": login }), app.clone())
            .await
            .unwrap_err();
        assert_eq!(err.0, 404, "{}", err.1);
        let err = call_as("agent.removeApp", json!({ "id": login }), app.clone())
            .await
            .unwrap_err();
        assert!(err.1.contains("not found"), "{}", err.1);
        assert!(!is_refused(&alice_token), "alice's login still works");
        let listed = request_ids(&call_as("agent.getApps", json!({}), app).await.unwrap());
        assert!(!listed.contains(&login), "the app does not see her login");
    }
}

/// #1399, executor side: an app asks to act as a managed agent, that agent's owner approves
/// it (D11, D12), and the grant stays within what was approved and what the agent holds (D13).
#[cfg(test)]
mod capability_request_tests {
    use crate::agent::capabilities::pending::PendingRequests;
    use crate::agent::capabilities::*;
    use crate::api::ws_handler::build_handler_map;
    use crate::events::{Event, Topic};
    use crate::pubsub::get_global_pubsub;
    use crate::types::RequestContext;
    use serde_json::json;
    use std::sync::Arc;
    use std::time::Duration;

    fn setup() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
    }

    fn open(token: &str) -> Arc<RequestContext> {
        Arc::new(
            RequestContext::open(token, &Some("admin".into()), ListenerReach::Network)
                .unwrap_or_else(|e| panic!("the token opens a session: {e}")),
        )
    }

    /// A managed user's email and a session of that user's login.
    fn user(name: &str) -> (String, Arc<RequestContext>) {
        let email = crate::test_utils::managed_user(name);
        let token = crate::user_management::generate_user_jwt(&email, name).unwrap();
        (email, open(&token))
    }

    /// A session of an app on the main agent with `caps`.
    fn main_agent_app(caps: Vec<Capability>) -> Arc<RequestContext> {
        open(&crate::test_utils::granted_token(AuthInfo {
            app_name: "main-agent app".into(),
            capabilities: Some(caps),
            ..AuthInfo::default()
        }))
    }

    fn operator() -> Arc<RequestContext> {
        Arc::new(RequestContext::operator_for_test())
    }

    fn anonymous() -> Arc<RequestContext> {
        open("")
    }

    async fn call(
        op: &str,
        params: serde_json::Value,
        ctx: Arc<RequestContext>,
    ) -> Result<serde_json::Value, (u16, String)> {
        build_handler_map()
            .dispatch(op, params, ctx)
            .await
            .map_err(|e| (e.code, e.message))
    }

    fn auth_info(caps: &[Capability]) -> serde_json::Value {
        json!({
            "appName": "Consent test app",
            "appDesc": "asks for a user's agent",
            "appDomain": "consent.example",
            "capabilities": caps,
        })
    }

    /// An anonymous app asks for `caps` on `agent` (`None`: the main agent).
    async fn request(agent: Option<&str>, caps: &[Capability]) -> String {
        let mut params = json!({ "authInfo": auth_info(caps) });
        if let Some(agent) = agent {
            params["agent"] = json!(agent);
        }
        call("agent.requestCapability", params, anonymous())
            .await
            .expect("anyone may request")
            .as_str()
            .unwrap()
            .to_string()
    }

    /// `approver` approves `request_id` with `caps`; returns the code.
    async fn permit(
        approver: Arc<RequestContext>,
        request_id: &str,
        caps: &[Capability],
    ) -> Result<String, (u16, String)> {
        let auth = AuthInfoExtended {
            request_id: request_id.to_string(),
            auth: AuthInfo {
                app_name: "Consent test app".into(),
                capabilities: Some(caps.to_vec()),
                ..AuthInfo::default()
            },
        };
        let params = json!({ "auth": serde_json::to_string(&auth).unwrap() });
        call("agent.permitCapability", params, approver)
            .await
            .map(|code| code.as_str().unwrap().to_string())
    }

    /// The app redeems its code, unauthenticated as it is.
    async fn redeem(request_id: &str, code: &str) -> Result<String, (u16, String)> {
        let params = json!({ "requestId": request_id, "rand": code });
        call("agent.generateJwt", params, anonymous())
            .await
            .map(|token| token.as_str().unwrap().to_string())
    }

    /// The first event on `events` of `topic` that mentions `request_id`.
    async fn event_about(
        events: &mut tokio::sync::broadcast::Receiver<Arc<Event>>,
        topic: Topic,
        request_id: &str,
    ) -> Arc<Event> {
        tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let event = events.recv().await.unwrap();
                if event.topic == topic && event.payload.to_string().contains(request_id) {
                    return event;
                }
            }
        })
        .await
        .unwrap_or_else(|_| panic!("no {topic:?} event for {request_id}"))
    }

    fn caps_text(caps: &[Capability]) -> Vec<String> {
        let mut text: Vec<String> = caps.iter().map(|c| format!("{c:?}")).collect();
        text.sort();
        text
    }

    // An `auth` that names `requestId` twice is 400 and approves nothing, in either order: the
    // guard would read the last id (a `Value` keeps it) while the handler's struct refuses a
    // repeated field, so the guard could check another request than the one approved.
    #[tokio::test]
    async fn a_repeated_request_id_is_400_and_approves_nothing() {
        setup();
        let (alice_email, alice) = user("repeated-id-alice");
        let (bob_email, _bob) = user("repeated-id-bob");
        let caps = std::slice::from_ref(&*AGENT_READ_CAPABILITY);
        let mine = request(Some(&alice_email), caps).await;
        let victim = request(Some(&bob_email), caps).await;
        let auth = serde_json::to_string(&AuthInfo {
            app_name: "Consent test app".into(),
            capabilities: Some(caps.to_vec()),
            ..AuthInfo::default()
        })
        .unwrap();
        for (first, last) in [(&mine, &victim), (&victim, &mine)] {
            let repeated =
                format!(r#"{{"requestId":"{first}","requestId":"{last}","auth":{auth}}}"#);
            let err = call(
                "agent.permitCapability",
                json!({ "auth": repeated }),
                alice.clone(),
            )
            .await
            .unwrap_err();
            assert_eq!(err.0, 400, "{first} then {last}: {}", err.1);
        }
        let pending = crate::agent::capabilities::pending::PendingRequests::global();
        assert!(!pending.is_approved(&mine));
        assert!(!pending.is_approved(&victim));
    }

    // The end-to-end flow of #1399 on the executor: the user (a session acting as the managed
    // agent) receives the request, approves part of it, and the app's token acts as that
    // user with only that part.
    #[tokio::test]
    async fn a_user_approves_a_subset_and_the_apps_token_acts_as_them_with_only_that() {
        setup();
        let (alice_email, alice) = user("consent-alice");
        let (_, bob) = user("consent-bob");
        let mut events = get_global_pubsub().await.subscribe_events();

        let asked = [
            AGENT_READ_CAPABILITY.clone(),
            PERSPECTIVE_CREATE_CAPABILITY.clone(),
        ];
        let request_id = request(Some(&alice_email), &asked).await;

        let approval = event_about(&mut events, Topic::ExceptionOccurred, &request_id).await;
        assert!(alice.session.may_receive(&approval), "alice is asked");
        assert!(!bob.session.may_receive(&approval), "bob is not");
        assert!(!operator().session.may_receive(&approval));
        assert!(!main_agent_app(vec![ALL_CAPABILITY.clone()])
            .session
            .may_receive(&approval));

        let subset = std::slice::from_ref(&*AGENT_READ_CAPABILITY);
        let code = permit(alice.clone(), &request_id, subset)
            .await
            .expect("alice approves a request for her own agent");
        let token = redeem(&request_id, &code).await.unwrap();

        let app = open(&token);
        assert_eq!(
            app.acts_as(),
            crate::agent::AgentService::managed_agent_for_email(&alice_email).unwrap()
        );
        assert_eq!(app.user_did(), alice.user_did());
        assert_eq!(caps_text(&app.session.capabilities()), caps_text(subset));
        assert!(!app.session.may(&PERSPECTIVE_CREATE_CAPABILITY));

        let changed = event_about(&mut events, Topic::AppsChanged, &request_id).await;
        assert!(alice.session.may_receive(&changed));
        assert!(!bob.session.may_receive(&changed));
        let listed = call("agent.getApps", json!({}), alice.clone())
            .await
            .unwrap();
        assert!(listed.to_string().contains(&request_id), "{listed}");
        let listed = call("agent.getApps", json!({}), operator()).await.unwrap();
        assert!(!listed.to_string().contains(&request_id), "{listed}");

        // A code redeems once.
        assert!(redeem(&request_id, &code).await.is_err());
    }

    // D12: only the owner of the agent a request names approves it, or the operator. Another
    // user and a main-agent app (even with every capability) read the request as missing;
    // an anonymous caller lacks AGENT_PERMIT.
    #[tokio::test]
    async fn only_the_owner_of_the_requested_agent_or_the_operator_approves() {
        setup();
        let (alice_email, alice) = user("owner-alice");
        let (_, bob) = user("owner-bob");
        let caps = std::slice::from_ref(&*AGENT_READ_CAPABILITY);

        let for_alice = request(Some(&alice_email), caps).await;
        let refused = permit(bob.clone(), &for_alice, caps).await.unwrap_err();
        assert_eq!(refused.0, 404, "{}", refused.1);
        let refused = permit(
            main_agent_app(vec![ALL_CAPABILITY.clone()]),
            &for_alice,
            caps,
        )
        .await
        .unwrap_err();
        assert_eq!(refused.0, 404, "{}", refused.1);
        let refused = permit(anonymous(), &for_alice, caps).await.unwrap_err();
        assert_eq!(refused.0, 403, "{}", refused.1);
        assert!(!PendingRequests::global().is_approved(&for_alice));

        // The operator approves any agent's request.
        let code = permit(operator(), &for_alice, caps).await.unwrap();
        let token = redeem(&for_alice, &code).await.unwrap();
        assert_eq!(
            open(&token).acts_as(),
            crate::agent::AgentService::managed_agent_for_email(&alice_email).unwrap()
        );

        // A request for the main agent: no user approves it; the operator and a main-agent
        // app that holds AGENT_PERMIT do (within what the app holds itself).
        let for_main = request(None, caps).await;
        let refused = permit(alice.clone(), &for_main, caps).await.unwrap_err();
        assert_eq!(refused.0, 404, "{}", refused.1);
        assert!(!PendingRequests::global().is_approved(&for_main));
        let refused = permit(
            main_agent_app(vec![AGENT_PERMIT_CAPABILITY.clone()]),
            &for_main,
            caps,
        )
        .await
        .unwrap_err();
        assert_eq!(refused.0, 403, "it does not hold AGENT_READ: {}", refused.1);
        assert!(permit(
            main_agent_app(vec![
                AGENT_PERMIT_CAPABILITY.clone(),
                AGENT_READ_CAPABILITY.clone()
            ]),
            &for_main,
            caps
        )
        .await
        .is_ok());
        assert!(permit(operator(), &for_main, caps).await.is_ok());
    }

    // D12, at the guard of `agent.permitCapability` (`Owns { Request }`): the operator
    // approves any request; a session approves only a request for the agent it acts as, and
    // only while it holds AGENT_PERMIT; nobody but the operator approves a request for an
    // email without an agent. An anonymous caller approves nothing, whatever it holds: it acts
    // as the main agent only in name.
    #[tokio::test]
    async fn only_the_operator_or_the_agent_with_permit_passes_the_approval_guard() {
        use crate::agent::session::{Principal, Session};
        use crate::agent::AgentContext;
        setup();
        let main = AgentContext::main_agent();
        let alice = AgentContext::managed("did:key:z6MkGuardAlice".into());
        let bob = AgentContext::managed("did:key:z6MkGuardBob".into());
        let permit_caps = vec![
            AGENT_PERMIT_CAPABILITY.clone(),
            AGENT_READ_CAPABILITY.clone(),
        ];
        let no_permit = vec![AGENT_READ_CAPABILITY.clone()];
        let ctx = |principal: Principal, caps: &Vec<Capability>| {
            RequestContext::for_session(Session::for_test(principal).with_caps(caps.clone()))
        };

        let mut targets = Vec::new();
        for target in [
            RequestTarget::from(main.clone()),
            alice.clone().into(),
            bob.clone().into(),
            RequestTarget::NoAgent,
        ] {
            let auth = AuthInfo {
                app_name: "guard test".into(),
                capabilities: Some(no_permit.clone()),
                ..AuthInfo::default()
            };
            let id = crate::agent::capabilities::request_capability(auth, target)
                .await
                .unwrap();
            targets.push(id);
        }
        let map = build_handler_map();
        let admits = |ctx: RequestContext, request_id: String| {
            let map = &map;
            async move {
                let auth = AuthInfoExtended {
                    request_id,
                    auth: AuthInfo::default(),
                };
                let params = json!({ "auth": serde_json::to_string(&auth).unwrap() });
                map.admit("agent.permitCapability", &params, &ctx).await
            }
        };

        for id in &targets {
            let operator = RequestContext::operator_for_test();
            assert!(admits(operator, id.clone()).await.is_ok(), "operator, {id}");
            let anonymous = ctx(Principal::Anonymous, &permit_caps);
            let refused = admits(anonymous, id.clone()).await.unwrap_err();
            assert_eq!(
                refused.code, 404,
                "anonymous with PERMIT: {}",
                refused.message
            );
        }

        for (agent, own) in [(&main, &targets[0]), (&alice, &targets[1])] {
            let with = || ctx(Principal::Agent(agent.clone()), &permit_caps);
            assert!(admits(with(), own.clone()).await.is_ok(), "{agent:?}");
            let without = ctx(Principal::Agent(agent.clone()), &no_permit);
            let refused = admits(without, own.clone()).await.unwrap_err();
            assert_eq!(refused.code, 403, "{agent:?} without PERMIT");
            for other in targets.iter().filter(|t| *t != own) {
                let refused = admits(with(), other.clone()).await.unwrap_err();
                assert_eq!(refused.code, 404, "{agent:?} on another agent's request");
            }
        }
    }

    // D13: an approval wider than the user's own capabilities (here, every capability) yields
    // a grant with the user's capabilities and no more.
    #[tokio::test]
    async fn a_grant_on_a_users_agent_never_exceeds_the_users_capabilities() {
        setup();
        let (alice_email, alice) = user("cap-owner-alice");
        let request_id = request(Some(&alice_email), std::slice::from_ref(&*ALL_CAPABILITY)).await;
        let code = permit(alice, &request_id, std::slice::from_ref(&*ALL_CAPABILITY))
            .await
            .unwrap();
        let app = open(&redeem(&request_id, &code).await.unwrap());
        assert_eq!(
            caps_text(&app.session.capabilities()),
            caps_text(&get_user_default_capabilities())
        );
        assert!(!app.session.may(&AGENT_LOCK_CAPABILITY));
        assert!(!app.session.may(&ALL_CAPABILITY));
    }

    // An approver grants no more than it holds itself. An app that a user approved with
    // AGENT_PERMIT may approve requests on the user's agent, but only within its own grant:
    // it cannot mint itself (or another app) a grant with all of the user's capabilities.
    // The same holds on the main agent for an app that holds AGENT_PERMIT without `*`.
    #[tokio::test]
    async fn an_approver_grants_no_more_than_it_holds() {
        setup();
        let (alice_email, alice) = user("attenuate-alice");
        let narrow = [
            AGENT_READ_CAPABILITY.clone(),
            AGENT_PERMIT_CAPABILITY.clone(),
        ];
        let first = request(Some(&alice_email), &narrow).await;
        let code = permit(alice, &first, &narrow).await.unwrap();
        let app = open(&redeem(&first, &code).await.unwrap());

        let second = request(Some(&alice_email), std::slice::from_ref(&*ALL_CAPABILITY)).await;
        let code = permit(app, &second, std::slice::from_ref(&*ALL_CAPABILITY))
            .await
            .expect("an app with AGENT_PERMIT on alice's agent approves her requests");
        let child = open(&redeem(&second, &code).await.unwrap());
        assert!(
            !child.session.may(&PERSPECTIVE_CREATE_CAPABILITY),
            "an app holding READ and PERMIT minted a grant with every user capability"
        );
        assert!(child.session.may(&AGENT_READ_CAPABILITY));

        let for_main = request(None, std::slice::from_ref(&*ALL_CAPABILITY)).await;
        let code = permit(
            main_agent_app(vec![AGENT_PERMIT_CAPABILITY.clone()]),
            &for_main,
            std::slice::from_ref(&*ALL_CAPABILITY),
        )
        .await
        .unwrap();
        let child = open(&redeem(&for_main, &code).await.unwrap());
        assert!(
            !child.session.may(&AGENT_LOCK_CAPABILITY),
            "an app holding only PERMIT minted a `*` grant on the main agent"
        );
    }

    // `user.revokeAllSessions` ends every login and app of the user. An app the user
    // approved acts as the user's agent, but with only what it was granted: one without
    // AGENT_UPDATE (which `agent.revokeToken` and `agent.removeApp` need) cannot end them.
    #[tokio::test]
    async fn a_read_only_app_cannot_end_its_users_sessions() {
        setup();
        let (alice_email, alice) = user("ras-alice");
        let read = std::slice::from_ref(&*AGENT_READ_CAPABILITY);
        let id = request(Some(&alice_email), read).await;
        let code = permit(alice.clone(), &id, read).await.unwrap();
        let app = open(&redeem(&id, &code).await.unwrap());
        let refused = call("user.revokeAllSessions", json!({}), app.clone()).await;
        assert!(matches!(refused, Err((403, _))), "{refused:?}");
        assert!(
            alice.session.check().is_ok(),
            "a read-only app revoked alice's login"
        );
        assert!(app.session.check().is_ok());
    }

    #[tokio::test]
    async fn a_request_for_an_unknown_did_is_refused() {
        setup();
        let params = json!({
            "authInfo": auth_info(std::slice::from_ref(&*AGENT_READ_CAPABILITY)),
            "agent": "did:key:z6MkNoSuchAgentOnThisExecutor",
        });
        let err = call("agent.requestCapability", params, anonymous())
            .await
            .unwrap_err();
        assert_eq!(err.0, 400, "{}", err.1);
    }

    // The app's name, description, domain and URL are the caller's to choose, anonymous
    // callers included, and go into memory and approval prompts: each is bounded.
    #[tokio::test]
    async fn a_request_with_an_overlong_app_field_is_refused() {
        setup();
        let long = "x".repeat(crate::agent::capabilities::MAX_AUTH_INFO_FIELD_BYTES + 1);
        for field in ["appName", "appDesc", "appDomain", "appUrl", "appIconPath"] {
            let mut auth = auth_info(std::slice::from_ref(&*AGENT_READ_CAPABILITY));
            auth[field] = json!(long);
            let err = call(
                "agent.requestCapability",
                json!({ "authInfo": auth }),
                anonymous(),
            )
            .await
            .unwrap_err();
            assert_eq!(err.0, 400, "{field}: {}", err.1);
            assert!(err.1.contains(field), "{field}: {}", err.1);
        }
        let mut auth = auth_info(std::slice::from_ref(&*AGENT_READ_CAPABILITY));
        auth["appName"] = json!(&long[1..]);
        call(
            "agent.requestCapability",
            json!({ "authInfo": auth }),
            anonymous(),
        )
        .await
        .expect("a field of the limit's length is taken");
    }

    // `capabilities` is caller-chosen like the app fields and is kept in memory and shown in
    // the approval prompt, so it is bounded too: by its size as JSON.
    #[tokio::test]
    async fn a_request_with_an_oversized_capability_list_is_refused() {
        setup();
        let many: Vec<_> = (0..10_000)
            .map(|i| {
                crate::agent::capabilities::perspective_query_capability(vec![format!("p{i}")])
            })
            .collect();
        let err = call(
            "agent.requestCapability",
            json!({ "authInfo": auth_info(&many) }),
            anonymous(),
        )
        .await
        .unwrap_err();
        assert_eq!(err.0, 400, "{}", err.1);
        assert!(err.1.contains("capabilities"), "{}", err.1);

        let one_pointer_too_long = [crate::agent::capabilities::perspective_query_capability(
            vec!["x".repeat(70_000)],
        )];
        let err = call(
            "agent.requestCapability",
            json!({ "authInfo": auth_info(&one_pointer_too_long) }),
            anonymous(),
        )
        .await
        .unwrap_err();
        assert_eq!(err.0, 400, "{}", err.1);

        // What apps ask for today stays well inside it.
        let defaults = crate::agent::capabilities::get_user_default_capabilities();
        call(
            "agent.requestCapability",
            json!({ "authInfo": auth_info(&defaults) }),
            anonymous(),
        )
        .await
        .expect("the user default capabilities are taken");
    }

    // A store with no request that may go refuses a new one: the app may try again later, so
    // the answer is 429, not a 500 that reads as the executor's fault.
    #[tokio::test]
    async fn a_request_to_a_full_store_is_429() {
        setup();
        let refused = {
            let _full =
                crate::agent::capabilities::pending::PendingRequests::global().fill_for_test();
            call(
                "agent.requestCapability",
                json!({ "authInfo": auth_info(std::slice::from_ref(&*AGENT_READ_CAPABILITY)) }),
                anonymous(),
            )
            .await
        };
        let err = refused.unwrap_err();
        assert_eq!(err.0, 429, "{}", err.1);
        assert!(err.1.contains("Too many capability requests"), "{}", err.1);
    }

    // D16: an email resolves to its user's DID at the edge. An email no user has is taken
    // all the same, so the answer does not tell an anonymous caller which emails have
    // accounts; the request reaches nobody and no user may approve it.
    #[tokio::test]
    async fn a_request_for_an_email_without_a_user_is_taken_and_reaches_nobody() {
        setup();
        let (alice_email, alice) = user("nobody-alice");
        let caps = std::slice::from_ref(&*AGENT_READ_CAPABILITY);
        // Every event published from here on, whatever its audience: the operator's and the
        // main agent's streams included.
        let mut events = get_global_pubsub().await.subscribe_events();
        let params = json!({
            "authInfo": auth_info(caps),
            "agent": "no-such-user@example.org",
        });
        let request_id = call("agent.requestCapability", params, anonymous())
            .await
            .expect("an unknown email is answered like a known one");
        let request_id = request_id.as_str().unwrap();
        assert_eq!(
            crate::agent::capabilities::request_target(request_id),
            Some(crate::agent::capabilities::RequestTarget::NoAgent)
        );
        let refused = permit(alice, request_id, caps).await.unwrap_err();
        assert_eq!(refused.0, 404, "{}", refused.1);
        assert!(!PendingRequests::global().is_approved(request_id));

        // No approval request goes out: not to the operator, the main agent or anyone else.
        // A request for a known user, made after it, does arrive, so the fence is not empty.
        let known = request(Some(&alice_email), caps).await;
        let silent = tokio::time::timeout(Duration::from_secs(5), async {
            loop {
                let event = events.recv().await.unwrap();
                let payload = event.payload.to_string();
                if payload.contains(request_id) {
                    return Err(event);
                }
                if event.topic == Topic::ExceptionOccurred && payload.contains(&known) {
                    return Ok(());
                }
            }
        })
        .await
        .expect("the approval request of the known user's request arrives");
        if let Err(event) = silent {
            panic!("a request for no agent published {:?}", event.topic);
        }
    }

    // An anonymous caller declares any app name and domain it likes, so those prove nothing.
    // Whatever app it claims to be, it gets no token for the main agent or a user's agent
    // without the owner's approval: `agent.generateJwt` with the empty code (or a guess) is
    // refused, and the request stays unapproved.
    #[tokio::test]
    async fn an_anonymous_caller_claiming_any_app_gets_no_token_without_the_owners_approval() {
        setup();
        let (alice_email, _alice) = user("claims-alice");
        let alice_did = crate::agent::did_for_context(
            &crate::agent::AgentService::managed_agent_for_email(&alice_email).unwrap(),
        )
        .unwrap();
        let caps = std::slice::from_ref(&*ALL_CAPABILITY);
        for agent in [None, Some(alice_email.as_str()), Some(alice_did.as_str())] {
            for (name, domain) in [
                ("ADAM Launcher", "localhost"),
                ("Flux", "app.flux.social"),
                ("", ""),
            ] {
                let mut params = json!({
                    "authInfo": {
                        "appName": name,
                        "appDesc": "claims to be a known app",
                        "appDomain": domain,
                        "capabilities": caps,
                    },
                });
                if let Some(agent) = agent {
                    params["agent"] = json!(agent);
                }
                let request_id = call("agent.requestCapability", params, anonymous())
                    .await
                    .expect("anyone may request")
                    .as_str()
                    .unwrap()
                    .to_string();
                assert!(
                    !PendingRequests::global().is_approved(&request_id),
                    "{name} for {agent:?}: no request is approved at the request"
                );
                for code in ["", "000000", "12345"] {
                    assert!(
                        redeem(&request_id, code).await.is_err(),
                        "{name} for {agent:?}: {code:?} yields no token"
                    );
                }
                assert!(
                    PendingRequests::global().contains(&request_id),
                    "{name} for {agent:?}: the request still waits for its owner"
                );
            }
        }
    }

    // Dev-mode auto-permit speaks for the operator, so it approves requests on the main agent
    // only. A request on a managed agent still waits for that agent's owner.
    #[tokio::test]
    async fn auto_permit_approves_only_requests_on_the_main_agent() {
        setup();
        let (alice_email, _alice) = user("auto-permit-alice");
        let mut config = crate::config::get_global_config();
        config.auto_permit_cap_requests = Some(true);
        crate::config::set_global_config(config.clone());

        let request = |agent: Option<&str>| {
            let mut params = json!({
                "authInfo": {
                    "appName": "auto-permit",
                    "appDesc": "dev mode",
                    "appDomain": "localhost",
                    "capabilities": std::slice::from_ref(&*AGENT_READ_CAPABILITY),
                },
            });
            if let Some(agent) = agent {
                params["agent"] = json!(agent);
            }
            params
        };
        let main = call("agent.requestCapability", request(None), anonymous()).await;
        let managed = call(
            "agent.requestCapability",
            request(Some(alice_email.as_str())),
            anonymous(),
        )
        .await;
        config.auto_permit_cap_requests = None;
        crate::config::set_global_config(config);

        let main = main.unwrap().as_str().unwrap().to_string();
        let managed = managed.unwrap().as_str().unwrap().to_string();
        assert!(
            PendingRequests::global().is_approved(&main),
            "auto-permit approves a request on the main agent"
        );
        assert!(
            !PendingRequests::global().is_approved(&managed),
            "auto-permit never approves a request on a managed agent"
        );
    }
}

#[cfg(test)]
mod generate_agent_tests {
    use crate::agent::AgentService;
    use crate::api::agent_ws::register_ws_handlers;
    use crate::api::ws_handler::HandlerMap;
    use crate::config::{set_global_config, Ad4mConfig};
    use crate::runtime_service::RuntimeService;
    use crate::test_utils::{
        ensure_test_db, init_v8_platform, setup_agent, setup_wallet, test_languages_directory,
    };
    use crate::types::RequestContext;
    use serde_json::{json, Value};
    use std::sync::Arc;

    /// A RuntimeService on an inert bootstrap seed: `generate_agent` reads the
    /// DM language from it inside the agent lock, where a missing service
    /// panics and poisons the lock for the rest of the test process. The seed's
    /// language-language bundle is not a language, so the post-generate system
    /// language load fails fast into `init_errors` instead of starting
    /// runtimes. Drop puts the slot back to `None` (same pattern as
    /// `secret_leak_tests::RuntimeServiceGuard`).
    struct RuntimeServiceGuard;

    impl RuntimeServiceGuard {
        fn start() -> Self {
            let dir = tempfile::tempdir().unwrap();
            let seed = dir.path().join("seed.json");
            let empty = serde_json::to_value(crate::runtime_service::BootstrapSeed {
                universe: crate::runtime_service::selected_universe(),
                language_language_bundle: "throw new Error('not a language')".to_string(),
                ..Default::default()
            })
            .unwrap();
            std::fs::write(&seed, empty.to_string()).unwrap();
            RuntimeService::init_global_instance(seed.to_string_lossy().into_owned()).unwrap();
            assert!(RuntimeService::global_instance().lock().unwrap().is_some());
            RuntimeServiceGuard
        }
    }

    impl Drop for RuntimeServiceGuard {
        fn drop(&mut self) {
            let instance = RuntimeService::global_instance();
            *instance.lock().unwrap_or_else(|p| p.into_inner()) = None;
        }
    }

    /// A global AgentService on a fresh app dir without `agent.json`: the main
    /// agent is uninitialised (the notion `agent.status` reports as
    /// `isInitialized`) until a `save` writes it. `run_holochain=false` sends
    /// `generate_agent` down its local-language path, never at a conductor.
    /// Drop restores `setup_agent` (which also restores the default config) so
    /// the next test finds the globals it expects.
    struct FreshAgent {
        _tmp: tempfile::TempDir,
        app_path: String,
    }

    impl FreshAgent {
        fn new() -> Self {
            init_v8_platform();
            test_languages_directory();
            setup_wallet();
            ensure_test_db();
            let config = Ad4mConfig {
                run_holochain: Some(false),
                ..Default::default()
            };
            set_global_config(config);

            let tmp = tempfile::tempdir().unwrap();
            let app_path = tmp.path().to_str().unwrap().to_string();
            std::fs::create_dir_all(format!("{app_path}/ad4m")).unwrap();
            AgentService::init_global_instance(app_path.clone());
            FreshAgent {
                _tmp: tmp,
                app_path,
            }
        }

        fn agent_file(&self) -> String {
            format!("{}/ad4m/agent.json", self.app_path)
        }
    }

    impl Drop for FreshAgent {
        fn drop(&mut self) {
            setup_agent();
        }
    }

    async fn generate(passphrase: &str) -> Result<Value, (u16, String)> {
        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        map.dispatch(
            "agent.generate",
            json!({ "passphrase": passphrase }),
            Arc::new(RequestContext::operator_for_test()),
        )
        .await
        .map_err(|e| (e.code, e.message))
    }

    #[tokio::test]
    async fn generate_on_a_fresh_executor_initialises_the_agent() {
        let _runtime = RuntimeServiceGuard::start();
        let fresh = FreshAgent::new();

        let reply = generate("pw-generate-test")
            .await
            .expect("agent.generate on a fresh executor");

        assert_eq!(reply["isInitialized"], json!(true), "{reply}");
        assert_eq!(reply["isUnlocked"], json!(true), "{reply}");
        assert!(
            reply["did"]
                .as_str()
                .unwrap_or_default()
                .starts_with("did:"),
            "{reply}"
        );
        assert!(
            std::path::Path::new(&fresh.agent_file()).exists(),
            "generate must have written agent.json"
        );
    }

    /// A data folder without `mainnet_seed.seed` starts with no runtime service. `agent.generate`
    /// then refuses with a clear error and leaves the agent uninitialised: no keys, no
    /// `agent.json`, and the agent service still answers (it panicked inside its lock before).
    #[tokio::test]
    async fn generate_without_a_loaded_seed_is_refused_and_changes_nothing() {
        let fresh = FreshAgent::new();
        *RuntimeService::global_instance()
            .lock()
            .unwrap_or_else(|p| p.into_inner()) = None;
        let main_key_before = crate::wallet::wallet_backend().get_public_key("main");

        let (code, message) = generate("pw-generate-test")
            .await
            .expect_err("agent.generate without a seed must be refused");

        assert_eq!(code, 409, "{message}");
        assert!(message.contains("mainnet_seed.seed"), "{message}");
        assert!(
            !std::path::Path::new(&fresh.agent_file()).exists(),
            "a refused generate writes no agent.json"
        );
        assert_eq!(
            crate::wallet::wallet_backend().get_public_key("main"),
            main_key_before,
            "a refused generate creates no key"
        );
        assert!(!AgentService::with_global_instance(|s| s.is_initialized()));
    }

    #[tokio::test]
    async fn generate_refuses_an_initialised_agent_without_touching_it() {
        let _runtime = RuntimeServiceGuard::start();
        let fresh = FreshAgent::new();
        AgentService::with_mutable_global_instance(|s| {
            s.create_new_keys();
            s.save("pw-generate-test".to_string());
        });
        let did_before = AgentService::with_global_instance(|s| s.did.clone().unwrap());
        let key_before = crate::wallet::wallet_backend()
            .get_public_key("main")
            .unwrap();
        let file_before = std::fs::read_to_string(fresh.agent_file()).unwrap();

        let (code, message) = generate("a-different-passphrase")
            .await
            .expect_err("agent.generate on an initialised agent must be refused");

        assert_eq!(code, 409, "{message}");
        assert!(message.contains("initialised"), "{message}");
        assert_eq!(
            AgentService::with_global_instance(|s| s.did.clone().unwrap()),
            did_before,
            "the refusal must not have replaced the DID"
        );
        assert_eq!(
            crate::wallet::wallet_backend()
                .get_public_key("main")
                .unwrap(),
            key_before,
            "the refusal must not have replaced the main key"
        );
        assert_eq!(
            std::fs::read_to_string(fresh.agent_file()).unwrap(),
            file_before,
            "the refusal must not have rewritten agent.json"
        );
    }

    /// `agent.lock` takes the passphrase the executor was unlocked with: another
    /// one is refused, the agent stays unlocked and its file is untouched. The
    /// passphrase in use still locks, and the wallet opens under it again.
    #[tokio::test]
    async fn lock_refuses_a_passphrase_that_is_not_the_one_in_use() {
        let fresh = FreshAgent::new();
        AgentService::with_mutable_global_instance(|s| {
            s.create_new_keys();
            s.save("pw-in-use".to_string());
            s.passphrase = Some("pw-in-use".to_string());
        });
        let file_before = std::fs::read_to_string(fresh.agent_file()).unwrap();

        let mut map = HandlerMap::new();
        register_ws_handlers(&mut map);
        let err = map
            .dispatch(
                "agent.lock",
                json!({ "passphrase": "pw-typo" }),
                Arc::new(RequestContext::operator_for_test()),
            )
            .await
            .expect_err("a passphrase that is not the one in use is refused");
        assert_eq!(err.code, 403, "{}", err.message);
        for passphrase in ["pw-typo", "pw-in-use"] {
            assert!(
                !err.message.contains(passphrase),
                "the reply must not carry a passphrase: {}",
                err.message
            );
        }

        assert!(AgentService::with_global_instance(|s| s.is_unlocked()));
        assert_eq!(
            std::fs::read_to_string(fresh.agent_file()).unwrap(),
            file_before,
            "a refused lock must not rewrite agent.json"
        );

        // The passphrase in use still locks, and the wallet opens under it again.
        let locked = map
            .dispatch(
                "agent.lock",
                json!({ "passphrase": "pw-in-use" }),
                Arc::new(RequestContext::operator_for_test()),
            )
            .await
            .expect("the passphrase in use locks");
        assert_eq!(locked["isUnlocked"], json!(false), "{locked}");
        AgentService::with_mutable_global_instance(|s| {
            s.unlock("pw-in-use".to_string())
                .expect("the same passphrase unlocks");
        });
    }
}
