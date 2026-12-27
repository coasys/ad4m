use axum::{extract::FromRequestParts, http::request::Parts};

use super::errors::ApiError;
use crate::agent::capabilities::ListenerReach;
use crate::agent::session::AuthError;
use crate::secret::Secret;
use crate::types::RequestContext;

/// AppState shared across all API handlers.
#[derive(Clone)]
pub struct AppState {
    pub admin_credential: Option<Secret>,
}

/// REST and the OpenAI-compatible API open a session per request from the `Authorization`
/// header or the `token` query parameter.
impl<S: Send + Sync> FromRequestParts<S> for RequestContext
where
    AppState: FromRef<S>,
{
    type Rejection = ApiError;

    async fn from_request_parts(parts: &mut Parts, state: &S) -> Result<Self, Self::Rejection> {
        let app_state = AppState::from_ref(state);

        let auth_header = parts
            .headers
            .get("Authorization")
            .and_then(|v| v.to_str().ok())
            .map(|s| s.strip_prefix("Bearer ").unwrap_or(s))
            .map(|s| s.to_string())
            .unwrap_or_else(|| {
                parts
                    .uri
                    .query()
                    .and_then(|q| {
                        url::form_urlencoded::parse(q.as_bytes())
                            .find(|(k, _)| k == "token")
                            .map(|(_, v)| v.to_string())
                    })
                    .unwrap_or_default()
            });

        // A token that opens no session gets 401: the client logs in again. A locked wallet
        // gets 503: the token may be good, and the client retries after the unlock.
        let ctx = RequestContext::open(
            &auth_header,
            &app_state.admin_credential,
            listener_reach(parts),
        )
        .map_err(|e| match e {
            AuthError::Locked => ApiError::Unavailable(e.to_string()),
            e => ApiError::Unauthorized(e.to_string()),
        })?;

        // Every route that opens a session here does AI work (the OpenAI-compatible API and the
        // transcription feed), so a tenant's session passes the same gate as in the WebSocket
        // dispatcher, as a call that is no read: a `Held` or leaving tenant is refused.
        if let Some(did) = ctx.session.managed_did() {
            crate::hosting::tenants::admit_call(did, parts.uri.path(), false).map_err(
                |refusal| match refusal.status() {
                    403 => ApiError::Forbidden(refusal.to_string()),
                    _ => ApiError::Internal(refusal.to_string()),
                },
            )?;
        }

        // Track last_seen for multi-user mode
        if let Some(did) = ctx.user_did() {
            crate::agent::capabilities::track_last_seen(did).await;
        }
        crate::presence::note_main_agent_activity(ctx.session.as_ref());

        Ok(ctx)
    }
}

/// Headers a reverse proxy sets to name the client it forwards for.
const FORWARDING_HEADERS: [&str; 3] = ["forwarded", "x-forwarded-for", "x-real-ip"];

/// The reach of the caller behind a request: the listener's, as `api::listener_router` marked
/// it, unless the request says a proxy forwarded it.
///
/// An unmarked router reads as `Network`: nothing has shown that its callers are on this
/// machine, so an anonymous caller there is not the operator.
///
/// A proxy on this machine (nginx, Caddy, cloudflared) connects to a loopback listener, so
/// its clients would read as `Loopback`. A request to a loopback listener that carries a
/// forwarding header is `Network`. Local tools do not send these headers, and a caller that
/// forges one can only make itself anonymous. A proxy that sets none of them (a raw TCP
/// forward, `ssh -R`) still reads as `Loopback`: only an admin credential covers that.
pub fn listener_reach(parts: &Parts) -> ListenerReach {
    let marked = parts
        .extensions
        .get::<ListenerReach>()
        .copied()
        .unwrap_or(ListenerReach::Network);
    let forwarded = FORWARDING_HEADERS
        .iter()
        .any(|name| parts.headers.contains_key(*name));
    if forwarded {
        ListenerReach::Network
    } else {
        marked
    }
}

impl<S: Send + Sync> FromRequestParts<S> for ListenerReach {
    type Rejection = std::convert::Infallible;

    async fn from_request_parts(parts: &mut Parts, _state: &S) -> Result<Self, Self::Rejection> {
        Ok(listener_reach(parts))
    }
}

/// Needed for axum's FromRef to extract AppState from the router state.
pub trait FromRef<T> {
    fn from_ref(input: &T) -> Self;
}

impl FromRef<AppState> for AppState {
    fn from_ref(input: &AppState) -> Self {
        input.clone()
    }
}

#[cfg(test)]
mod session_tests {
    use super::*;
    use crate::agent::AgentService;

    // #1175: REST and the OpenAI-compatible API used to decode the token again for every
    // user lookup. The extractor now opens a session and the request context carries it.
    #[tokio::test]
    async fn a_rest_request_with_a_user_token_carries_the_users_session() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let email = "rest.session@example.org";
        let did = crate::test_utils::create_test_user(email);
        let token = crate::user_management::generate_user_jwt(email, "test").unwrap();

        let request = axum::http::Request::builder()
            .uri("/v1/models")
            .header("Authorization", format!("Bearer {token}"))
            .extension(ListenerReach::Network)
            .body(())
            .unwrap();
        let (mut parts, _) = request.into_parts();
        let state = AppState {
            admin_credential: Some("the-admin-credential".into()),
        };
        let ctx = RequestContext::from_request_parts(&mut parts, &state)
            .await
            .unwrap_or_else(|_| panic!("the extractor accepts a user token"));

        assert_eq!(ctx.session.managed_did(), Some(did.as_str()));
        assert!(!ctx.is_operator());
        assert_eq!(ctx.user_did(), Some(did.as_str()));
        assert_eq!(
            ctx.acts_as(),
            crate::agent::AgentContext::managed(did.clone())
        );
        assert_eq!(
            AgentService::email_for_did(&did).unwrap(),
            email,
            "the agent's account is still the user's"
        );
    }

    /// What the HTTP extractor makes of a request that carries `token`.
    async fn extract(token: &str) -> Result<RequestContext, ApiError> {
        let mut request = axum::http::Request::builder()
            .uri("/v1/models")
            .extension(ListenerReach::Network);
        if !token.is_empty() {
            request = request.header("Authorization", format!("Bearer {token}"));
        }
        let (mut parts, _) = request.body(()).unwrap().into_parts();
        let state = AppState {
            admin_credential: Some("the-admin-credential".into()),
        };
        RequestContext::from_request_parts(&mut parts, &state).await
    }

    // A user whose DID does not load used to get a request context with `Err` capabilities.
    #[test]
    fn a_user_without_a_loadable_identity_opens_no_request_context() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        // A user whose agent no wallet key derives: the token names it, the session cannot
        // sign as it.
        let token = crate::test_utils::keyless_user_token("rest.nokey@example.org");
        let refused = RequestContext::open(
            &token,
            &Some("the-admin-credential".into()),
            ListenerReach::Network,
        );
        assert!(
            matches!(refused, Err(AuthError::NoIdentity(_))),
            "{:?}",
            refused.err()
        );
    }

    // A dead token used to reach the handler with `Err` capabilities, and failed there with
    // whatever that route answered. Now the client gets 401 and logs in again.
    #[tokio::test]
    async fn the_http_extractor_answers_401_for_a_token_that_opens_no_session() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let revoked = crate::test_utils::granted_token(crate::agent::capabilities::AuthInfo {
            app_name: "a revoked app".to_string(),
            ..Default::default()
        });
        let grants = crate::agent::grants::Grants::global();
        grants.revoke(&grants.find(&revoked)).unwrap();
        let (ungranted, _) =
            crate::agent::capabilities::token::sign_token("no grant".to_string(), 3600, None)
                .unwrap();

        let expired = crate::test_utils::expired_user_token("rest.expired@example.org");
        for token in [
            revoked.as_str(),
            expired.as_str(),
            ungranted.as_str(),
            "not-a-jwt",
        ] {
            match extract(token).await {
                Err(ApiError::Unauthorized(reason)) => assert!(!reason.is_empty()),
                Err(other) => panic!("token {token:.20}…: expected 401, got {other:?}"),
                Ok(_) => panic!("token {token:.20}…: the extractor accepted a dead token"),
            }
        }
        let response =
            axum::response::IntoResponse::into_response(extract("not-a-jwt").await.err().unwrap());
        assert_eq!(response.status(), axum::http::StatusCode::UNAUTHORIZED);
    }

    #[tokio::test]
    async fn the_http_extractor_accepts_an_empty_token() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        // The anonymous set reads the multi-user setting. Initialise the database only when
        // no test has, so this does not wipe one another test is using.
        if crate::db::Ad4mDb::global_instance()
            .lock()
            .unwrap()
            .is_none()
        {
            crate::db::Ad4mDb::init_global_instance(":memory:").unwrap();
        }
        let ctx = extract("")
            .await
            .unwrap_or_else(|e| panic!("refused: {e:?}"));
        assert!(!ctx.is_operator());
        assert_eq!(
            ctx.session.principal,
            crate::agent::session::Principal::Anonymous
        );
    }

    // The OpenAI-compatible routes used to skip the tenant gate that the WebSocket dispatcher
    // runs, so a `Held` tenant could still spend the host's AI over HTTP.
    #[tokio::test]
    async fn the_http_extractor_refuses_a_held_tenant_and_admits_an_active_one() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::perspectives::interpretation_test_support::ensure_db_init();
        crate::config::set_global_config(crate::config::Ad4mConfig::default());
        let email = "rest.held@example.org";
        let did = crate::test_utils::create_test_user(email);
        let token = crate::user_management::generate_user_jwt(email, "test").unwrap();
        let db = crate::db_backend::db_backend();
        crate::db::Ad4mDb::with_global_instance(|db| db.clear_hosting_for_test().unwrap());
        let held = crate::db::TenantRow {
            id: "t-rest".into(),
            did_scid: "did:scid:coasys:1:t-rest".into(),
            device_key_name: Some("user:t-rest".into()),
            device_did: Some(did.clone()),
            state: "held".into(),
            joined_via: "\"anyone\"".into(),
            created_at: 10,
            activated_at: Some(11),
            detached_at: None,
            pending_expires_at: None,
            moving_to: None,
        };
        db.insert_tenant(&held).unwrap();

        match extract(&token).await {
            Err(ApiError::Forbidden(reason)) => {
                assert!(reason.starts_with("not-admitted"), "{reason}")
            }
            Err(other) => panic!("expected 403, got {other:?}"),
            Ok(_) => panic!("the extractor admitted a held tenant"),
        }

        let mut active = held.clone();
        active.state = "active".into();
        assert!(db.transition_tenant("t-rest", &["held"], &active).unwrap());
        let ctx = extract(&token)
            .await
            .unwrap_or_else(|e| panic!("an active tenant was refused: {e:?}"));
        assert_eq!(ctx.session.managed_did(), Some(did.as_str()));
    }
}
