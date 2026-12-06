//! What the log of a person says about one of their bots' keys: whether it is listed with the
//! bot mark, valid, and the scope (actions, expiry) the log gives it. `crate::bots` reads it on
//! every call a bot makes within its grant, so the log is the ceiling of what a grant allows.

use ad4m_identity_core::BotScope;

use super::key_login::RENEW_READ_TIMEOUT;
use super::resolver::{SessionKey, SessionKeyError};
use super::service::IdentityService;
use super::verdict::KeyVerdict;

/// How old a log may be when a bot's read (a call or an event) reads it: the key sessions'
/// re-check interval.
pub const BOT_KEY_MAX_AGE: u64 = super::key_login::KEY_RECHECK_INTERVAL.as_secs();

/// For a bot's write or join, which reads the store first: how old (under this many seconds)
/// the store's last answer for the log may be when the store does not answer now.
pub const BOT_WRITE_GRACE: u64 = 30;

/// A bot's key in its owner's log, at the log's trusted seq.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BotKey {
    /// The key's id in the log (`d3`).
    pub key_id: String,
    pub verdict: KeyVerdict,
    /// The bot mark's scope; `None` for a key without the bot mark.
    pub scope: Option<BotScope>,
}

/// Why a bot's key could not be read.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum BotKeyError {
    /// The log lists no such device key at its trusted seq: the holder has not confirmed the
    /// bot's claim yet, or the log is not here.
    NotListed,
    /// The store did not answer and the cached log is too old.
    StoreUnavailable,
}

impl From<SessionKeyError> for BotKeyError {
    fn from(error: SessionKeyError) -> Self {
        match error {
            SessionKeyError::NotListed => BotKeyError::NotListed,
            SessionKeyError::StoreUnavailable => BotKeyError::StoreUnavailable,
        }
    }
}

impl IdentityService {
    /// The key `key` (a multikey) in the log of `scid` for a bot's read, read from the store
    /// first when the cached log is older than [`BOT_KEY_MAX_AGE`].
    pub async fn bot_key(&self, scid: &str, key: &str) -> Result<BotKey, BotKeyError> {
        let found = self
            .resolver
            .session_key(scid, key, BOT_KEY_MAX_AGE)
            .await?;
        self.with_bot_scope(found).await
    }

    /// The key for a bot's write or join: read from the store now, so a revocation the store
    /// holds refuses the next one. When the store does not answer (within
    /// [`RENEW_READ_TIMEOUT`]), the cached log serves while the store's last answer for it is
    /// younger than [`BOT_WRITE_GRACE`]; else [`BotKeyError::StoreUnavailable`].
    pub async fn bot_key_now(&self, scid: &str, key: &str) -> Result<BotKey, BotKeyError> {
        let read =
            tokio::time::timeout(RENEW_READ_TIMEOUT, self.resolver.session_key(scid, key, 0)).await;
        let found = match read {
            Ok(Ok(found)) => found,
            Ok(Err(SessionKeyError::NotListed)) => return Err(BotKeyError::NotListed),
            Ok(Err(SessionKeyError::StoreUnavailable)) | Err(_) => {
                self.resolver.cached_session_key(scid, key).await?
            }
        };
        // Also bounds a read the store answered with a head behind the cached one, which is
        // no read of the cached log.
        if super::service::now().saturating_sub(found.checked_at) >= BOT_WRITE_GRACE {
            return Err(BotKeyError::StoreUnavailable);
        }
        self.with_bot_scope(found).await
    }

    /// `found` with the bot scope the cached log gives its key at the trusted seq.
    async fn with_bot_scope(&self, found: SessionKey) -> Result<BotKey, BotKeyError> {
        let scope = match self.cache.trusted(&found.scid).await {
            Ok(Some((chain, seq))) => chain.state().bot_scope_at(&found.key_id, seq).cloned(),
            Ok(None) => return Err(BotKeyError::NotListed),
            Err(e) => {
                log::warn!("identity: reading the log of {} for a bot: {e}", found.scid);
                return Err(BotKeyError::StoreUnavailable);
            }
        };
        Ok(BotKey {
            key_id: found.key_id,
            verdict: found.verdict,
            scope,
        })
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use std::sync::atomic::Ordering;
    use std::sync::Arc;

    use ad4m_identity_core::build::revoke;
    use ad4m_identity_core::{BotScope, KeyLife};
    use ed25519_dalek::SigningKey;
    use serde_json::json;

    use super::*;
    use crate::agent::capabilities::{perspective_query_capability, perspective_update_capability};
    use crate::api::guards::Guard;
    use crate::api::ws_handler::WsRpcError;
    use crate::db::{BotGrantRow, BotRow};
    use crate::identity::cache::tests::{accept_signed, trusting, FakeStore, TestLog};
    use crate::identity::device::{enc_key_of, multikey_of};
    use crate::identity::key_login::tests::{add_key, service_over};
    use crate::identity::service::now;
    use crate::identity::TEST_SERVICE;
    use crate::types::RequestContext;

    /// A person's log on a store with a bot key (`d2`), the bot in the registry and database
    /// with a grant, and the agent of this executor that speaks for the person (`d1`).
    pub(crate) struct BotWorld {
        pub service: Arc<IdentityService>,
        pub store: Arc<FakeStore>,
        pub log: TestLog,
        pub bot: BotRow,
        pub owner_agent: String,
    }

    impl BotWorld {
        pub async fn new(seed: u8) -> BotWorld {
            crate::test_utils::ensure_test_db();
            // A main-agent session reads the config's signing key name.
            let configured = crate::config::GLOBAL_AD4M_CONFIG
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .is_some();
            if !configured {
                crate::config::set_global_config(Default::default());
            }
            let mut log = TestLog::new(seed);
            let key = SigningKey::from_bytes(&[seed.wrapping_add(2); 32]);
            let multikey = multikey_of(&format!("did:key:{}", key_text(&key))).unwrap();
            add_key(
                &mut log,
                multikey.to_string(),
                enc_key_of(&multikey).unwrap(),
                KeyLife::Bot(BotScope {
                    can: vec!["read".into(), "write".into(), "join".into()],
                    expires: 4_000_000_000,
                }),
            );
            let owner_agent = format!("did:key:{}", key_text(&log.device));
            let store = Arc::new(FakeStore::new(log.events.clone()));
            let service = Arc::new(service_over(Arc::new(trusting()), store.clone()));
            accept_signed(&service.cache, &log.events).await;
            crate::db::Ad4mDb::with_global_instance(|db| {
                db.set_agent_identity(&owner_agent, &log.scid(), 1)
            })
            .unwrap();
            let bot = BotRow {
                did: format!("did:key:{multikey}"),
                username: format!("bot-{seed}@bots.ad4m"),
                name: "helper".into(),
                owner: log.scid(),
                offer_id: "offer".into(),
                created_at: 1,
                grant: BotGrantRow {
                    spaces: vec!["space".into(), "neighbourhood://n".into()],
                    can: vec!["read".into(), "write".into(), "join".into()],
                    expires: Some(4_000_000_000),
                    state: "active".into(),
                    version: 1,
                    updated_at: 1,
                },
            };
            crate::db_backend::db_backend().add_bot(&bot).unwrap();
            crate::bots::remember(bot.clone());
            BotWorld {
                service,
                store,
                log,
                bot,
                owner_agent,
            }
        }

        /// The bot check of `method` in the grant's space, as dispatch runs it.
        async fn admit(&self, method: &str) -> Result<(), WsRpcError> {
            let guard = match method {
                "perspective.addLink" => Guard::perspective(perspective_update_capability),
                _ => Guard::perspective(perspective_query_capability),
            };
            let params = json!({"uuid": "space", "url": "neighbourhood://n"});
            let mut ctx = RequestContext::user_for_test(&self.bot.did, vec![]);
            ctx.reason = Some("meet".into());
            crate::bots::admit(&self.bot, method, &guard, &params, &ctx, false)
                .await
                .map(|_| ())
        }
    }

    fn key_text(key: &SigningKey) -> String {
        use ad4m_identity_core::build::Signer;
        key.key()
    }

    fn refused_as(answer: Result<(), WsRpcError>, status: u16, code: &str) {
        let error = answer.expect_err(code);
        assert_eq!(error.code, status, "{error:?}");
        assert!(error.message.starts_with(code), "{error:?}");
    }

    #[tokio::test]
    async fn a_bot_write_after_a_key_log_revoke_is_refused_at_once() {
        let mut world = BotWorld::new(210).await;
        TEST_SERVICE
            .scope(world.service.clone(), async {
                for method in ["perspective.addLink", "neighbourhood.join"] {
                    world.admit(method).await.unwrap();
                }
                // The store holds the revocation; the cache was read a moment ago.
                let event = revoke(
                    &world.log.chain(),
                    &world.log.master,
                    &["d2".to_string()],
                    None,
                )
                .unwrap();
                world.log.events.push(event);
                *world.store.events.lock().unwrap() = world.log.events.clone();
                // A read serves the cached log for up to `BOT_KEY_MAX_AGE`.
                world.admit("perspective.queryLinks").await.unwrap();
                for method in ["perspective.addLink", "neighbourhood.join"] {
                    refused_as(world.admit(method).await, 403, "bot-revoked");
                }
            })
            .await;
    }

    #[tokio::test]
    async fn a_bot_write_with_the_store_down_takes_a_read_under_30_seconds_old() {
        let world = BotWorld::new(213).await;
        let scid = world.log.scid();
        world.store.store_down.store(true, Ordering::SeqCst);
        TEST_SERVICE
            .scope(world.service.clone(), async {
                // Never read from the store in this run.
                refused_as(
                    world.admit("perspective.addLink").await,
                    503,
                    "store-unavailable",
                );
                world.service.cache.note_read(&scid, now() - 20);
                world.admit("perspective.addLink").await.unwrap();
                world
                    .service
                    .cache
                    .note_read(&scid, now() - BOT_WRITE_GRACE);
                refused_as(
                    world.admit("perspective.addLink").await,
                    503,
                    "store-unavailable",
                );
                // A read keeps the longer age.
                world.admit("perspective.queryLinks").await.unwrap();
            })
            .await;
    }

    #[tokio::test(start_paused = true)]
    async fn a_bot_write_does_not_wait_on_a_stalled_store() {
        let world = BotWorld::new(216).await;
        let scid = world.log.scid();
        world
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(ad4m_identity_core::did_of(&scid), Default::default());
        world.service.cache.note_read(&scid, now() - 5);
        TEST_SERVICE
            .scope(world.service.clone(), async {
                let started = tokio::time::Instant::now();
                world.admit("perspective.addLink").await.unwrap();
                assert!(started.elapsed() >= RENEW_READ_TIMEOUT);
            })
            .await;
    }
}
