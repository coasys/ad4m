//! The private details record and the request box, through the agent language (spec section
//! 17). The executor never decrypts a record: an app does. The log lists as this device's `enc`
//! key either the wallet's or one an app on this machine holds (the desktop's custody service,
//! when it claimed with `canKeepMaster`). For an entry sealed to the wallet's key the operator
//! may have the executor unwrap the record key (`identity.unwrapRecordKey`), and the app
//! decrypts the record with it; an app unwraps an entry sealed to its own key itself. The device
//! signs its own holder fact for its record entry (`identity.signHolderFact`, for the custody
//! channel only). A read, a
//! record write and a deletion pass the request the caller signed with the identity's master
//! key (the custody service, a restoring app), or, when the caller gives none, sign one with
//! this agent's device key at its [`DevicePosition`]. A post is the device key's only: the
//! store refuses a master key there.
//!
//! [`DevicePosition`] is also what the inbox pull and the person's profile sign with: the
//! agent's device key in its identity's log at the trusted seq, and the store-signed head there.
//! Those write for the person, so a bot or sign-in key has no position for them
//! ([`IdentityService::device_position`]); the membrane's pass request takes a bot key too
//! ([`IdentityService::pass_position`]).

use ad4m_identity_core::did_of;
use ad4m_identity_core::Multikey;
use ad4m_ldk::identity::{PostedRequest, SignedHead};
use serde::Serialize;

use super::device::{body_bytes, device_key, store_request, WalletSigner, REQUEST_TTL_S};
use super::service::{backend_error, cache_error, db, now, IdentityService};
use super::types::{
    convert, DeleteRequestParams, DeviceRequest, HolderFact, PostRequestParams, RecordKey,
    RecordParams, RecordPutParams, RecordStored, RequestPosted, RequestsParams, SealedRecord,
    SignHolderFactParams, SignedRequest, StoredRecord, UnwrapRecordKeyParams,
};
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;

/// The lifetime this executor gives a request it posts to the box
/// (`ad4m_identity_core::requests::REQUEST_POST_TTL_S`): the store's limit less the clock skew a
/// store behind this executor's clock still accepts.
const REQUEST_BOX_TTL_S: u64 = ad4m_identity_core::requests::REQUEST_POST_TTL_S;

/// Where an agent's device key stands in its identity's log: what a store request it signs
/// names.
pub struct DevicePosition {
    pub agent: AgentContext,
    pub scid: String,
    pub did: String,
    /// The device key, a multikey.
    pub key: Multikey,
    /// Its id in the log (`d3`).
    pub key_id: String,
    /// The accepted head at the log's trusted seq.
    pub head: SignedHead,
}

impl DevicePosition {
    /// A store request for `method path` with `body` (empty for a read), signed by the device
    /// key at this position.
    pub fn request(
        &self,
        method: &str,
        path: &str,
        body: &[u8],
    ) -> Result<ad4m_ldk::identity::SignedRequest, WsRpcError> {
        let signer = WalletSigner::new(&self.agent).map_err(WsRpcError::internal)?;
        let request = store_request(
            &signer,
            &self.did,
            &self.key_id,
            &self.head,
            method,
            path,
            body,
            now() + REQUEST_TTL_S,
        )
        .map_err(WsRpcError::internal)?;
        signer.check().map_err(WsRpcError::internal)?;
        Ok(request)
    }

    /// The device key's signature over the envelope of `sealed` (`coasys:private-record`), for
    /// an envelope that names this device key as its `signer`; 400 `signer` otherwise.
    pub fn sign_envelope(&self, sealed: &SealedRecord) -> Result<String, WsRpcError> {
        use ad4m_identity_core::build::Signer;
        if sealed.signer != self.key_id {
            return Err(WsRpcError::bad_request(format!(
                "signer: an unsigned record must name this device's key {}, not {}",
                self.key_id, sealed.signer
            )));
        }
        let envelope: ad4m_identity_core::record::SealedRecord =
            convert(sealed).map_err(|e| WsRpcError::bad_request(e.to_string()))?;
        let bytes = ad4m_identity_core::record::envelope_signing_bytes(&self.scid, &envelope)
            .map_err(|e| WsRpcError::bad_request(e.to_string()))?;
        let signer = WalletSigner::new(&self.agent).map_err(WsRpcError::internal)?;
        let sig = signer.sign(&bytes);
        signer.check().map_err(WsRpcError::internal)?;
        Ok(ad4m_hash_chain::encode_proof_value(&sig))
    }
}

impl IdentityService {
    /// `agent`'s [`DevicePosition`] for a write for the person: bound to an identity
    /// (`identity_agents`), its key a device key of that log valid at the trusted seq, without
    /// the bot or the sign-in mark. `None` when the agent speaks for no one.
    pub async fn device_position(
        &self,
        agent: &AgentContext,
    ) -> Result<Option<DevicePosition>, WsRpcError> {
        self.position_where(agent, |state, id| state.speaks_for_person(id))
            .await
    }

    /// `agent`'s [`DevicePosition`] for the membrane's pass request (`POST /v1/pass`): as
    /// [`Self::device_position`], a bot key included (the store gives a bot of a vouched identity
    /// a pass). `None` for a sign-in key, which the store gives none.
    pub async fn pass_position(
        &self,
        agent: &AgentContext,
    ) -> Result<Option<DevicePosition>, WsRpcError> {
        self.position_where(agent, |state, id| !state.is_sign_in(id))
            .await
    }

    /// `agent`'s device key in its bound identity's log at the trusted seq, when `admits` takes
    /// its key id and the key is valid there.
    async fn position_where(
        &self,
        agent: &AgentContext,
        admits: impl Fn(&ad4m_identity_core::KeyState, &str) -> bool,
    ) -> Result<Option<DevicePosition>, WsRpcError> {
        let (agent_did, key) = device_key(agent).map_err(WsRpcError::internal)?;
        let Some(scid) = db(|db| db.agent_identity(&agent_did))? else {
            return Ok(None);
        };
        let Some((chain, head)) = self.cache.trusted_head(&scid).await.map_err(cache_error)? else {
            return Ok(None);
        };
        let (state, trusted) = (chain.state(), head.seq);
        let Some(key_id) = super::resolver::device_key_id(state, &key)
            .filter(|id| admits(state, id) && state.key_valid_at(id, trusted))
        else {
            return Ok(None);
        };
        Ok(Some(DevicePosition {
            agent: agent.clone(),
            did: did_of(&scid),
            scid,
            key,
            key_id,
            head,
        }))
    }

    /// [`Self::device_position`], or 409 `no-identity`.
    pub async fn bound_position(&self, agent: &AgentContext) -> Result<DevicePosition, WsRpcError> {
        self.device_position(agent).await?.ok_or_else(|| {
            super::service::error(
                409,
                "no-identity: this agent's device key speaks for no identity",
            )
        })
    }

    /// The request a call passes: the caller's, or one this agent's device key signs.
    fn request_for(
        &self,
        position: &DevicePosition,
        given: Option<&SignedRequest>,
        method: &str,
        path: &str,
        body: &[u8],
    ) -> Result<ad4m_ldk::identity::SignedRequest, WsRpcError> {
        match given {
            Some(request) => convert(request).map_err(|e| WsRpcError::bad_request(e.to_string())),
            None => position.request(method, path, body),
        }
    }

    /// The identity and the store request of a record read or write. A caller's request names
    /// its identity, so it serves an executor that speaks for no one yet (an app restoring with
    /// the words signs with the master key the words derive); the store checks its signature.
    /// Without one, `agent`'s device key signs at its position.
    async fn record_request(
        &self,
        agent: &AgentContext,
        given: Option<&SignedRequest>,
        method: &str,
        body: &[u8],
    ) -> Result<(String, ad4m_ldk::identity::SignedRequest), WsRpcError> {
        if let Some(given) = given {
            let request: ad4m_ldk::identity::SignedRequest =
                convert(given).map_err(|e| WsRpcError::bad_request(e.to_string()))?;
            let did = request.req.did.clone();
            let scid = ad4m_identity_core::scid_of(&did).ok_or_else(|| {
                WsRpcError::bad_request(format!("{did} is not a did:scid:coasys:1"))
            })?;
            if request.req.path != format!("/v1/private/{scid}") || request.req.method != method {
                return Err(WsRpcError::bad_request(
                    "invalid: the request is not for this identity's record",
                ));
            }
            return Ok((did, request));
        }
        let position = self.bound_position(agent).await?;
        let path = format!("/v1/private/{}", position.scid);
        let request = position.request(method, &path, body)?;
        Ok((position.did, request))
    }

    /// `identity.record`: the sealed private record of `agent`'s identity with the store's
    /// receipt for it, both as the store answered; `null` before the first write.
    pub async fn record(
        &self,
        agent: &AgentContext,
        params: &RecordParams,
    ) -> Result<Option<StoredRecord>, WsRpcError> {
        let (did, request) = self
            .record_request(agent, params.request.as_ref(), "GET", b"")
            .await?;
        let record = self
            .backend
            .get_record(&did, &request)
            .await
            .map_err(backend_error)?;
        wire(&record)
    }

    /// `identity.recordPut`: writes the next version of the sealed record; answers the version,
    /// the stored envelope's `sig` and the store's receipt for the write. An envelope with an empty `sig` is this device's
    /// write: its `signer` must be the agent's device key id, and the device key signs the
    /// envelope in the wallet (an app's device key never leaves it). A signed envelope (a
    /// master-signed write) passes unchanged.
    pub async fn record_put(
        &self,
        agent: &AgentContext,
        params: &RecordPutParams,
    ) -> Result<RecordStored, WsRpcError> {
        let mut sealed = params.record.clone();
        if sealed.sig.is_empty() {
            let position = self.bound_position(agent).await?;
            sealed.sig = position.sign_envelope(&sealed)?;
        }
        let record: ad4m_ldk::identity::SealedRecord =
            convert(&sealed).map_err(|e| WsRpcError::bad_request(e.to_string()))?;
        let body = body_bytes(&record).map_err(WsRpcError::internal)?;
        let (did, request) = self
            .record_request(agent, params.request.as_ref(), "PUT", &body)
            .await?;
        let stored = self
            .backend
            .put_record(&did, &record, &request)
            .await
            .map_err(backend_error)?;
        Ok(RecordStored {
            version: stored.version,
            sig: record.sig,
            receipt: wire(&stored.receipt)?,
        })
    }

    /// `identity.unwrapRecordKey`: the record key that `wrapped`, this device's entry of a
    /// record of `agent`'s identity, seals to the agent's device key, opened in the wallet. A
    /// locked wallet is 503 `unavailable`; an entry that does not open is 400 `open`.
    pub async fn unwrap_record_key(
        &self,
        agent: &AgentContext,
        params: &UnwrapRecordKeyParams,
    ) -> Result<RecordKey, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let wallet = crate::wallet::wallet_backend();
        let name = agent
            .wallet_key_name()
            .map_err(|e| WsRpcError::internal(e.to_string()))?;
        if !wallet.is_unlocked() {
            return Err(super::service::error(
                503,
                "unavailable: the wallet is locked",
            ));
        }
        let key = wallet
            .unwrap_record_key(&name, &position.scid, &params.wrapped)
            .map_err(|e| WsRpcError::bad_request(format!("open: {e}")))?;
        Ok(RecordKey {
            key: bs58::encode(key.as_ref()).into_string(),
        })
    }

    /// `identity.signHolderFact` (the custody channel admitted the caller): `agent`'s device key
    /// signs, about itself, which master key it keeps and in which vault (none without
    /// `masterIndex` and `vault`), as its fact
    /// number `n`. The scid and the key id are the device's own position, never the caller's, so
    /// a device speaks for no other. The executor keeps no master key: the app that does adds
    /// the fact's `masterSig`, without which the fact keeps no master.
    pub async fn sign_holder_fact(
        &self,
        agent: &AgentContext,
        params: &SignHolderFactParams,
    ) -> Result<HolderFact, WsRpcError> {
        use ad4m_identity_core::build::Signer;
        let kept = match (params.master_index, &params.vault) {
            (Some(index), Some(vault)) => Some((
                index,
                vault
                    .parse()
                    .map_err(|e: String| WsRpcError::bad_request(e))?,
            )),
            (None, None) => None,
            _ => return Err(WsRpcError::bad_request("masterIndex and vault go together")),
        };
        let position = self.bound_position(agent).await?;
        let mut fact = ad4m_identity_core::record::HolderFact::unsigned(
            &position.scid,
            &position.key_id,
            kept,
            params.n,
        );
        // The scid and key id come from the bound position, so only the caller's `n` (above
        // 2^53 − 1, which canonical JSON cannot carry) makes this fail.
        let bytes = fact
            .signing_bytes()
            .map_err(|e| WsRpcError::bad_request(e.to_string()))?;
        let signer = WalletSigner::new(&position.agent).map_err(WsRpcError::internal)?;
        let sig = signer.sign(&bytes);
        signer.check().map_err(WsRpcError::internal)?;
        fact.sig = ad4m_hash_chain::encode_proof_value(&sig);
        wire(&fact)
    }

    /// `identity.requests`: the request box since `since` (unix seconds, default all).
    pub async fn requests(
        &self,
        agent: &AgentContext,
        params: &RequestsParams,
    ) -> Result<Vec<DeviceRequest>, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let path = format!("/v1/requests/{}", position.scid);
        let request = self.request_for(&position, params.request.as_ref(), "GET", &path, b"")?;
        let requests = self
            .backend
            .list_requests(&position.did, params.since.unwrap_or(0), &request)
            .await
            .map_err(backend_error)?;
        wire(&requests)
    }

    /// `identity.postRequest`: posts a request to the box; it lives until `expires` (at most,
    /// and by default, 7 days).
    pub async fn post_request(
        &self,
        agent: &AgentContext,
        params: &PostRequestParams,
    ) -> Result<RequestPosted, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let post = PostedRequest {
            body: convert(&params.body).map_err(|e| WsRpcError::bad_request(e.to_string()))?,
            expires: params.expires.unwrap_or_else(|| now() + REQUEST_BOX_TTL_S),
        };
        let path = format!("/v1/requests/{}", position.scid);
        let body = body_bytes(&post).map_err(WsRpcError::internal)?;
        let request = position.request("POST", &path, &body)?;
        let posted = self
            .backend
            .post_request(&position.did, &post, &request)
            .await
            .map_err(backend_error)?;
        wire(&posted)
    }

    /// `identity.deleteRequest`: deletes request `id` (the poster's, or by the master key).
    pub async fn delete_request(
        &self,
        agent: &AgentContext,
        params: &DeleteRequestParams,
    ) -> Result<bool, WsRpcError> {
        let position = self.bound_position(agent).await?;
        let path = format!("/v1/requests/{}/{}", position.scid, params.id);
        let request = self.request_for(&position, params.request.as_ref(), "DELETE", &path, b"")?;
        self.backend
            .delete_request(&position.did, &params.id, &request)
            .await
            .map_err(backend_error)?;
        Ok(true)
    }
}

/// The agent language's answer as this module's RPC type.
fn wire<A: Serialize, B: serde::de::DeserializeOwned>(value: &A) -> Result<B, WsRpcError> {
    convert(value).map_err(|e| WsRpcError::internal(format!("the agent language answered {e}")))
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::identity::cache::tests::{accept_signed, trusting, FakeStore, TestLog};
    use crate::identity::device::enc_key_of;
    use crate::identity::types::DeviceRequestBody;
    use ad4m_hash_chain::{decode_proof_value, hash_bytes};
    use ad4m_identity_core::build::{add_unsigned, cosign};
    use ad4m_identity_core::{verify_signed, REQUEST_DOMAIN};
    use std::sync::Arc;

    /// A managed agent whose key is `d2` of a person's log the store signed, on a service over
    /// that store.
    pub(crate) struct Bound {
        pub service: Arc<IdentityService>,
        pub store: Arc<FakeStore>,
        pub agent: AgentContext,
        pub key: String,
        pub log: TestLog,
    }

    impl Bound {
        pub async fn new(seed: u8) -> Bound {
            Bound::with_life(seed, ad4m_identity_core::KeyLife::Standing).await
        }

        /// [`Bound::new`] with the agent's key added as a `life` key (a bot's, a sign-in key).
        pub async fn with_life(seed: u8, life: ad4m_identity_core::KeyLife) -> Bound {
            crate::test_utils::setup_wallet();
            crate::test_utils::setup_agent();
            let user = crate::test_utils::create_test_user(&format!(
                "bound-{}@example.org",
                uuid::Uuid::new_v4().simple()
            ));
            let agent = AgentContext::managed(user);
            let (agent_did, key) = device_key(&agent).unwrap();
            let mut log = TestLog::new(seed);
            let chain = log.chain();
            let device = ad4m_identity_core::DeviceKey {
                id: chain.state().next_device_id(),
                enc: enc_key_of(&key).unwrap(),
                sign: key.clone(),
                life,
            };
            let mut add = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
            cosign(&mut add, "m0", &log.master).unwrap();
            log.events.push(add);
            let store = Arc::new(FakeStore::new(log.events.clone()));
            let cache = Arc::new(trusting());
            accept_signed(&cache, &log.events).await;
            let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store.clone();
            let service = Arc::new(IdentityService {
                resolver: Arc::new(crate::identity::resolver::Resolver::new(
                    cache.clone(),
                    backend.clone(),
                    None,
                    false,
                )),
                backend,
                cache,
                store_url: Some("http://store.test".into()),
                challenges: Default::default(),
                inbox: Default::default(),
                audiences: Default::default(),
                connect: Default::default(),
                store_keys_source: crate::identity::StoreSource::Config,
                main_identity: Default::default(),
            });
            db(|db| db.set_agent_identity(&agent_did, &log.scid(), now())).unwrap();
            Bound {
                service,
                store,
                agent,
                key,
                log,
            }
        }
    }

    /// The executor relays the signed envelope whole: the writer's key id and signature and the
    /// recovery key's master attestation reach the store and come back from a read unchanged,
    /// and so does the store's receipt, from the write and from the read. A field it dropped
    /// would break the envelope signature, or the receipt's, that every reader checks.
    #[tokio::test]
    async fn the_record_passes_the_signed_envelope_and_the_recovery_attestation_unchanged() {
        let world = Bound::new(72).await;
        let service = &world.service;
        let wire_record = serde_json::json!({
            "version": 1,
            "wrapped": {"d2": "AAAA", "recovery": "RRRR"},
            "keyHash": hash_bytes(b"record key").to_string(),
            "recoveryKey": "z6LSRec",
            "recoveryAttestation": {"keyId": "m0", "n": 3, "sig": "zAtt"},
            "nonce": "zN",
            "ciphertext": "CCCC",
            "signer": "d2",
            "sig": "zSig",
        });
        let params: RecordPutParams =
            serde_json::from_value(serde_json::json!({ "record": wire_record })).unwrap();
        let stored = service.record_put(&world.agent, &params).await.unwrap();
        let held = world.store.record.lock().unwrap().clone().unwrap();
        let receipt = serde_json::to_value(&held.receipt).unwrap();
        assert_eq!(
            serde_json::to_value(&stored).unwrap(),
            serde_json::json!({ "version": 1, "sig": "zSig", "receipt": receipt })
        );
        let read = service
            .record(&world.agent, &RecordParams::default())
            .await
            .unwrap()
            .expect("the stored record");
        assert_eq!(
            serde_json::to_value(&read).unwrap(),
            serde_json::json!({ "record": wire_record, "receipt": receipt })
        );
        // The store's signature over the envelope as it reached it: still a receipt a reader
        // takes for this log.
        let sealed: ad4m_identity_core::record::SealedRecord =
            serde_json::from_value(wire_record.clone()).unwrap();
        let core_receipt: ad4m_identity_core::record::RecordReceipt =
            serde_json::from_value(receipt).unwrap();
        assert_eq!(
            core_receipt.envelope,
            ad4m_identity_core::record::envelope_hash(&world.log.scid(), &sealed).unwrap()
        );
        assert_eq!(
            core_receipt.store,
            format!("did:key:{}", world.store.key.multikey())
        );
        assert_eq!(core_receipt.kel_hash, world.log.chain().head().hash);
        let seen = world.store.requests.lock().unwrap().clone();
        let (call, put) = &seen[0];
        assert_eq!(*call, "put_record");
        let ldk: ad4m_ldk::identity::SealedRecord = serde_json::from_value(wire_record).unwrap();
        assert_eq!(put.req.body_hash, hash_bytes(&body_bytes(&ldk).unwrap()));
    }

    /// Without a request from the caller, each call signs one with the agent's device key at
    /// the trusted head, for the store that signed it, over the route and body it sends.
    #[tokio::test]
    async fn the_record_and_the_request_box_sign_with_the_device_key() {
        let world = Bound::new(71).await;
        let service = &world.service;
        let scid = world.log.scid();
        assert!(service
            .record(&world.agent, &RecordParams::default())
            .await
            .unwrap()
            .is_none());
        let sealed = crate::identity::types::SealedRecord {
            version: 1,
            wrapped: [("d1".to_string(), "AAAA".to_string())].into(),
            key_hash: hash_bytes(b"record key").to_string(),
            recovery_key: None,
            recovery_attestation: None,
            nonce: "zN".into(),
            ciphertext: "CCCC".into(),
            signer: "d1".into(),
            sig: "zSig".into(),
        };
        let stored = service
            .record_put(
                &world.agent,
                &RecordPutParams {
                    record: sealed.clone(),
                    request: None,
                },
            )
            .await
            .unwrap();
        assert_eq!(stored.version, 1);
        assert_eq!(
            service
                .record(&world.agent, &RecordParams::default())
                .await
                .unwrap(),
            Some(StoredRecord {
                record: sealed.clone(),
                receipt: stored.receipt.clone(),
            })
        );
        service
            .post_request(
                &world.agent,
                &PostRequestParams {
                    body: DeviceRequestBody::SendMaster {},
                    expires: None,
                },
            )
            .await
            .unwrap();
        service
            .requests(&world.agent, &RequestsParams::default())
            .await
            .unwrap();
        assert!(service
            .delete_request(
                &world.agent,
                &DeleteRequestParams {
                    id: "r1".into(),
                    request: None
                }
            )
            .await
            .unwrap());

        let ldk_record: ad4m_ldk::identity::SealedRecord = convert(&sealed).unwrap();
        let expected = [
            ("get_record", "GET", format!("/v1/private/{scid}"), vec![]),
            (
                "put_record",
                "PUT",
                format!("/v1/private/{scid}"),
                body_bytes(&ldk_record).unwrap(),
            ),
            ("get_record", "GET", format!("/v1/private/{scid}"), vec![]),
            (
                "post_request",
                "POST",
                format!("/v1/requests/{scid}"),
                vec![],
            ),
            (
                "list_requests",
                "GET",
                format!("/v1/requests/{scid}"),
                vec![],
            ),
            (
                "delete_request",
                "DELETE",
                format!("/v1/requests/{scid}/r1"),
                vec![],
            ),
        ];
        let seen = world.store.requests.lock().unwrap().clone();
        assert_eq!(seen.len(), expected.len());
        let head = world.log.chain().head().clone();
        for ((call, request), (want, method, path, body)) in seen.iter().zip(expected) {
            assert_eq!(*call, want);
            let req = &request.req;
            assert_eq!(
                (req.method.as_str(), req.path.as_str()),
                (method, path.as_str()),
                "{call}"
            );
            assert_eq!(req.key_id, "d2");
            assert_eq!(req.did, did_of(&scid));
            assert_eq!(
                (req.kel_seq, req.kel_hash.as_str()),
                (head.seq, head.hash.as_str())
            );
            assert_eq!(req.store, format!("did:key:{}", world.store.key.multikey()));
            if call != &"post_request" {
                assert_eq!(req.body_hash, hash_bytes(&body), "{call}");
            }
            let sig = decode_proof_value(&request.sig).unwrap();
            assert!(
                verify_signed(REQUEST_DOMAIN, req, &world.key, &sig),
                "{call}"
            );
        }
    }

    /// An agent bound to no identity gets 409 `no-identity` for its own record, but a caller's
    /// own request is passed as it is, for the identity it names: an app restoring with the
    /// words reads and writes the record before its executor speaks for anyone. A request for
    /// another path is refused before the store.
    #[tokio::test]
    async fn an_unbound_agent_has_no_record_and_a_given_request_passes_unchanged() {
        let world = Bound::new(72).await;
        let user = crate::test_utils::create_test_user(&format!(
            "unbound-{}@example.org",
            uuid::Uuid::new_v4().simple()
        ));
        let unbound = AgentContext::managed(user);
        let refused = world
            .service
            .record(&unbound, &RecordParams::default())
            .await
            .unwrap_err();
        assert_eq!(refused.code, 409);
        assert!(
            refused.message.starts_with("no-identity"),
            "{}",
            refused.message
        );

        let position = world.service.bound_position(&world.agent).await.unwrap();
        let path = format!("/v1/private/{}", position.scid);
        let given = position.request("GET", &path, b"").unwrap();
        let mirror: SignedRequest = convert(&given).unwrap();
        world
            .service
            .record(
                &unbound,
                &RecordParams {
                    request: Some(mirror),
                },
            )
            .await
            .unwrap();
        let seen = world.store.requests.lock().unwrap().clone();
        assert_eq!(seen.last().unwrap().1, given);

        let elsewhere = position
            .request("GET", "/v1/private/elsewhere", b"")
            .unwrap();
        let refused = world
            .service
            .record(
                &world.agent,
                &RecordParams {
                    request: Some(convert(&elsewhere).unwrap()),
                },
            )
            .await
            .unwrap_err();
        assert_eq!(refused.code, 400, "{}", refused.message);
        assert_eq!(world.store.requests.lock().unwrap().len(), seen.len());
    }

    /// The record key of the agent's entry opens in the wallet and decrypts that version; an
    /// entry sealed to another device's key does not open.
    #[tokio::test]
    async fn the_record_key_of_the_agents_entry_opens_in_the_wallet() {
        use ad4m_identity_core::record::{decrypt_record, seal_record, PrivateRecord, Seen};
        let world = Bound::new(73).await;
        let chain = world.log.chain();
        let record = PrivateRecord {
            words_checked_at: Some(7),
            ..Default::default()
        };
        let sealed = seal_record(
            &chain,
            1,
            &record,
            None,
            &world.log.master,
            &mut rand::rngs::OsRng,
        )
        .unwrap();
        let key = world
            .service
            .unwrap_record_key(
                &world.agent,
                &UnwrapRecordKeyParams {
                    wrapped: sealed.wrapped["d2"].clone(),
                },
            )
            .await
            .unwrap();
        let bytes: [u8; 32] = bs58::decode(&key.key)
            .into_vec()
            .unwrap()
            .try_into()
            .unwrap();
        let receipt = ad4m_identity_core::record::sign_receipt(
            &world.log.scid(),
            &sealed,
            &chain.head(),
            chrono::Utc::now().timestamp() as u64,
            &world.store.key.0,
        )
        .unwrap();
        let stores = [world.store.key.multikey()];
        assert_eq!(
            decrypt_record(
                &sealed,
                &receipt,
                &chain,
                &stores,
                &mut Seen::default(),
                &bytes
            ),
            Ok(record)
        );
        assert!(!format!("{key:?}").contains(&key.key));

        let refused = world
            .service
            .unwrap_record_key(
                &world.agent,
                &UnwrapRecordKeyParams {
                    wrapped: sealed.wrapped["d1"].clone(),
                },
            )
            .await
            .unwrap_err();
        assert_eq!(refused.code, 400);
        assert!(refused.message.starts_with("open"), "{}", refused.message);
    }

    /// An envelope with an empty `sig` is this device's write: the device key signs it in the
    /// wallet, and the store gets an envelope that verifies as the device's. One that names
    /// another key is refused before anything is signed.
    #[tokio::test]
    async fn an_unsigned_envelope_is_signed_by_the_device_key() {
        use ad4m_identity_core::record::{check_sealed, seal_unsigned, PrivateRecord, Writer};
        let world = Bound::new(74).await;
        let chain = world.log.chain();
        let record = PrivateRecord {
            words_checked_at: Some(9),
            ..Default::default()
        };
        let unsigned = seal_unsigned(
            &chain,
            1,
            &record,
            None,
            "d2".into(),
            &mut rand::rngs::OsRng,
        )
        .unwrap();
        assert!(unsigned.sig.is_empty());
        let params = RecordPutParams {
            record: convert(&unsigned).unwrap(),
            request: None,
        };
        let written = world
            .service
            .record_put(&world.agent, &params)
            .await
            .unwrap();
        let stored: ad4m_identity_core::record::SealedRecord = convert(
            &world
                .service
                .record(&world.agent, &RecordParams::default())
                .await
                .unwrap()
                .unwrap()
                .record,
        )
        .unwrap();
        // The answer's `sig` is the stored envelope's, so the writer can check the receipt.
        assert_eq!(written.sig, stored.sig);
        assert_eq!(
            check_sealed(&stored, &chain),
            Ok(Writer::Device("d2".into()))
        );

        let other = seal_unsigned(
            &chain,
            2,
            &record,
            None,
            "m0".into(),
            &mut rand::rngs::OsRng,
        )
        .unwrap();
        let refused = world
            .service
            .record_put(
                &world.agent,
                &RecordPutParams {
                    record: convert(&other).unwrap(),
                    request: None,
                },
            )
            .await
            .unwrap_err();
        assert_eq!(refused.code, 400);
        assert!(refused.message.starts_with("signer"), "{}", refused.message);
    }

    /// The holder fact names the agent's own identity and key id and is that key's word, which
    /// keeps the named master once that master signed it too (`held_master`); without a master
    /// index it says the device keeps none. An agent that
    /// speaks for no identity signs nothing.
    #[tokio::test]
    async fn the_holder_fact_is_signed_about_this_device() {
        use ad4m_identity_core::record::{held_master, DeviceEntry};
        let world = Bound::new(75).await;
        let chain = world.log.chain();
        let vault = ad4m_identity_core::record::VaultId([7; 16]).to_string();
        let sign = |index: Option<u32>, n| {
            let vault = index.map(|_| vault.clone());
            let service = world.service.clone();
            let agent = world.agent.clone();
            async move {
                service
                    .sign_holder_fact(
                        &agent,
                        &SignHolderFactParams {
                            master_index: index,
                            vault,
                            n,
                        },
                    )
                    .await
                    .unwrap()
            }
        };
        fn entry(fact: &impl serde::Serialize) -> DeviceEntry {
            serde_json::from_value(serde_json::json!({
                "name": "n", "kind": "desktop-app", "runsExecutor": true,
                "holdsMaster": true, "holderFact": fact,
            }))
            .unwrap()
        }
        let signed = sign(Some(0), 7).await;
        // The device's signature alone keeps no master: the app that has it adds `masterSig`.
        assert_eq!(held_master(&chain, "d2", &entry(&signed)), None);
        let mut kept: ad4m_identity_core::record::HolderFact = wire(&signed).unwrap();
        kept.prove(&world.log.master).unwrap();
        assert_eq!(
            (kept.scid.clone(), kept.key_id.as_str(), kept.holds_master),
            (world.log.scid(), "d2", true)
        );
        assert_eq!(held_master(&chain, "d2", &entry(&kept)), Some(0));
        assert_eq!(held_master(&chain, "d1", &entry(&kept)), None);
        // The caller's counter is part of what the device signed.
        assert_eq!(kept.n, 7);
        let renumbered = ad4m_identity_core::record::HolderFact {
            n: 8,
            ..kept.clone()
        };
        assert_eq!(held_master(&chain, "d2", &entry(&renumbered)), None);
        // So is the vault.
        assert_eq!(
            kept.vault.as_ref().map(|v| v.to_string()),
            Some(vault.clone())
        );
        let moved = ad4m_identity_core::record::HolderFact {
            vault: Some(ad4m_identity_core::record::VaultId([8; 16])),
            ..kept.clone()
        };
        assert_eq!(held_master(&chain, "d2", &entry(&moved)), None);
        let none = sign(None, 8).await;
        assert!(!none.holds_master);
        assert_eq!(none.master_index, None);
        assert_eq!(none.vault, None);
        assert_eq!(held_master(&chain, "d2", &entry(&none)), None);

        // A counter canonical JSON cannot carry is the caller's error.
        let too_high = world
            .service
            .sign_holder_fact(
                &world.agent,
                &SignHolderFactParams {
                    master_index: None,
                    vault: None,
                    n: ad4m_hash_chain::MAX_SAFE_INTEGER + 1,
                },
            )
            .await
            .unwrap_err();
        assert_eq!(too_high.code, 400, "{}", too_high.message);

        let refused = world
            .service
            .sign_holder_fact(
                &AgentContext::managed(crate::test_utils::create_test_user(
                    "nobody-75@example.org",
                )),
                &SignHolderFactParams::default(),
            )
            .await
            .unwrap_err();
        assert_eq!(refused.code, 409, "{}", refused.message);
    }

    /// A refresh that accepts a newer head while a position is read does not fail the read:
    /// the position is the one of the snapshot it started from.
    #[tokio::test]
    async fn a_head_accepted_while_a_position_is_read_does_not_fail_it() {
        let world = Bound::new(73).await;
        let chain = world.log.chain();
        let head = chain.head();
        let newer = world
            .store
            .key
            .sign_head(chain.id(), head.seq + 1, &head.hash, 2);
        *crate::identity::cache::tests::ADVANCE_AFTER_HEAD_READ
            .lock()
            .unwrap() = Some(newer);

        let position = world.service.bound_position(&world.agent).await.unwrap();

        assert!(
            crate::identity::cache::tests::ADVANCE_AFTER_HEAD_READ
                .lock()
                .unwrap()
                .is_none(),
            "the head read took the newer head"
        );
        assert_eq!(position.head.seq, head.seq);
    }
}
