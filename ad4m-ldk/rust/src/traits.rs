//! Capability traits implemented by Language structs. Spec §6.
//!
//! Languages implement only the traits corresponding to the capabilities
//! they support. The `ad4m_language!` macro then generates `#[no_mangle]`
//! shims *only* for the listed capabilities — the WASM export table is
//! therefore minimal and export-presence-as-capability-detection works.

use crate::errors::LanguageResult;
use crate::types::*;

/// Required lifecycle for every Language.
pub trait Language: 'static {
    fn name() -> &'static str;
    fn version() -> &'static str;
    fn is_public() -> bool {
        false
    }
    /// Async so that languages can register Holochain DNAs, await zome
    /// calls, or otherwise use any of the Promise-returning imports
    /// during initialization. Languages whose init logic is sync can
    /// simply write `async fn init() -> LanguageResult<Self> { Ok(...) }`
    /// — there is no runtime cost for a future that never suspends.
    fn init() -> impl std::future::Future<Output = LanguageResult<Self>>
    where
        Self: Sized;
    fn teardown(&mut self) -> LanguageResult<()> {
        Ok(())
    }
    /// Returns the interactions available for the given expression
    /// address. Spec §5.7 — the runtime calls this per expression to
    /// discover what actions can be performed against it. Languages
    /// that don't expose per-expression interactions can ignore the
    /// address argument and return a static list (or `Vec::new()`).
    fn interactions(&self, _address: Address) -> Vec<Interaction> {
        Vec::new()
    }

    /// Execute a named interaction against an expression. Spec §5.7 —
    /// Rust ALDK languages cannot return JS callables in `interactions()`
    /// (the list crosses the wasm-bindgen boundary as plain JSON), so
    /// the runtime calls this top-level method to actually invoke the
    /// chosen interaction. JS-authored languages can keep the legacy
    /// closure form on the interaction object; this method is the
    /// Rust-friendly counterpart.
    ///
    /// Default implementation returns `Ok(None)` so languages without
    /// interactions don't need to override it.
    fn expression_interact(
        &mut self,
        _address: Address,
        _name: String,
        _parameters: serde_json::Value,
    ) -> LanguageResult<Option<serde_json::Value>> {
        Ok(None)
    }
}

/// `expression` capability — authoring + retrieving expressions.
///
/// Per-expression actions ("interactions") are described via the
/// `Language::interactions(address)` lifecycle method and invoked
/// through the `Interaction` object the runtime constructs from that
/// description — there is no top-level `expressionInteract` export.
///
/// Both methods return a `Future` so languages can call async host
/// imports (`holochain_call`, HTTP via `fetch`, …). Languages whose
/// implementation is synchronous can simply write `async fn` — a
/// future that never suspends has no runtime cost.
///
/// `expression_get` takes `&self`: a `&self` method may be declared
/// `concurrent:` in `ad4m_language!`, sharing the instance's read side
/// with other concurrent calls; `&mut` methods always run alone.
pub trait ExpressionCapability: Language {
    fn expression_create(
        &mut self,
        content: serde_json::Value,
    ) -> impl std::future::Future<Output = LanguageResult<Address>>;
    fn expression_get(
        &self,
        address: Address,
    ) -> impl std::future::Future<Output = LanguageResult<Option<Expression>>>;
}

/// `identity` capability — the agent language's identity interface
/// (section 5.8 of `docs-src/language-interface-spec.md`), with the offer
/// and claim calls of device linking. Each call maps to
/// one store route. The language signs nothing and holds no key: signed
/// events and requests pass through unchanged. A refusal is an
/// [`IdentityErrorCode`] converted into the `LanguageError`
/// (`Err(IdentityErrorCode::NotFound.into())`).
///
/// The executor calls these only on the language at
/// `system_addresses.agent_language`.
pub trait IdentityCapability: Language {
    /// `GET /v1/logs/{scid}?from=`: one page of at most [`LOG_PAGE_EVENTS`](crate::identity::LOG_PAGE_EVENTS)
    /// events from `from`, read from the language's own store only. A did:scid `src` hint
    /// names another host; the executor fetches that host itself over the did:scid host
    /// profile, never through the language.
    fn identity_log(
        &self,
        did: String,
        from: u64,
    ) -> impl std::future::Future<Output = LanguageResult<Option<LogPage>>>;
    /// `GET /v1/heads/{scid}`
    fn identity_head(
        &self,
        did: String,
    ) -> impl std::future::Future<Output = LanguageResult<Option<SignedHead>>>;
    /// `POST /v1/logs/{scid}/events`
    fn identity_append(
        &mut self,
        did: String,
        req: AppendRequest,
    ) -> impl std::future::Future<Output = LanguageResult<SignedHead>>;
    /// `GET /v1/keys/{multikey}?wait=` (0–8 seconds)
    fn identity_key_owner(
        &self,
        multikey: String,
        wait_s: u8,
    ) -> impl std::future::Future<Output = LanguageResult<Option<KeyIndexEntry>>>;
    /// `GET /v1/pow`
    fn identity_pow_params(&self) -> impl std::future::Future<Output = LanguageResult<PowParams>>;
    /// `POST /v1/notes/{scid}`
    fn identity_attach_note(
        &mut self,
        did: String,
        token: String,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<VouchNote>>;
    /// `PUT /v1/agents/{did}`; no signed request for a did:key record.
    fn identity_put_agent(
        &mut self,
        record: AgentRecord,
        req: Option<SignedRequest>,
    ) -> impl std::future::Future<Output = LanguageResult<()>>;
    /// `POST /v1/offers/{scid}`
    fn identity_open_offer(
        &mut self,
        offer: SignedOffer,
    ) -> impl std::future::Future<Output = LanguageResult<OfferOpened>>;
    /// `GET /v1/offers/{scid}?wait=`, signed by the current master key.
    fn identity_list_offers(
        &self,
        did: String,
        req: SignedRequest,
        wait_s: u8,
    ) -> impl std::future::Future<Output = LanguageResult<Vec<OfferListing>>>;
    /// `DELETE /v1/offers/{scid}/{offerId}`, signed by the current master key.
    fn identity_cancel_offer(
        &mut self,
        did: String,
        offer_id: String,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<()>>;
    /// `POST /v1/offers/{scid}/{offerId}/claim`
    fn identity_claim_offer(
        &mut self,
        did: String,
        offer_id: String,
        claim: Claim,
    ) -> impl std::future::Future<Output = LanguageResult<ClaimReceipt>>;
    /// `GET /v1/offers/{scid}/{offerId}/state?key=&wait=`
    fn identity_offer_state(
        &self,
        did: String,
        offer_id: String,
        key: String,
        wait_s: u8,
    ) -> impl std::future::Future<Output = LanguageResult<OfferProgress>>;
    /// `PUT /v1/inbox/pre/{pre}` (the write carries `bind`) or `PUT /v1/inbox/{scid}/{keyId}`,
    /// signed by the current master key.
    fn identity_inbox_put(
        &mut self,
        address: InboxAddress,
        write: InboxWrite,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<InboxStored>>;
    /// `GET` of an inbox `?wait=` (0–8 seconds) `&after=`, with a pre-join read for `{pre}` or
    /// a signed request by the device key for `{scid, keyId}`. One page of the messages whose
    /// `seq` is above `after` (0 reads from the start), at most `MAX_INBOX_PAGE_BYTES`; the
    /// reader asks again with the last `seq` until a page is empty.
    fn identity_inbox_list(
        &mut self,
        address: InboxAddress,
        auth: InboxAuth,
        wait_s: u8,
        after: u64,
    ) -> impl std::future::Future<Output = LanguageResult<Vec<InboxMessage>>>;
    /// `DELETE` of message `id` of an inbox, authenticated as for a list.
    fn identity_inbox_ack(
        &mut self,
        address: InboxAddress,
        id: String,
        auth: InboxAuth,
    ) -> impl std::future::Future<Output = LanguageResult<()>>;
    /// `GET /v1/private/{scid}`: the record with the store's receipt; `None` before the first
    /// write.
    fn identity_get_record(
        &mut self,
        did: String,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<Option<StoredRecord>>>;
    /// `PUT /v1/private/{scid}`.
    fn identity_put_record(
        &mut self,
        did: String,
        record: SealedRecord,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<RecordStored>>;
    /// `POST /v1/requests/{scid}`.
    fn identity_post_request(
        &mut self,
        did: String,
        post: PostedRequest,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<RequestPosted>>;
    /// `GET /v1/requests/{scid}?since=`.
    fn identity_list_requests(
        &mut self,
        did: String,
        since: u64,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<Vec<DeviceRequest>>>;
    /// `DELETE /v1/requests/{scid}/{id}`.
    fn identity_delete_request(
        &mut self,
        did: String,
        id: String,
        req: SignedRequest,
    ) -> impl std::future::Future<Output = LanguageResult<()>>;
}

/// `token` capability — the agent language's token interface
/// (section 5.9 of `docs-src/language-interface-spec.md`, interfaces only).
/// Accounts are DIDs and amounts decimal strings; the language signs
/// through its context. A refusal is a
/// [`TokenErrorCode`] converted into the `LanguageError`. Transfers reach
/// the executor as the `token-transfer` language signal
/// (`runtime::emit_token_transfer`).
///
/// The executor calls these only on the language at
/// `system_addresses.agent_language`.
pub trait TokenCapability: Language {
    fn token_assets(&self) -> impl std::future::Future<Output = LanguageResult<Vec<String>>>;
    fn token_balance(
        &self,
        account: String,
        asset: String,
    ) -> impl std::future::Future<Output = LanguageResult<TokenBalance>>;
    /// Sends from the agent that the language runs for.
    fn token_send(
        &mut self,
        to: String,
        asset: String,
        amount: Amount,
        memo: Option<String>,
    ) -> impl std::future::Future<Output = LanguageResult<TokenTransfer>>;
    /// Transfers to the agent, newest last, after `cursor`.
    fn token_received(
        &self,
        cursor: Option<String>,
        limit: u32,
    ) -> impl std::future::Future<Output = LanguageResult<TransferPage>>;
}

/// `perspective-commit` capability — writing diffs.
pub trait PerspectiveCommitCapability: Language {
    fn perspective_commit(&mut self, diff: PerspectiveDiff) -> LanguageResult<()>;
}

/// `perspective-sync` capability — gossip/pull/render.
pub trait PerspectiveSyncCapability: Language {
    fn perspective_sync_sync(&mut self) -> LanguageResult<PerspectiveDiff>;
    fn perspective_sync_render(&mut self) -> LanguageResult<Perspective>;
    fn perspective_sync_current_revision(&mut self) -> LanguageResult<Option<String>>;
}

/// `perspective-missing` capability (optional, beside `perspective-sync`):
/// of `links`, the ones the remote lacks, compared by author, timestamp,
/// source, predicate (`""` = none) and target. `None` when the language does
/// not know what the remote holds. When a language exports it, the
/// executor's fallback sync asks this in batches instead of rendering.
pub trait PerspectiveMissingCapability: Language {
    fn perspective_sync_missing(
        &mut self,
        links: Vec<LinkExpression>,
    ) -> LanguageResult<Option<Vec<LinkExpression>>>;
}

/// `perspective-query` capability — structured reads.
pub trait PerspectiveQueryCapability: Language {
    fn perspective_query_supported_kinds(&self) -> Vec<String>;
    fn perspective_query_run(&mut self, request: QueryRequest) -> LanguageResult<QueryResponse>;
}

/// `peers` capability.
pub trait PeersCapability: Language {
    fn peers_set_local(&mut self, agents: Vec<Did>) -> LanguageResult<()>;
    fn peers_remote(&self) -> LanguageResult<Vec<Did>>;
}

/// `telepresence` capability.
pub trait TelepresenceCapability: Language {
    fn telepresence_set_online_status(&mut self, status: serde_json::Value) -> LanguageResult<()>;
    fn telepresence_get_online_agents(&self) -> LanguageResult<serde_json::Value>;
    fn telepresence_send_signal(
        &self,
        remote_did: Did,
        payload: serde_json::Value,
    ) -> LanguageResult<serde_json::Value>;
    fn telepresence_send_broadcast(
        &self,
        payload: serde_json::Value,
    ) -> LanguageResult<serde_json::Value>;
}

/// `language-source` capability — fetching language source bundles.
///
/// Only the "language language" (the bootstrap language that stores and
/// distributes language bundles) implements this. The executor calls
/// `language_get_source(address)` when it needs to install a language
/// from the network.
///
/// Async because the implementation typically fetches from a remote store.
pub trait LanguageSourceCapability: Language {
    fn language_get_source(
        &self,
        address: Address,
    ) -> impl std::future::Future<Output = LanguageResult<String>>;
}

/// Optional Holochain signal handler. Auto-wired when the language
/// declares `holochain_signal` in the `ad4m_language!` macro.
pub trait HolochainSignalHandler: Language {
    fn handle_holochain_signal(&mut self, signal: serde_json::Value) -> LanguageResult<()>;
}

/// `mount` capability — the classes and records a language exposes in a
/// mounted perspective (the Rust counterpart of the JS LDK's
/// `defineLanguage({ mount })`).
///
/// `mount_shapes()` answers `{ version, shapes: [{ name, shape }] }`.
/// With `#[derive(Ad4mModel)]` on the mounted classes it is typically
/// one line — `MountShapes::from_classes` strips `node_shape_uri` and
/// resolves the `{language}` placeholder in interaction-command sources and
/// targets against this language's own address, exactly like the JS
/// `mount.classes` form:
///
/// ```ignore
/// fn mount_shapes(&self) -> LanguageResult<MountShapes> {
///     Ok(MountShapes::from_classes("1", &[
///         GoldenRecord::generate_shacl(),
///     ]))
/// }
/// ```
///
/// `mount_snapshot()` is async because building the record list usually
/// reaches the remote service through async host imports (`httpFetch`).
pub trait MountCapability: Language {
    fn mount_shapes(&self) -> LanguageResult<MountShapes>;
    fn mount_snapshot(
        &mut self,
    ) -> impl std::future::Future<Output = LanguageResult<MountSnapshot>>;
}
