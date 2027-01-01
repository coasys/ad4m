# identity/ — agent guide

The executor's side of `did:scid:coasys:1`: which
identity each local agent's device key speaks for, the key logs it checked, and the
`identity.*` calls (registered with their guards in `api/identity_ws.rs`).

| File | What |
|---|---|
| `mod.rs` | `init` (at start, after the database), `service()`, `IdentitySettings` (`identity.storeUrl`, `identity.storeKeys`, else the bootstrap seed's `identityStore`; `identity.allowPrivateSrc`), `write_agent_language_settings`, the `identity-fork` publisher; re-exports `verify_expression` |
| `resolver.rs` | The one place that decides what a log says. `key_valid_at_anchor` and `verify_expression` (both up to the log's trusted seq, `KelCache::trusted`) (an expression by a `did:scid` author with its `proof.record`, for `LanguageController::verify_expression_proof`; the record anchors the key); `Resolver::resolve` (`identity.resolve`): DID URL parsing, sources, the up-front `src` check, the negative cache, `did:key` → person, the DID Core result. Links: `check_signed_with` (the verdict and person of a signed link from the key map, no I/O), `Resolver::author_of` / `lookup_signer` (key map, then the key index confirmed against the log), `Resolver::prepare` (fills the key map before links are stored). Sessions: `Resolver::session_key` / `cached_session_key` (`SessionKey`: a device key's verdict and bot mark in a named log at its trusted seq, the log read from the store when older than the caller allows, where only a successful read counts as fresh (a failed attempt or a store `Behind` the cached head never does); a failed admission read backs off per identity for `SESSION_READ_BACKOFF` and answers `StoreUnavailable` meanwhile; `SessionKeyError::StoreUnavailable` fails closed) |
| `key_login.rs` | Login with a device key: `Challenges` (one use, 60 s; by `ChallengeSource`: at most 100 open per address, loopback one address, IPv6 by /64, 10 000 in all; a key session's renewal challenge from its grant's own slot, outside that pool, replaced on reissue; expired ones go on every issue), `login` (challenge, executor DID, `audience` origin against `Audiences`, signature over `signing_bytes("coasys:session", statement)`, key, role: the operator record's identity gets the operator role, else the local agent that speaks for it, else `not-known`; after the grant is minted, a fresh read bounded by `KEY_READ_TIMEOUT` checks the key and the selected agent again and ends the grant if either no longer qualifies, falling back to the cached verdict in an outage; a login dropped after the mint ends its grant (`EndUnlessAnswered`)), `renew` (the whole read — lock wait included — is bounded by `RENEW_READ_TIMEOUT`, under the SDK's call timeout and capped by what is left of the grant's validity less a small margin, so a stalled read never starves the cached-verdict fallback nor lets the session's end cancel the call before it answers; a cache that cannot read its log is an outage, not a verdict), `session_info`, `end_all_sessions`, `sign_statement` (`agent.signSessionStatement`, `.local_only()`: a key-login operator is never "on this machine", on a loopback listener too, so it and every other local-only method refuse it; every other method admits it as the operator, `agent.generate`, `agent.import`, `agent.lock`, `runtime.exportData` and `runtime.importData` included), `end_key_grants_revoked_in_cache` (the start-up pass over every key-bound grant against the cached verdict alone, run in `lib.rs` after `load_local_identities`, once the agent service is initialised and the agent loaded — its `agent_speaks` check reads the main DID and panics before — and before the API serves: ends a grant whose key the persisted log shows revoked or unlisted, even when no grant-table write of its end ever landed), `run_key_session_watch` (ends a key's grants on its `VerdictChange`, on a subscription `init` makes before the replay at start — it waits for the main agent's DID before its first pass, the subscription holding what fires meanwhile — and on the 5-minute re-check, a store read whatever the cache's age: the per-key reads run together under one deadline — the interval — least-recently-attempted first (`RecheckAttempts`, whose entries a pass drops for keys no longer live) and at once-count sized to the key count, so every key's read starts within the interval and a stalled read starves no other key; a key whose read came back not-admitting ends its grants when that verdict arrives, not at the deadline; a pass made due while one runs starts when the running pass ends, not on the next tick; a key whose read fails or times out is judged on the cached verdict first: a cached revocation — or a trusted log that does not list the key at all — ends its grants now, while a cached valid verdict is no fresh check and the outage grace still applies; a cache holding no log of the identity at all is no verdict either, so the same grace holds it). Every path that ends or keeps a key-bound grant — the change, the re-check, the start-up pass and renewal — also ends it when the grant's agent no longer speaks for the identity (bound to another identity in `identity_agents` — a missing binding keeps the grant — or its own device key not admitted at the trusted seq: `NotListed` ends it, a cache that cannot judge — unreadable or holding no log — keeps it), as `role_for` asked at the mint) |
| `verdict.rs` | `LinkVerdict` (`Valid`, `Invalid(reason)`, `CantCheck`, `Flagged`) and `judge`, a pure function of the signature, the anchor, the signer's log and the space order; `KeyVerdict`, `VerdictChange`, `key_verdict` |
| `membrane.rs` | The membrane header of a language's write to a service of the seed (`is_seed_service`: any write, not a read, to a URL with the scheme and authority of one of `BootstrapSeed::service_urls`: gateway, link server, hosting index, identity store, identity services, relay login; a cleartext URL for an https service gets no header; a service that needs no pass for a route ignores the header; the `POST /v1/login` of `sfu/turn_grant.rs` is not a language's write but uses the same `header_for`). A pass opens a door, never a login: no service takes it in place of its own proof. `header_for` (reads and writes to other URLs: `Unsigned`), `signing_agent` (the agent the call runs for; the main agent for a managed agent bound to no identity, a guest), the pass of each signing agent from `POST /v1/pass` (a store request of its device key; kept, asked again 600 s before it ends, one fetch at a time for each agent, a wait of at most 3 s so a bare write still fits in `httpFetch`'s 10 s; a held pass that has not ended serves when the store does not answer, and only a refusal drops it; a store that did not answer is not asked again for 30 s; a refusal is kept for its device key for `REFUSED_FOR_S` (60 s), so the writes in that time answer `Bare(reason)` without a request, and `forget_refusal` drops it when `publish` appends events to the identity's log, a vouching note or a key), `Membrane::{Header, Authorization, Unsigned, Bare(reason)}`; a write to the gateway gets `Authorization` (`Bearer $AD4M_GATEWAY_TOKEN`, `operator_credential`) when that variable is set, the gateway's `REPLACE_TOKEN` that the bootstrap publish uses. The variable covers every write of the process (guests too) and skips the gateway's write-once check: set it only for the publish run, never on an executor that serves agents. The pass request is signed at `pass_position` (`record.rs`): a device key valid at the trusted seq, a bot key included, as the store's `POST /v1/pass` takes. An agent bound to no identity, one whose key is no valid device key or is a sign-in key (the store gives it no pass), and a call with no identity module, is `Unsigned`: there is no reason to give. The store's `403` (`not-vouched`, `sign-in-key`, `denied`), and a store that gives neither a pass nor a `403` (`store-unreachable`), is `Bare(reason)` at every service: the write goes out without the header and the service decides (a store that is away stops no write that needs no pass). Called by the op `agent_membrane` (`js_core/agent_extension.rs`), which the `fetch` wrapper of `js_core/language_bootstrap.js` asks for each non-read request; a `membrane-required` answer to a `Bare` write gets the store's reason. The pass request of `fetch_pass` does not go through `header_for` |
| `src_fetch.rs` | `SrcFetch`: the executor's reader of a foreign `src` over the did:scid host profile (`GET /v1/logs/{scid}?from=`), for `Resolver` only. `PublicOnly` (the client's DNS resolver: public addresses only), `refuse_private_host` (IP literals, `localhost`), no redirects, no proxy, HTTPS only, timeouts, body cap |
| `backend.rs` | `IdentityBackend` (`log(did, from)`, `key_owner`, …), `IdentityError`; `AgentLanguageBackend` calls the agent language through `agent_language_for` (a JS envelope reads refusals back as `IdentityErrorCode`) |
| `cache.rs` | `KelCache`: events in `SqliteChainStore` (`coasys:kel`) in `ad4m_db.sqlite`, the accepted head in `identity_heads`, `refresh` (at most `MAX_PAGES` pages; one fetch per log at a time, and a waiter takes the chain of a fetch that began after it called and succeeded; `refresh_or_give_up` also takes the failure of any fetch that failed after it called), `ingest`, `accept` (a lower store head: `Behind` or `Conflict`, a fork only with a valid rival), `trusted` (the log and its accepted head's seq), forks, `reset` (`identity.resetLog`), `refreshed_within` (the in-memory time of each log's last refresh), `store_behind`; fork checks `rival_signer`, `holding_rival` (one fork per signing master, `identity_fork_signers`); `KeyMap` (every trusted log by signing key, and the store's "no log" answers for 15 minutes; `global_key_map`), `subscribe` (a `VerdictChange` when an accepted head changes a key's verdict) |
| `head.rs` | `verify_head` (`ad4m_identity_core::HeadStatement` under a key of `identity.storeKeys`) |
| `device.rs` | the agent's device key, its X25519 `enc` key (`did_key`, no second secret), `WalletSigner`, `store_request` (a store request signed by a device key at a store-signed head) and `body_bytes` (the JCS bytes its `bodyHash` covers) |
| `operator.rs` | `admits_first_link`, `first_link_check`, `main_incept_check`, `record_operator_at_init` (`ad4m-executor init --operator`), `validate_operator_did` (the `--reset` pre-wipe check) |
| `record.rs` | `DevicePosition` (an agent's device key at its log's trusted seq: what a store request it signs names; `device_position`, `bound_position` for the writes for the person, without a bot or sign-in key; `pass_position` for the membrane's pass request, a bot key included), and the private record and request box calls (`identity.record`, `recordPut`, `signHolderFact`, `unwrapRecordKey` (with the wallet enc key; a custody service unwraps an entry sealed to its own enc key itself, and calls this only for one its key does not open, which a device linked without keeping the master key has: sealed to the wallet's), `requests`, `postRequest`, `deleteRequest`): the request the caller's master key signed, or one the agent's device key signs; a post is the device key's only. A caller's record request names its identity, so `record`/`recordPut` with one serve an agent bound to no identity yet (a restore from the words); it must be for `/v1/private/{scid}` with the call's method, else 400 before the store |
| `custody.rs` | The custody channel's guard `admit` (the custody credential = `Principal::Custody`, on a loopback listener of an executor started with `--custody-channel`; the admin credential and every other caller get 403 `no-custody-channel`) and `CUSTODY_METHODS` with `admit_call`: the custody credential is no operator and holds no capability; dispatch lets it reach only the calls on that list (403 `not-a-custody-call` for any other), and `Session::open` refuses it off a loopback listener. The credential is the first line of stdin at start (`config::read_custody_credential`), held in memory only and wiped on drop: never the environment or a flag, which `/proc/<pid>/environ` and `/proc/<pid>/cmdline` show to other processes and to the admin credential's host file reads. `run` exits 78 without the line, with an empty line, with the admin credential's value, or with `AD4M_CUSTODY_CREDENTIAL`/`_FILE` set, and `main_device_keys`; its calls are `identity.custodyStatus`, `identity.inboxSealed`, `identity.signHolderFact`, a `identity.claimOffer` with `canKeepMaster` and `enc`, a `identity.cosignIncept` listing the custody service's key, a `identity.prepareDevice` with `enc`, and `identity.acceptJoin` / `identity.cancelJoin` (the desktop's first-run claim), `identity.prepareDevice` / `identity.endPrepared` (the code screen), and `runtime.info` (the first run's email check reads the universe's identity services) |
| `inbox.rs` | The device inbox: `Inbox` (the joined messages seen here, by id and times, never a body; one read of the joined inbox at a time; the open pre-join read; the pull's wake-up), `pull_inbox` (`identity.inbox`), `inbox_sealed` (`identity.inboxSealed`), `inbox_ack`, `inbox_put`, `prepare_device` (`identity.prepareDevice`: the device string and the pre-join read; `take_ticket` claims and, once claimed, sends `link-ticket`), `end_prepared` (`identity.endPrepared`: ends a device string's read and cancels its claims here, in its own task `end_claims`; the first answer kept in `Prepared::ended`), `run_pull` / `run_schedule` / `wake` (at start, at unlock and binding, every 15 minutes) |
| `rekey.rs` | `identity.rekey` (`.local_only()`): a new main wallet key, nothing in a log; the table of every place that holds the main agent's DID and how each moves. One re-key at a time, in its own task (a dropped caller does not stop it); owners move from every retired main key, so the next re-key repairs what an earlier one left |
| `unlink.rs` | `identity.unlinkSelf` (`UserLoginOrOperator(agent:UPDATE)`: the operator or a user's own login, no app token): the device key unlinks itself from its identity, signed with its own wallet key (the core's `build::unlink_self`), no master key; then the key is dead here: the main agent re-keys (`rekey::rekey_main`), a managed agent's key is retired (`AgentService::retire_managed_key`) and its grants revoked, and in both cases the retired key's secret is deleted (`AgentService::destroy_retired_key` → `Wallet::destroy_secret`; the public key stays, so what it signed still verifies). Before the publish an intent is stored (`db/identity.rs` `identity_unlinks`) and the key is fenced (`agent/fence.rs`: `sign_for_context` refuses it; only the `unlink` signs through `sign_for_context_unfenced`). The device seed also derives the key's X25519 key, so the deletion destroys that too: anything sealed only to the old `did:key` cannot be opened on this executor afterwards. The deletion also removes the legacy keystore backup (`agent.json.legacy`), which holds the secret otherwise; when that fails the intent stays and the resume tries again. A sure refusal clears both only when the store said so (400, 403, key-taken, or a check before the append; `publish_classified`/`PublishFailure::refused`), the log read afresh shows no `unlink`, and this call made the intent; a refusal on top of an intent an earlier call left, a refusal whose log read fails, and every ambiguous failure (transport, 429, 5xx, a cache error after the append) keep both; a retry, startup (`load_local_identities`) and wallet unlock finish a pending intent (`resume_pending`), and a retry on a key the log shows unlinked or revoked whose secret is still here cleans it up instead of answering `key-dead`. Refused with 409 `no-identity`, `not-listed`, `key-dead` (already ended and cleaned up) or `cannot-retire-key` (a shared wallet). One at a time; the cleanup runs on its own task. `end_sessions_of`: when the cache learns that a key of an agent here was unlinked or revoked in its log (by another device, with the master key), that agent is ended the same way: grants end, the key is retired and its secret deleted (the main agent re-keys); an agent with a pending intent is left to its own cleanup. While the wallet is locked a key cannot be told live from absent, so the end is recorded as an intent and the key fenced, and the unlock's `resume_pending` finishes it (an intent whose key is no longer in the wallet is only cleaned up: grants, retired secret, intent). Reacts to the live `VerdictChange`s and to the keys found at start; on a lag, and after the held logs load, `sweep_dead_keys` checks every local agent against its own trusted log |
| `authors.rs` | `authors_of`: whose key an author's is, for the agent that reads (the MCP tools): `identity`, `bot`, `key_removed`, `same_identity_as_you`. It reads what a link verdict reads (`Resolver::prepare_at`: unknown keys, at most `DISCOVERY_PER_BATCH`; a listed log again once older than `ADMIT_FRESHNESS`; answers queued on one failing read share its failure), and `Yes` holds by the rule that admits a link: `KeyMap::admits` for the reader's log within `ADMIT_FRESHNESS`, and no recorded fork (`Resolver::forked`). So up to 60 s after a revocation a key can still read `Yes`; an older confirmation, an outage or a fork is `Unknown`, never `No` for that. Waits `AUTHORS_WAIT` for the reads at most; they go on in their own task. State now, not at signing: an author states a message's time |
| `person.rs` | the person's profile: `person_record` (the agent record under the `did:scid` and its signed request, by the device key at the trusted head), `IdentityService::publish_person_profile` |
| `claim.rs` | `ClaimService::claim` (any agent of this executor, with its wallet key: `already-linked`, the main agent's first-link rule; `canKeepMaster` as the caller says, which only the custody channel may: `custody::admit` on the RPC path, the channel itself on the ticket path; a repeated claim keeps the offer's row: 409 `cancelled`, 409 `offer-conflict`), `join_status` (the asking agent's claims only; `awaiting-accept`, `cancelled`), `accept_join` (`identity.acceptJoin`), `cancel_join` (`identity.cancelJoin`) |
| `service.rs` | `IdentityService`: status (`revoked` and `unlinked` of the device key), log, resetLog, cosignIncept, publish, openOffer, offers, devices, keyOwner (`identity.keyOwner`: the store's key index for a key, `null` when no log lists it; `agent:READ` like the logs); error mapping |
| `types.rs` | the RPC contracts (ts-rs) mirroring `ad4m_ldk::identity`'s JSON, `IdentityForkEvent`, `AgentWithIdentity`; the key session contracts (`KeyStatement`, `SignedKeyStatement`, `SessionChallenge`, `KeySessionResult`, `SessionInfo`, ...) |

Rows in `db/identity.rs`, reached through `db_backend()` (`service::db`): `operator_record`, `identity_agents` (agent `did:key` → SCID),
`identity_joins` (claims to follow, each with the agent that made it, `agent_did`, empty for the
main agent; written before the store call, so a claim the store
committed whose answer was lost is still followed by `joinStatus`, and a refused one reports
the offer's state. Written once per offer: `add_join` inserts only when the offer has no row
and answers `JoinAdded`, so a repeated claim keeps the first row's identity and decision).

## Invariants

- The configured store's logs arrive through the agent language, so a deployment can swap the
  store behind it. The executor calls the store's HTTP routes itself in two places: the health
  probe (`store_protocol.rs`) and the pass request of the membrane (`membrane.rs`). The relay
  login of `sfu.getConfig` without `sfu_ice_servers` goes to the seed's `relayLogin` service
  (`sfu/turn_grant.rs`: `POST /v1/login` with the membrane of `header_for`; every failure is an
  empty list). A foreign `src` (a host a DID URL names) is read by the executor itself
  over the did:scid host profile (`src_fetch.rs`), where the address policy can be enforced at
  connect time; its events are folded in memory for that one answer and never cached, its head
  is only a paging hint. Nothing else here speaks HTTP.
- **A key statement names the origin it was signed for.** `KeyStatement.audience` is the
  origin the client dialed (`scheme://host[:port]`), signed under `coasys:session` with the
  rest; `agent.signSessionStatement` signs it as given, so the person's app shows and signs
  the server it talks to. `login` and `renew` accept it only when, normalised
  (`normalise_origin`: `ws`/`wss` read as `http`/`https`, host lowercase, default port
  dropped), it is one of `Audiences`: the configured `public_origins` (`--public-origin`),
  else this executor's own loopback origins (`http://127.0.0.1:<port>`,
  `http://localhost:<port>`, `http://[::1]:<port>`) on a loopback-only listener. Without
  `public_origins` a non-loopback audience is refused as `no-public-origin`, a reason that
  names the setting; any other mismatch is `audience`. On a listener the network reaches
  (`Ad4mConfig::listens_on_network`: TLS, or `localhost` off) without `public_origins` no
  origin is accepted at all (`Audiences::None`): a remote caller signs a loopback audience
  just as easily, so `user.sessionChallenge`, `user.loginWithKey` and `user.renewSession`
  refuse `no-audience`. Nothing from the connection (`Host`, `Origin`, the listener) is
  read: the caller controls those. This is what stops a relay: a server the person added
  hands the app this executor's challenge and DID, but the app signs the server's own
  origin, and this executor refuses that. The executor-DID check stays as well. The
  challenge is spent before any of these checks, so a refused statement cannot be retried.
- **A web login answers a code, not a token** (`connect.rs`, `key_login::login` and
  `redeem_code`). A statement with `client: {kind: web, origin}` and `app: {appId,
  capabilities}` is the same key login as a native one, with more checks: the S256
  `codeChallenge` (43 base64url characters, a SHA-256), the `origin` normalised, and a
  well-formed `appId` (kept with the grant as the app's name for itself; nothing checks it
  against a registry). The capabilities and the `appId` are the signed statement's, never the
  call's: `app.capabilities` beside a web statement is refused, a native statement and a renewal
  name no `app`. The sizes of the request (`check_auth_info_bounds`) are checked before the
  signature. No app registry is read. The grant is minted, but its
  token waits in `Codes` (at most `MAX_OPEN_CODES`; `too-many-codes` when full; at most
  `MAX_CODES_PER_IDENTITY` for one identity, whose next login drops its oldest; the next login
  sweeps the expired ones, no timer per code) for 60 s: `user.redeemCode {code, codeVerifier}` gives it once, when
  `S256(verifier)` is the statement's challenge and the request's `Origin` header, if it has
  one, is the statement's origin (a native caller can send any header, so PKCE stays the
  proof). A code that is used wrong, expires or is dropped ends its grant (`EndUnlessAnswered`
  lives in the pending entry); a wrong try spends the code. **A web login never holds the
  operator role**, also on the operator record's identity: it gets the grant of the agent that
  speaks for the identity, within the capabilities it asked for (`not-known` when none does).
  The web grant keeps `auth.app_id` and `auth.app_url` (the origin), both signed. A web statement is signed by a master key (`SessionKey::master`): `may_sign_for` admits a master only for a web statement, so a native statement from it is refused and a master never gets the operator role. A linked browser's sign-in key carries the sign-in mark in the log (`SessionKey::sign_in`): `may_sign_for` and `role_for` treat it like a master, and `KeyState::speaks_for_person` is false for it, so no link or agent record under it counts as the person's. A rotated-away master reads as revoked and ends its grants. A web renewal statement
  must name that origin (`grant`; a native statement never renews a web grant).
  A login for a key the cached log does not list reads the store once more, at most once per
  identity per `UNLISTED_READ_FLOOR` (`Resolver::unlisted_read_due`). `agent.signSessionStatement`
  stays native-only. `tests/js/tests/identity-web-login.test.ts` runs it against a real
  executor: the master seed comes back from the
  holder's 12 words, `@coasys/identity-wasm` signs every web statement (nothing asks the
  executor to sign).
- The cache only extends a log. A different event at a held seq that holds (below) records a
  fork, appends nothing and fires `identity-fork` once per fork, to the sessions of the
  identity's local agents.
- **A store that answers less is behind, not a fork.** A shorter log never truncates a held
  one, and it is no evidence by itself (a store restored from a backup answers one). In
  `KelCache::accept`, a store-signed head below the cached head is compared with the cached
  event *at the head's own seq*:
  - the same hash: the store is behind on the cached branch. `CacheError::Behind`: nothing
    recorded, nobody alerted, the cached log and its accepted head stay (the trusted seq does
    not move back). Read-only callers treat it as a soft miss: `refreshed_or_cached` (`devices`,
    `is_linked`, `identity.log` without `fresh` on an empty cache), `identity.status` and the
    resolver answer from the cache; `identity.log` with `fresh: true` and `identity.unlinkSelf`
    call `KelCache::refresh` and answer its error (`503` here; `409 newer-format` for an event of
    a later format, which `identity.status` shows as `newerFormat: { seq, format }`; a link's
    signer lookup answers pending on every refresh error but `NotFound`). `identity.resolve` lists the store in `coasys:skipped` ("the store
    is behind"), and the next refresh window reads the store again. `KelCache::refresh`
    notes it per log (`store_behind`, in memory): `identity.status` answers
    `storeBehind: { since, seq }` (the first refresh that saw it, the store's head seq or
    `null` for no log) until a refresh succeeds, or `resetLog`.
  - another hash: a signed head names a hash, not an event, so it is no fork either. The
    store's events at or below that seq go through the same import as `ingest`; `fetch`
    re-reads the store's log from seq 0 up to the head's seq once for them (page after page,
    at most `MAX_PAGES` and `MAX_STORE_LOG_BYTES` (32 MiB, one `httpFetch` reply) of events served, copies included:
    `store_events_to`; past it the store is `Unavailable`), since the page from the cached
    head holds none.
    A competing event that holds (`holding_rival`) records the fork, evidence at
    that event's seq (ours vs theirs there). Without one: `CacheError::Conflict`, evidence at
    the head's seq (our hash there vs `head.hash`), nothing recorded, nobody alerted, the
    cache answers (`coasys:skipped` with the conflict).
  - A head at the cached seq with another hash than the cached event is a `Conflict` too.
  - A store that answers no log (`null`) of one it signed a head of (under a key of the current
    `identity.storeKeys`) is `Behind` (`store: None`); without such a head it is `NotFound`
    (a log only a foreign `src` served, or a former store's head, says nothing about the store).
  `identityLog` answering `undefined` is refused (`backend::Undefined::Refused`), never read as
  no log.
- **A different event counts only when it is valid.** `import` compares hashes at a held seq
  and checks no proof there, so before a fork is recorded (or a `src` conflict reported as
  `coasys:fork`) the competing event goes through `cache::holding_rival`: first
  `rival_signer`, one proof check against the master of the log current before its seq (for a
  `rotate`, the key it names): the event must carry exactly that one proof (a later event has
  one signer, and `KelPolicy` refuses any other proof), so a body no master signed alone is
  refused before the prefix is read; then the event steps on the core's `fold` of the held
  prefix below it (`KelChain::appended`), every rule and proof. Every distinct copy with the
  rival's hash is tried, as `import` tries them (a copy with its proofs stripped hashes the
  same); exact repeats are dropped, the prefix folds once and each remaining copy steps on a
  copy of it, so a host serving many copies (repeats, or each with another junk proof) costs
  one fold and no copy of it per junk copy. One that does not hold records nothing and alerts nobody:
  `ingest` refuses it as `CacheError::Fold`, and a foreign `src` serving it is skipped
  (`coasys:skipped`, "does not hold") and not read again for `MISS_TTL`. Without this a store
  or host with no key could raise a persistent fork alert per body it makes up.
- **One fork per signing master**, as the identity store keeps: the cache records the rival's
  signer beside the fork (`identity_fork_signers`), and a further rival by a master with a
  recorded fork adds no row and no alert and is not read or folded again. A leaked retired
  master raises one alert, however many bodies it signs.
- **An event that names a member twice is refused where its text is.** A `Value` keeps only
  the last of the two, so `Event::from_json` cannot see it. A foreign `src` page is read as
  `Vec<Event>` by `Event`'s `Deserialize` (`src_fetch::HostPage`); the events of an
  `identity.publish` or `identity.cosignIncept` frame are read from the frame's text, and a
  frame that repeats `params`, `events` or `event` is refused too
  (`identity_ws::duplicate_member_refusal`, `invalid: DuplicateMember`), after the method's
  guard admits the caller (a caller it refuses gets the access answer); a store's
  page reaches the executor as values through the language runtime, so the agent language's
  `identityLog` refuses it (`invalid`, `DuplicateMember`).
- **A signed head proves authenticity, not freshness.** `verify_head` checks the store's
  signature and never reads `time` (the head's append time, not the read's): a store, or
  anyone replaying its answer, can serve an older signed head, and no signed statement proves
  a read is current. The cache never moves back (a lower head is `Behind` or a `Conflict`), and
  `ADMIT_FRESHNESS` bounds how long a positive verdict goes without a re-read; neither proves
  the store showed its latest head.
- **A fork has one way out: `identity.resetLog { did }`** (`Guard::Operator`). It drops this
  executor's copy of that log (its `coasys:kel` events, its `identity_heads` row, its
  `chain_forks` and `identity_fork_signers` rows, the log in memory, the resolver's confirmed
  keys and failed fetches of it), logs a warning naming the DID and answers `true`; the next
  read refreshes from the configured store and takes the store's branch. Bindings in
  `identity_agents` stay.
- A head from the agent language counts only under `identity.storeKeys`; `ingest` takes the
  configured store's events with no head (a store head no key of `identity.storeKeys` signed).
- **Authorship reads a log only up to its trusted seq.** A log listing a key does not prove its
  holder agreed: an `incept` carries every listed key's signature, an `add` only the master's
  (its claim never enters the log, so only the store checks it; spec section 11). So every read
  that maps a key to a person or decides authority goes through `KelCache::trusted` and takes
  the key as a device key only (`resolver::device_key_id`: a master signs the log, never for
  the person): the seq of the accepted head, while it still verifies under the current
  `identity.storeKeys` and the cached event at that seq has its hash. No such head: no key
  speaks for that person. The state counts at that seq: a key added past it does not speak yet, a revocation past it does not
  count yet. The readers: `key_speaks_for` (so `IdentityService::identity_of`),
  `key_valid_at_anchor` (so `verify_expression`), the `did:key` confirmation in `resolve_key`,
  `record_agent_if_listed` / `bind_agent_if_listed` (binding a local agent to an identity) and `ClaimService::is_linked`
  (`already-linked`). Events past the trusted seq, and every event a foreign `src` served, are
  for resolution display only (`identity.resolve` shows them, `coasys:headTrusted: false`).
  `identity.status`, `identity.log` and `identity.devices` show the cached log as it is.
  Without a store key no `did:scid` author verifies, and `identity.publish` and
  `identity.claimOffer` refuse with `no-store-keys` (naming the cause, `no_store_keys_cause`:
  no store, a store URL configured without its keys, or a seed's store without keys) before
  the store commits anything: a
  log the executor can never accept would still take the agent's key for every identity.
- **The store is the universe's.** A universe is its bootstrap seed (`<data>/mainnet_seed.seed`,
  which `init` writes from the seed compiled in, `seeds/<universe>.json`, or from
  `--bootstrap-seed`); the seed's `identityStore` (`{ url, keys }`,
  `runtime_service::IdentityStoreSeed`, required) names its store. The committed seeds name
  development's `https://store-dev.coasys.app` and staging's `https://store-staging.coasys.app`; a
  staging release seals `seeds/default-universe.txt` to `staging`, and a production release
  seals it to `production` and fills `seeds/production.json` with
  `https://store.coasys.id` before the build (`scripts/universe-seed.cjs`). A build belongs to
  its selected universe: `IdentitySettings::check_for(Universe)` refuses
  `identity.storeUrl`/`storeKeys` in a production build, and `runtime_service::check_seed`
  refuses a seed of the other universe. The store the seed names is the loaded seed's for
  development and staging, the compiled-in production seed's for a production executor
  (`RuntimeService::identity_store`). The
  `identityStore` object ignores fields it does not know, so a newer seed stays readable;
  `url` and `keys` are required. There is no built-in default store in code beyond the
  compiled-in seed (none in the agent language).
  `IdentitySettings::from_config(config, seed_store)` is the one place that picks the store
  and keys, the config winning: URL → `identity.storeUrl`, else the seed's, else none; keys →
  `identity.storeKeys` when set (exactly those, `[]` too), else none when `identity.storeUrl`
  is set (the seed's keys never apply to a configured URL), else the seed's, else none. Each
  value records where it came from (`StoreSource`: `store_url_source`, `store_keys_source`),
  so the start-up checks (`IdentitySettings::check`: `check_store_keys`, `check_store_url`),
  the warning and the `no-store-keys` refusal name `identity.storeUrl`/`identity.storeKeys`
  or the seed's `identityStore`, whichever the operator has to fix.
  `lib.rs` loads the seed (`RuntimeService`) before `identity::init`, and
  `settings_from_config()` reads it for the agent language's settings. Without a key `init`
  logs `missing_store_keys_warning` at start: "this executor has no identity store" without a
  URL (only when no seed is loaded, or the compiled-in seed names none), else the store's URL
  and where its keys were missing (`identity.storeKeys` or the seed's `identityStore.keys`).
  `identity.status.store` (`StoreInfo { url, trusted, protocol, outdated }`, `null` without a store; `protocol` and `outdated` come from `store_protocol.rs`, one `GET /v1/health` probe per store URL, filled by the RPC handler only; a 404 or a decoded answer without `protocol` is `0` (outdated), a probe that fails, or a 200 whose body does not arrive or decode, is no answer and is not called outdated; a late older or missing answer never replaces a current one; typed in
  `ad4m-identity-client` as `IdentityStatus::store`) tells apps which store this executor uses and
  whether it trusts a key for it. Without a store the agent language answers every identity
  call `invalid` (`store-url`), which reaches callers as an error, never a panic.
- Every claim goes through `ClaimService::claim_with_r`, for any agent of this executor:
  `already-linked` while the agent's key is valid in its identity's log at the trusted seq. For
  the main agent it runs the first-link rule itself: `no-operator` without a record,
  `first-link` for another identity. A managed agent's claim runs no such rule and is never held;
  `joinStatus` answers each agent its own claims only, and a second agent claiming an offer is
  409 `offer-conflict`. `acceptJoin` and `cancelJoin` are for the main agent's claims. One
  exception (`FirstLink::FirstRun`): a `--custody-channel` executor (a desktop app, which never
  runs `init --operator`) with no record and no identity for its main agent may claim any
  offer. The claim records nothing and is held: anyone who sees the device string can deliver
  a ticket, so its join row is `accept = awaiting` (`JoinAccept`), `link-ticket` and
  `ClaimOfferResult` say `needsAccept: true`, and `join_status` answers `awaiting-accept`
  (nothing bound, nothing recorded) while it is claimed or spent and not accepted.
  `identity.acceptJoin` (`ClaimService::accept_join`; Operator, `.local_only()`, the custody
  credential too) sets `accepted`, before or after `spent`, and ends the pre-join reads,
  cancelling their other held claims (`end_reads_for_accept`). One claim is accepted at a
  time: 409 `another-accepted` while a join row reads `accepted` and its offer has not ended
  (`offer_ended`; a store that cannot answer ends nothing). An accepted claim the store
  reports ended is cancelled at that check (`accepted_that_may_bind`), so a store cannot
  call it gone now and serve it as `spent` later. Only once accepted does the main agent join
  (`join_status` on `spent`, `bind_agent_if_listed` with `Binding::FirstRun`) and that
  identity get recorded as operator (`OperatorSetBy::FirstRun`). The binding and the record
  are one transaction (`set_agent_identity_and_first_run_operator`, which also requires
  `accepted` and refuses an operator record of another identity, binding included): a process that stops between them leaves neither, and the next `joinStatus`
  writes both. That is why `identity.joinStatus` is a write, not a `.read()`. So a claim that
  never completes (the wrong code scanned, the holder said No, nobody accepted) records
  nothing, and this rule leaves the desktop free to claim again, for the same or another
  identity. Where the holder had confirmed at the store, the claimed key is listed in that
  log, and the store refuses a later claim with it (409 `key-taken`). From then on the rule
  applies as above: a claim for any other identity is `first-link`. Both the ticket path and
  `identity.claimOffer` (a pasted link) go through `claim_with_r` and end in `joinStatus`,
  so both get it. A claim that sets no operator record (`not-needed`) binds on `spent`
  without accept (`Binding::Claim`); a legacy row (`not-needed`) with no operator record is
  held as `awaiting`. `identity.cancelJoin` (`ClaimService::cancel_join`, same guard) cancels
  any claim of the main agent: `accept = cancelled` is final (`set_join_accept` never
  overwrites it), `join_status` answers `cancelled` without asking the store, and the
  binding transaction of `Binding::Claim`/`FirstRun` refuses a cancelled claim, while
  `db.cancel_join` refuses (409 `already-joined`) a claim whose agent is already bound, both
  in one transaction, so a cancel and a bind never both win. The store is not told.
- The decision taken here holds on every path, not only `joinStatus`. A repeated claim of an
  offer (a retry, a second ticket) never rewrites its row (`add_join` inserts only when absent):
  a cancelled claim is refused 409 `cancelled` and an offer already claimed for another
  identity 409 `offer-conflict`, both before the store call; a retry of a held claim still
  answers `needsAccept: true`, one of an accepted claim `false`. `identity.publish` (and its
  409 replay) binds with `Binding::Plain`, but `bind_agent_if_listed` turns the main agent's
  first plain binding into the binding of the claim that listed its key: the add at the key's
  `added` seq names the offer it spent (the store's claim check holds it to the claim), and a
  row of this executor for that offer and identity decides. Cancelled or held: no binding
  (the head is still answered; `joinStatus` binds a held claim once accepted). Accepted:
  `Binding::FirstRun`, so the operator record lands in the same write. Otherwise
  `Binding::Claim`. A key listed by an incept, an add of an offer not claimed here and the
  refresh of a bound agent bind plain as before.
- With an operator record the main key may speak only for the operator's identity:
  `cosignIncept` for the main agent runs `main_incept_check` and refuses (`first-link`) an
  incept of any other identity, and `publish` of an incept by the main agent runs it again
  before the store commits (an incept co-signed before the record existed). Managed users are
  not bound by the record.
- `cosignIncept`, `publish` and `claimOffer` bind the caller's agent for good, and every app holds
  `agent:SIGN` and `agent:UPDATE` by default, so their guard is `Guard::UserOrOperator`: for
  the main agent only the operator (the admin credential; the custody credential reaches them
  through `CUSTODY_METHODS`, acting as the main agent), never an
  app token on the main agent; a user's session (or an app the user approved) for its own
  managed agent. `record`, `recordPut`, `requests`, `postRequest` and
  `deleteRequest` take the same guard: a post, and any of the others without a
  given request, are signed by the agent's device key alone, so they speak for this device to the identity's other devices
  (and read its request box and sealed record). `unlinkSelf` ends the device key for good, so its guard is
  `Guard::UserLoginOrOperator`: the operator, or a user's login on a managed agent
  (`LiveGrant::is_login`: a password login, whose `request_id` is its own id, or a key
  session, whose key binding is not delegated), never an app the user approved, though it
  holds `agent:UPDATE`.
- The store's URL and keys (`IdentitySettings`) reach the agent language only through
  `write_agent_language_settings` (atomic: temp file + rename), as its `storeUrl` and
  `storeKeys` settings, on every start: no store or no keys removes the setting, so an earlier
  run's store never stays in force. The language keeps a `did:scid` log only under a head
  signed by a key of `storeKeys`. An empty store URL, configured or from the seed, stops
  startup (`check_store_url`: the language would read it as unset). When the write fails,
  `LanguageController::install_agent_language` does not load the agent language, so no
  profile or identity call goes to an older store; identity calls answer `unavailable`.
- **A `did:scid` author counts only on the agent language's profile.** An expression's author
  is its signing device's `did:key`; the person is derived from the signer's log, never
  written as author. The one exception is the profile the agent language serves with the
  agent record its store admitted. So `LanguageController::verify_expression_proof` takes a
  `did:scid`-authored expression as valid only when the agent language served it
  (`LanguageController::honours_record`) and it carries a non-null `proof.record`; any other
  (another language, a literal, the language language, or no record) is not valid, whatever
  its signature. The store takes a `did:scid` record only with an anchor, and the agent
  language answers a `did:scid` profile only with its `proof.record`, so no legitimate
  profile lacks one.
- Such a profile verifies only under its `proof.key` (a bare `did:key`) and only when its own
  signature holds under that key, at the record's anchor (`verify_expression`):
  - `proof.record` is `{version, anchor, sig}`, which the agent language adds to a
    `did:scid` profile from its agent record. `sig` must be the key's
    `coasys:agent-record` signature over `{profile, version, anchor}`, `profile` the expression without
    `proof.record` (and without `proof.valid`/`proof.invalid`), as `AgentRecord::signed_value`
    builds it; the anchor must be at or below the trusted seq (not merely the cached head);
    the log must list the key as a device key without the bot mark, valid at the anchor. A profile signed before a revocation
    stays valid after it. A `proof.record` that does not hold (malformed, an unknown member, a
    bad signature, an anchor past the trusted seq, a key not valid there) makes the expression
    invalid. The anchor counts only through the record signature.
  - The record counts only from the agent language: its store refuses a record anchored
    before a revocation of its key, while anyone else can wrap a fresh signature by a revoked
    key in a record naming an earlier anchor.
  - `verify_expression` takes the record: there is no rule for a `did:scid` expression
    without one.

  The expression's own timestamp never counts. When the cached log does not admit the key (no
  log or no store-signed head yet, a trusted seq below the anchor, or a device added since),
  the read refreshes that one log from the configured store (which advances the accepted
  head) and checks again; a store that cannot answer leaves it `valid: false`. That refresh
  too happens at most once per `ADMIT_FRESHNESS` window per log, so a key that does not speak,
  or an author the store lacks, never costs a store call (up to its 15 s timeout) per read.
  The in-memory refresh times are bounded (4096 logs): past the bound the oldest one goes.
- **A positive verdict is fresh for `resolver::ADMIT_FRESHNESS` (60 s).** When the cached log
  admits the key but last refreshed from the configured store longer ago than that (the time is
  kept in memory only, so after a restart every log is stale), the read refreshes it once and
  checks again, so the cached log follows the store within the window. The anchor fixes a
  profile's verdict: a revocation the refresh brings in does not touch a profile anchored
  before it. Offline policy: when that refresh fails (the store unreachable or behind, a
  conflict, a fork) the cached trusted head
  answers. `Resolver::prepare` reads a log whose head the store confirmed once per window; one it
  did not confirm (a failed read, an unreachable store) again after `REFRESH_RETRY` (5 s), so a
  signal waits for no more than that, and a store down is not asked on every batch. Its reads
  use `KelCache::refresh_or_give_up`: a caller queued on a read that fails after it asked (the
  read in flight then included) takes that failure, so callers queued on a slow, failing store
  (link batches, author answers) cost one read, not one each.
- An agent keeps the first identity it joined (`identity_agents`); `agent.status` and
  `agent.get` carry it as `identity` only while the agent speaks for it
  (`IdentityService::identity_of`: `key_speaks_for` at the trusted seq, no store read), so after
  a revocation of its key reaches the trusted seq they answer `identity: null` while
  `identity.status` still shows the binding with `revoked` (or `unlinked`). `did` stays the device `did:key` (and
  `agent.status().didDocument` the device's did:key document; `identity.resolve` serves the
  person's).
- **The main agent's `agent-status-changed` follows its identity.** The status computes
  `identity` on read, so clients that keep the status (the SDK's mirror) need a push when it
  changes. `KelCache` has one change listener (`set_change_listener`), called with the SCID
  where the cache takes state: events appended (`ingest_locked`, `start_log`), an accepted head
  that changed, `reset`. Every refresh, publish, claim and resolver path goes through them. The
  listener (`service::change_listener`) spawns `main_status_after_log_change`: when the main
  agent is bound to that SCID, `publish_main_status` publishes the status if its identity
  differs from the one the last event carried (`main_identity`). The bind publishes through the
  same helper, always.
- **An agent that speaks for a person publishes the person's profile** under the `did:scid`
  (`person.rs`, `identityPutAgent`), on the first binding (`record_agent_if_listed`: a claim
  spent, or `publish` of a log listing the key; main agent or managed user) and on every
  profile publish after the did:key one (`AgentService::publish_profile`). It speaks for the
  person while `identity_agents` binds it and its device key is listed, valid and without the
  bot mark at the trusted seq. The record: the agent's profile with `did` the `did:scid`, as an
  expression authored by the `did:scid` and signed by the device key (`proof.key` the bare
  `did:key`), `anchor` the trusted seq, `version` `person::next_version`: the time in ms, or
  one past the version the store holds (`IdentityBackend::agent_version`, the agent language's
  `expressionGet` of the `did:scid`, `proof.record.version`) when that is not below it, so a
  device whose clock runs ahead never blocks the others; the signed request: the same
  key at the accepted head, for the store that signed that head. A failure is logged, never
  fails the did:key publish, and the next profile publish tries again. The record is signed
  under `coasys:agent-record` (`AGENT_RECORD_DOMAIN`), which the store and the agent language
  check; the store refuses a `version` more than 300 s past its clock.
- **After unlock every profile is published again**: the main agent's, then each managed
  user's with a stored profile (`AgentService::publish_managed_profiles`, from
  `unlock_main_agent`), so profiles an earlier agent language held reach the configured store.
  A failure is logged and the next user is tried; so is a publish that takes longer than
  `MANAGED_PROFILE_PUBLISH_TIMEOUT` (60 s), which is dropped and so frees the publish lock.

## Links: anchor, verdict, person

- **The anchor.** A link that a bound agent signs (`agent::create_signed_link`,
  `identity::anchor_for`) carries `proof.anchor`: the trusted seq of its identity's log, when
  that log lists the agent's key as a device key. Its signature covers
  `coasys:link` `{data, timestamp, anchor}` (`signatures::anchored_signing_bytes`), the
  timestamp as the link carries it. A link without an anchor signs the old bytes. The anchor
  is in the proof on the wire and in the link store (`ad4m://ontology/proofAnchor`).
  Signing is synchronous: the anchor comes from the key map, with no I/O. The logs of local
  identities (rows in `identity_agents`) are loaded at start (`load_local_identities`, before
  the API and perspectives) and on each binding (`KelCache::keep_local`), and are pinned
  (`KeyMap::pin`), so the map's bound never drops them; a link signed after a newer head is
  accepted carries the new anchor.
- **The key map follows the trusted seq only.** `KelCache` puts a log in it from `trusted` and
  from `accept` when a head is accepted (`publish_trusted`), and nowhere else. A store
  `Behind`, a `Conflict` or a fork leaves the accepted head, so the map keeps answering the
  cached trusted log: `lookup_signer` reads the cache after a failed refresh (only
  `Unavailable` answers `Unknown` and trips `BREAKER`). A fork is decided only by the cache's
  and the resolver's `holding_rival`; the key lookups never judge a rival themselves.
  `resetLog` drops the log from the map (`KeyMap::forget`) with the rest of the copy, and the
  store-behind note with it.
- **One check.** `signatures::verify`, `LinkExpression::check` and
  `DecoratedLinkExpression::check` all go to `identity::check_signed`: the signature over the
  bytes the proof names, then `verdict::judge` on what the key map holds. The check does no
  I/O, so it runs the same in the store, in flows and in every recompute.
  `identity::prepare_link_signers` fills the key map first (`persist_link_diff`, the
  re-check). A signal an agent of this executor signs and routes to its own agents
  (`sendSignal`, `sendBroadcast`: the local delivery and the loopback) is judged on the own
  exemption (`PerspectiveExpression::verify_own_signatures`, `check_signed_own`). The signal's
  own signature covers its links in their plain form (`Perspective::plain`: no verdict, person,
  validity or status), which the sender signs (`PerspectiveExpression::signed`) and the
  receiver recomputes (`PerspectiveExpression::signature_holds`) whatever a link language
  kept of the decoration. Any other telepresence signal is judged the same way as a link:
  `handle_telepresence_signal_from_link_language` first checks the signal's own signature with
  no key log (`PerspectiveExpression::signature_holds`): one that fails never joins a queue
  (the queue key is the author the signal names, so a forger would fill the victim's 64 places)
  and is published at once as invalid, on the cached handle or through the perspective lookup.
  Then it verifies on the key map at once, and a signal whose signature holds but is not `valid`
  (`PerspectiveExpression::awaits_signer_logs`) is judged again after
  `identity::prepare_signers` read its signers' logs. That happens in
  `perspectives/signal_queue.rs`: per sender (link language + author DID) one queue and one
  drain task, so signals of a sender with one waiting queue behind it and publish in arrival
  order. Each read runs in a task of its own that nothing aborts, with one read per signer
  in flight for the whole executor (`Resolver::prepare` does not coalesce concurrent reads
  of one key; the queue does): a drain that needs a signer being read waits on that read.
  At most 64 signals wait per sender, 64 senders per link language and 1024 senders at once
  (the newest signal over a limit is dropped). The 3 s limit bounds only the drain's wait:
  past it the signals still waiting publish in order as the key map judges them
  (unverified), and the read goes on, caches the log and notes a failure in the resolver, so
  the next signal of that signer needs no read. The read's `PendingHold` goes to each drain
  that waited for it, which keeps it while it judges its signal.
- **The rules** (`judge`). A bad signature: `invalid`. No anchor and no log that lists the
  key: `valid`, as before key logs. No anchor and a log lists the key: judged as anchored at
  the seq that added the key. With an anchor: no log lists the key, `invalid`; nothing known
  or the anchor past the trusted seq, `cantCheck`; a master key, `invalid`; the key added
  after the anchor, revoked at or before it, or unlinked at or before it, `invalid`. A key revoked after the anchor: `valid` only when the
  link is known to have entered before the `revoke`, else `flagged`. The only order a store
  knows is its own history (`check_entered`): a link it already counted (stored `valid`)
  before the revocation was accepted. Otherwise the link is `flagged`, and stays so until
  the space's order (identity slice 3.B) says which came first; a reader that synced
  after the revocation shows an earlier link of the key `flagged` where an early reader
  counted it. No attestation stands in for that order.
  **`since`**: a `revoke` may name a `since` (ms). A link of the revoked key that this
  executor first received at or after it is `flagged`, even when stored `valid` before. The
  time is the executor's own, never the link's timestamp or anchor. The link store keeps it
  as a receipt of the signed statement, not on the link: one receipt per proof key and
  signature (a hash of both, length-prefixed), `ad4m://ontology/receivedAt` on a
  `receipt:<hash>` node in the named graph `ad4m://receipts`, which no link read, SPARQL
  query, snapshot or export touches. It is written only for a proof whose signature holds,
  only when none exists (set once, never changed), and nothing removes it: a removal and a
  re-add (a local diff or a peer's, which removes before it adds), a re-check, a rewrite and
  `clear` keep it. A forged proof of the same fields gets none, so it cannot lend its time to
  the real signature that arrives later. The judge reads the receipt of the link's stored
  proof. A link first received before `since` keeps the rule above; a link stored before
  receipts has none and is judged by that rule too. A revoke with a `since` fires the same `VerdictChange` as any revoke, and the
  re-check re-judges the key's stored links, `valid` ones included.
  **`unlink`**: a link of an unlinked key anchored below the unlink's seq is judged as for
  an active key; anchored at or after it, `invalid` (`unlinked`). An unlink fires the same
  `VerdictChange` as a revoke (`KeyVerdict::Unlinked`), and the link re-check follows. Known limit: a surviving unlinked key's holder can still sign a link with
  an old anchor, and it counts until the person revokes (with a `since`). So the client's
  self-unlink destroys the local key.
- **Admission needs a confirmed head** (`check_signed_with`, `KeyMap::admits`). A new link
  counts (`valid`) only when the store confirmed the signer's trusted head (`accept`,
  `KeyMap::note_confirmed`) less than `ADMIT_FRESHNESS` ago, whatever its anchor: an older
  head may miss a revocation of the key. Otherwise the link is `cantCheck`, and `prepare`
  re-reads the log (once per window, or every `REFRESH_RETRY` while the head stays
  unconfirmed); with the store unreachable it stays
  `cantCheck` and the 60 s re-check tries again. Exempt: a link this executor signs during
  the call that writes it (`addLink`, `addLinks`, `linkMutations`, `updateLink`, `commitBatch`
  and the paths through them — `check_signed_own`, the store's `own` write), so local links
  count offline, and a link already counted. Every write of a link that arrives already
  signed is judged as a peer's is — `addLinkExpression`, `import_perspective`, the
  rusqlite migration, a link language's diff, a re-check — whichever
  key signed it: the same key, copied and revoked, may have signed it elsewhere. The bulk
  import (`runtime.importData`) reads its file's signers before the load, under no lock
  (`import_file_signers`: each `(did:key, anchor)` whose signature holds;
  `Resolver::read_import_signers`: `prepare` in batches of `DISCOVERY_PER_BATCH`, so every
  signer is asked about — one key index call per unknown signer, not per link), and judges
  with `check_signed_import` by those answers (`ImportSigners`). A load outlasts
  `ADMIT_FRESHNESS`, so a head confirmed since the reading began admits a key until the last
  link, and a "no log" answer holds as long: the exposure after a revocation is the length
  of that import, unless the revocation reaches the key map meanwhile, and a link counted
  in that window stays counted as below (`flagged` by the re-check only if the `revoke`
  names a `since` at or before its receipt). `ImportSigners`
  holds the file's signing keys (`KeyMap::hold`) for the load, so a file with more signers
  than `KEY_MAP_BOUND` keeps every log and "no log" answer it read: until the import ends
  the map takes up to `KEY_MAP_BOUND` of each plus one per signer of the file. An unanchored link
  from a signer with no answer (key index down) is `cantCheck`, not `valid`, and the 60 s
  re-check (`Recheck::CantCheck`) reads the log and judges it. A restart confirms nothing
  until each log is read again. `ADMIT_FRESHNESS` is
  the exposure after a revocation: for up to 60 s after the store holds a `revoke`, this
  executor may still count new links by the revoked key. A link admitted in that window
  stays counted (stored `valid`, so the re-check keeps it): without the store's append
  order the executor cannot tell it from one signed before. A new link after the read
  that shows the revocation is `flagged`.
- **Unknown is not "no log".** A failed key-index call answers `Unavailable` and is never
  kept; the index is not asked again for 30 s (`BREAKER`). An unanchored link by an unknown
  key stays `valid` with no person; an anchored one is `cantCheck`. One `prepare` asks the
  index about at most `DISCOVERY_PER_BATCH` (64) signers the key map does not know; the
  others stay unknown for that batch and are found by a later batch or the re-check. A key
  asked about and unanswered is `pending` (`KeyMap::note_pending`): its unanchored link is
  `cantCheck`. The bound (`KEY_MAP_BOUND`) never drops a fresh mark: a full set drops marks
  older than `PENDING_TTL`, and if still full, every key with no fresh answer counts as
  pending for `PENDING_TTL` (`pending_full_until`). Those marks serve later checks only. The
  batch that asked keeps its own record: `prepare` returns a `PendingHold` (`KeyMap::hold`,
  refcounted, outside the bound) naming every signer it prepared, and each caller keeps it
  until the batch's links are judged. A held key with no answer at judgment is pending
  whatever the marks did meanwhile (a prune past `PENDING_TTL`, a lapsed full window), since
  nothing bounds how long a prepare's serial refreshes take. A log that lists a held key
  also stays in the map past `KEY_MAP_BOUND`.
- **The person** is derived, never on the wire: the `did:scid` of the signer's log (a bot
  key: its owner), only for a `valid` link, with `byBot` when the log marks the key as a bot's.
  The link store keeps both beside the verdict (`ad4m://ontology/person`,
  `ad4m://ontology/byBot`, `ad4m://ontology/linkVerdict`) for SPARQL; `proofValid` is `true`
  exactly for `valid`. `proofValid` and `byBot` are `xsd:boolean` terms. A found person stays for good; "no log" holds for 15 minutes.
  In a flow's authority checks a bot never acts as its owner: a bot-signed link counts
  under the bot's own `did:key` only (`perspectives::flow_instance::atom::flow_person`), so
  `person` there is display, not authority. The engine reads proposal and role links as
  `model_query` `__links` rows (`model_query::links::decorated_link`, from `attach_links` and
  `containment`), so a read of stored links that keeps `person` must keep `byBot` too.
- **The re-check** (`run_recheck`, started by `init`): on each `VerdictChange` the links of
  that key; every 60 s the `cantCheck` links. A
  `flagged` link is not swept: it waits for 3.B's space order. Each is judged again and
  rewritten when
  the verdict or person changed (`PerspectiveInstance::recheck_links`), except that neither
  a re-check nor a write of the same proof ever replaces a stored `valid` with `cantCheck`
  (`verdict::replaces`): the stored `valid` is the order the executor knows, and a log that
  is out of the key map for a while (before `load_held`, an eviction, `identity.resetLog`)
  must not cost it. `invalid` and `flagged` need no such guard: they are judged again from
  the log alone once it is back. A re-check of a key's or a log's links first waits for
  `persist_lock` once: a write that judged by the map as it was before the change (a long
  bulk import) commits under that lock, and a page read before the commit would miss its
  links for good. Before judging, a re-check reads back from the cache the
  log each stored person names when the map does not hold it (`identity::read_logs_of`, no
  store or index call). A log the cache cannot read then leaves the re-check incomplete:
  its links keep their stored verdict for now, and the scope answers failure, so
  `run_recheck` runs it again on the next tick (`failed` signers, `logged_failed`).
- **The change journal** (`identity_key_marks` in `ad4m_db.sqlite`, written by
  `publish_trusted`): one row per key a newly accepted head changed, with its log's scid. It survives a receiver lag, a restart and a key-map
  eviction — the three ways the key map alone forgets a change. When the change receiver
  lags (a start-up load past the bound overflows `CHANGES_CAPACITY` while it evicts logs),
  `lag_scopes` re-checks the keys the map lists, the keys journaled since the last sweep
  (`marked_since`, their logs read back into the map first so the links are judged with
  them) and then every link stored with a person (`Recheck::Logged`), so a lost change of a
  log already evicted is still made up for — including a link stored `valid` with no person
  whose log only arrived inside the lost window. `reset`
  drops a log's rows with the rest of its copy. The journal stays small: a mark is one row
  per `(key, scid)` (a repeated mark, such as a revoked key reported again when its evicted log
  is read back, is `ON CONFLICT DO NOTHING`), and `run_recheck` retires rows a lag sweep passed
  (`retire_marks`, `marks_swept`). With no lag, marks stay until the next sweep. Reads page by
  reifier IRI (`RECHECK_BATCH` rows): a key's links are read to the last page; the
  `cantCheck` pass reads one page per tick from `recheck_cursor` and wraps at the end, so
  links that stay unresolvable do not hide the ones after them. Rewritten links go through
  `update_prolog_engines` like a remote diff: Prolog, notifications and live queries and
  model subscriptions hear the new verdicts.
- **Rollout.** The anchor is in the link's proof on the wire. A neighbourhood whose link
  language predates it (the old p-diff-sync DNA) drops `proof.anchor`, so an anchored link
  arrives with a signature over bytes the receiver cannot rebuild and is `invalid`. Moving a
  neighbourhood whose members bind identities to this release is a migration (published
  again on a link language from the new DNA, its links copied), not a mixed-version
  rollout. See `bootstrap-languages/p-diff-sync/README.md`, "Link proofs".
- **Reads.** Logic reads (model queries, flows, SHACL, SDNA facts) count only links with
  `proofValid` `true`; so does the shape registry (`shape_registry`, behind `shapes`,
  `class_names`, `class_keys`, and the diff `register_shapes` makes), as `load_shape` does, so
  a class a peer sent with links that do not count is no class and a counting copy is written
  over it. Caller queries can opt into the unadmitted graph with `includeUnverified` via `with_unadmitted`, retaining each link’s
  `verdict` (the perspective export does). Removal does not check the verdict.

## DID resolution (`identity.resolve`)

Spec: `docs-src/identity/did-scid-coasys-1.md`, sections 8 (Resolution), 9 (DID document),
10 (Where `src` goes). Guard `Cap(agent:READ)` like `identity.log`: logs are public.

- **Input.** `did:scid:coasys:1:<scid>[?src=…&versionId=…][#<keyId>]`, values and fragment
  percent-decoded, or a bare device `did:key:z6Mk…`. `versionTime` is `invalidDidUrl` (the log
  holds no time); a parameter given twice, a bad `%` escape, a path, a non-decimal `versionId`
  are `invalidDidUrl`; a malformed DID is `invalidDid`; another method is `methodNotSupported`;
  an `accept` other than `application/did+ld+json` is `representationNotSupported`.
- **Answer.** Always a result, never an RPC error: `{didDocument, didDocumentMetadata,
  didResolutionMetadata, verificationMethod?}` (`types::DidResolutionResult`). `didDocument`
  is the core's JSON-LD (`did_document(chain, versionId, alsoKnownAs)`, `alsoKnownAs` =
  `[<did>?src=<identity.storeUrl host[:port][/path]>]` when a store is configured). A fragment
  dereferences one method: `didDocument` null, `verificationMethod` the method with an absolute
  `id` (`<did>#d1`). Errors: `didResolutionMetadata.error` (DID Core code) and `coasys:message`.
  Metadata: `coasys:source` (the host that answered, or `cache`), `coasys:headTrusted` (the
  answered log's head is the one `KelCache::trusted` gives: the accepted head, verifying under
  the current `identity.storeKeys`), `coasys:fork` (the first recorded fork, else a conflict
  between this answer's `src` and the cache whose competing event holds), `coasys:skipped`
  (sources not used, with why).
- **Sources.** The cache answers unless `fresh`, or it lacks the log or the asked
  `versionId`. Then: the URL's `src`, then the configured store. A `src` naming the configured
  store (same host, port, path; scheme ignored) is the configured store. The configured store
  goes through `KelCache::refresh` (its head counts; a head no key of `identity.storeKeys`
  signed: `fetch_store_unsigned`, events via `ingest`; a log past `MAX_PAGES` pages there is
  unavailable, as on the signed path, so a prefix never answers as the store's log). A foreign
  `src` goes through
  `fetch_foreign` and `SrcFetch` (`GET https://<src>/v1/logs/<scid>?from=<n>`, from the cached
  head, at most `MAX_PAGES` pages and `MAX_SRC_LOG_BYTES` (1 MiB) in all; head only a paging
  hint, read as `{events, head: {seq}}` since a foreign host's head need not be signed). Its
  events are folded in memory on the cached log for this answer only: nothing of a foreign
  `src` is cached, so `identity.resolve` from any `agent:READ` session cannot fill the shared
  cache. The configured store is read on in any case (into the cache), so a `src` serving a
  prefix cannot hide an event the store holds (a revocation): the answer is the `src`'s events
  on the cache's log, `coasys:source` the `src`. When the two differ at a seq both hold, the
  cache's log answers with the conflict as `coasys:fork` when the `src`'s event holds on the
  prefix (`Resolver::verified_conflict`, `holding_rival`), and no fork is recorded; when it does
  not, the `src` is skipped with why, no `coasys:fork` is set, and the (host, SCID) is skipped
  for `MISS_TTL` whether the conflict showed while fetching or while merging. The cache
  only extends; a fork with the configured store is recorded and the held log answers. A
  failed foreign fetch is remembered per (host, SCID) for 5 minutes (`MISS_TTL`), `fresh` or
  not.
- **`did:key`.** The store's key index (`IdentityBackend::key_owner`, the language's
  `identityKeyOwner`, `GET /v1/keys/{multikey}`) is a hint: the named log (cache, then store;
  re-read once from the store when the cached log does not list the key up to its trusted seq)
  must list the key as a device key added at or below the trusted seq. Answer: the person's
  document at the head with `coasys:keyId` and `coasys:keyValid` (`key_valid_at` at the
  trusted seq; a revoked or unlinked key resolves `false`). Unknown key: `notFound`. A log that does not list it:
  `notFound` with `coasys:keyIndexMismatch: true` and a warning in the log. A log that lists it
  only past its trusted seq (or has no store-signed head, e.g. only a foreign `src` served it):
  `notFound`, no mismatch flag. A confirmed key → SCID sits in a bounded in-memory map.
- **`src` and SSRF.** A `src` comes from untrusted input and executors run on servers. Public
  means `resolver::is_public`: no loopback, RFC 1918, fc00::/7, link-local, CGNAT 100.64/10,
  multicast, unspecified, 0/8, 240/4, 192.0.0/24, and IPv4-mapped/compatible/NAT64
  (`64:ff9b::/96`)/6to4 forms of those; no local-use NAT64 `64:ff9b:1::/48` at all. Up front, without a connection (`coasys:skipped` says why): HTTPS only (another
  scheme is skipped), no user info, query or fragment; an IP literal must be public and a
  `localhost` name is refused (`src_fetch::refuse_private_host`).
- **The transport enforces the address policy.** `SrcFetch`'s reqwest client resolves names
  only through `PublicOnly` (`ClientBuilder::dns_resolver`): the lookup made for the
  connection itself, filtered to public addresses; with none left the lookup fails and no
  connection is made. So a name that answers a public address once and a private one later
  (DNS rebinding) never reaches the private one. An IP literal skips the resolver, so
  `SrcFetch::page` checks it again before the request. Redirects are not followed
  (`redirect::Policy::none()`: a 3xx is a failed fetch), no proxy is used (a proxy would
  resolve the name itself), `https_only`, a 5 s connect and 15 s request timeout, and the body
  is read in chunks and refused past `MAX_LOG_PAGE_BYTES`. `identity.allowPrivateSrc`
  (`--identity-allow-private-src`, `AD4M_IDENTITY_ALLOW_PRIVATE_SRC`; off by default, warns at
  start) drops the public filter and the up-front IP check for tests and local development;
  redirects stay unfollowed.

## The device inbox (`inbox.rs`, spec section 17)

- A message is sealed to the device's `enc` key in the log. On a server that is the X25519
  form of its wallet key: only `WalletBackend::open_sealed` opens it (the secret and its X25519
  form stay in that call), and every opened payload (`Opened`) wipes its secret on drop (a
  `MasterSecret` wipes itself; `Opened` zeroes an offer's `s`). On a desktop (the custody channel) it is the custody service's own X25519
  key, which the executor never holds: it opens no joined message there. A pre-join message
  is always sealed to the wallet's key (the device string's `enc`); a master key found there
  is opened, wiped and dropped. A locked wallet opens nothing and deletes nothing. The custody
  enc key passed to `identity.claimOffer`, `identity.prepareDevice` or a custody
  `identity.cosignIncept` must not be the wallet's own X25519 key (400 `wrong-enc`,
  `claim::check_custody_enc`). A desktop linked before its log listed the custody key cannot
  open what was sealed to its old key: revoke it and link it again (the executor never falls
  back to opening it).
- **The joined inbox** of the main agent is read at start, at each `inbox::wake` (the wallet
  unlocked: `agent.generate`/`agent.unlock`; the main agent bound to an identity) and every
  15 minutes (`run_pull`), and by `identity.inbox`; one read at a time (`Inbox::pulling`). A
  read walks the store's pages (`IdentityBackend::inbox_list(.., after)`, each page a request
  signed fresh, `after` the last `seq` seen) until a page is empty, at most
  `INBOX_PAGES_PER_ROUND` pages; the next read starts from `after` 0 again.
  **With the custody channel** each message is listed by id and times, left in the store
  unopened, and announced (`inbox-message {id}`, audience `Audience::LocalOperator`) once per
  run of the executor (`Inbox::seen` is in memory); the
  pull deletes nothing (only the custody service, which can open it, judges it). **Without it** (a server, a
  host, the host Coasys runs) the executor keeps no master key, and a master key is the only body a
  joined inbox carries, so each message is deleted at the pull unopened, with an error in the
  log, and nothing is listed or announced.
- **`identity.inboxSealed`** (custody channel, `custody::admit`, `.read()`) answers the joined
  messages as the store holds them, oldest first: `SealedInboxMessage {id, sealed, scid, keyId,
  storedAt, expires}`, the address the seal's `info` names. It opens, checks and deletes
  nothing; the custody service opens each with its own key, runs `check_payload` and
  acknowledges it with `identity.inboxAck`, which with the custody channel on also passes
  `custody::admit` (only the custody service, which stored the key, says it may go; the admin
  credential gets 403 `no-custody-channel`). A test (`a_custody_executor_never_opens_a_joined_message`)
  pins that no executor path asks the wallet to open a joined message with the channel on.
- **`identity.prepareDevice`** makes the main key's device string (`sign`, `enc`, a fresh
  `r`, `exp` 5 minutes ahead, `identity.storeUrl`) and reads `Pre(a)` with pre-join reads
  (`sign_pre_auth` by the device key, naming a key of `identity.storeKeys`: the first, and the
  next one after each read the store refuses with 403 `store`, as while its key rotates) until `exp`,
  at most one round a second; a round walks the pages from `after` 0 (each read signed fresh;
  only the first waits) and takes the tickets of each page. A round ends at an empty page or
  after `INBOX_PAGES_PER_ROUND` pages, so a page of kept tickets hides no usable one behind it
  and the next round tries the kept ones again. The read ends at `exp`, at a claim that needs no
  accept, at `identity.endPrepared`, at `identity.acceptJoin`, or at a new call. `r` is the
  secret shared with the holder that scanned the QR code: a ticket opens only with it (one that
  does not is dropped), the claim's match code covers it, and it never goes to the store.
  **Held claims** (a first run) do not end the read, so a ticket from someone else who saw the
  string does not stop the person's own. At most `MAX_HELD_TICKETS` claims of a read are held
  at once; at that many, a round takes no further ticket and leaves it in the inbox. Before it
  stops there it drops the claims that no longer wait (`drop_ended_claims`): cancelled or
  accepted here, or an offer the store answers `expired`, `cancelled`, `superseded`,
  `contested` or not found (`spent` stays held: it waits for the accept). A store that cannot
  answer frees nothing. `identity.acceptJoin` (`end_reads_for_accept`) cancels every read's
  token, waits for its `turn`, and cancels each other claim of the reads that still waits for
  an accept, in a task of its own. Accepts take turns (`accept_turn`, held through that task),
  so a second claim of a read finds itself `cancelled`. A cancel that fails does not stop the
  pass; the call answers the error, and the same accept again finishes it. The claim left
  uncancelled cannot be accepted beside the winner: the rule is read from the join rows
  (`another-accepted`), so it holds after a restart. `claim_with_r` (the first-link
  rule) claims a ticket that passes `check_payload` (its signed offer checked against the
  identity's log, refreshed from the store). With `{enc}` (the custody service's own X25519
  key; the custody credential only, `custody::admit`, 403 otherwise; 400 for a key that is no
  X25519 multikey) the claim says `canKeepMaster` and carries that key as its `enc`; without,
  the wallet's key and no `canKeepMaster`. `identity.claimOffer` takes the same pair:
  `canKeepMaster` without `enc` is 400 `no-custody-enc`, `enc` without `canKeepMaster` 400,
  either from another caller 403. `identity.cosignIncept` co-signs an incept listing another
  X25519 key than the wallet's only for the custody credential (the custody service's key);
  any other caller gets 400 `wrong-enc`. A claim sends `link-ticket {device, did, offerId, matchCode, needsAccept}` (`device`: the
  device string whose inbox held the ticket, so a `link-code` command acts only on its own) to the operator on this
  machine, a refused one sends nothing; the message is deleted either way, except when the claim
  failed with 429 or a 5xx (the store is down or rate-limits): that ticket waits for the next
  round, like one whose log cannot be read now; a store that is behind (`Behind`, `Conflict`)
  is no such case: the cached log at its trusted seq checks the ticket. A master key in a pre-join inbox is dropped
  with an error in the log.
- **`identity.endPrepared {device}`** (Operator, `.local_only()`, a custody call) ends one
  device string: Cancel on the code screen, before or after a `link-ticket`. It cancels the
  read's token, then takes the read's `turn` (held while one round takes its tickets), so a
  round under way finishes first and the next takes nothing. Then every offer the read tried
  to claim (noted in `Prepared::offers` before `claim_with_r` writes the row) gets
  `db.cancel_join`, the rule of `identity.cancelJoin`: final, and never both a cancel and a
  bind. Answers `{state: "ended", cancelled}` (those offers; none when no ticket came), or
  `{state: "already-joined", offerId, did}` when one bound already. `ended` is local, as
  `cancelJoin` is: no claim of the string binds this executor, but the store is not told and
  may still accept the holder's confirmation (the key can be listed in the log; this
  executor never binds to it through those claims). The wait for the turn and the cancels
  run in a task of their own (`end_claims`), so a call dropped while it waits
  (`request.cancel`, the session's end) still cancels every claim the read makes. The first
  answer is kept (`Prepared::ended`) and every later call gives it, so a later join through
  another string never turns an `ended` into `already-joined`; `db.cancel_join` also answers
  a cancelled claim `Cancelled` before it looks at the agent's binding. The executor keeps
  each device string in memory (`Inbox::prepared`) until an hour past its `exp`
  (`PREPARED_KEPT_S`; every access to the list drops the older ones), and at most 16: a
  17th string drops the oldest, even within its hour. An unknown or dropped one (or one from
  before a restart) is 404 `not-found`. Why it exists: on an executor with an operator record a claim binds once the
  holder confirms, with no `acceptJoin`, so a Cancel that only stopped waiting left the code
  usable until it expired.
- The record and the request box pass a request the caller signed with the identity's master
  key (the custody service, a restoring app), or sign one with the agent's device key at its
  `DevicePosition`; `identity.postRequest` always signs with the device key (the store refuses
  a master key's post). The executor never decrypts the record, so `identity.devices` has no
  names: the app joins the opened record's entries by key id. The record key is wrapped to
  the `enc` key the log lists for the device. The desktop's custody service opens its entry
  with its own X25519 key when the log lists that key (`WithEncKey` in the client). Where the
  log lists this executor's own `enc` key, **`identity.unwrapRecordKey`** (operator, local only)
  opens the record key of the main agent's entry in the wallet (`WalletBackend::unwrap_record_key`,
  the secret stays in that call) and answers it (`RecordKey`, wiped on drop); the app decrypts
  the record with it (`record::decrypt_record`, which verifies the envelope against the log
  first). The custody credential reaches it (`CUSTODY_METHODS`): the custody service reads and
  writes the record. For the same reason the device key signs a record envelope here: an
  **`identity.recordPut`** whose envelope has an empty `sig` must name the agent's device key
  as `signer` (400 `signer` otherwise), and `DevicePosition::sign_envelope` signs it in the
  wallet (`coasys:private-record`) before the put; a signed envelope (a master-signed write)
  passes unchanged. The answer (`RecordStored`) is the store's `{version, receipt}` with the
  stored envelope's `sig`, so the writer can check the receipt for what the store holds.
- **`identity.signHolderFact`** `{masterIndex?, vault?, n}` (custody channel, `custody::admit`) signs the
  main agent's holder fact in the wallet (`coasys:holder-fact`): which master key this device
  keeps and in which vault (both or neither, else 400), or none, and the fact's counter `n`. The caller picks `n`, above
  every fact of this device it has seen; the executor keeps no counter and signs it as given.
  The executor holds no master key: a fact that names one counts only once the app adds that
  master's `masterSig` (`HolderFact::prove`).
  Only the custody service keeps that key, and the fact
  decides where the next one is sent and what counts as a copy, so every other caller (the
  admin credential, an operator without a credential, a user) gets 403. The scid and the key
  id come from the agent's `DevicePosition`, never from the caller, so a device speaks about
  itself only; 409 `no-identity` without a position. The custody service puts the fact in this
  device's entry of the private record.

## Do not

- Do not read the words here, or open a master key: the executor holds device keys only. A
  desktop's master key is sealed to the custody service's key and reaches the custody service
  still sealed (`identity.inboxSealed`); a server deletes its joined messages unopened.
- Do not trust a store's hash or head: `import`/`fold` and `verify_head` decide.
- Do not pass a `src` to the backend (the agent language reads only its store), and do not
  read a foreign host with another client than `SrcFetch`.

## Evidence selection

Caller queries inherit `includeUnverifiedByDefault` (initially false) unless
`includeUnverified` explicitly overrides it (`PerspectiveInstance::admitting`).
A subscription stores the caller's choice, not the resolved one, so it follows
a change of the setting. Change the setting through
`PerspectiveInstance::set_include_unverified_by_default`, which runs the
subscriptions again. Keep the admitted and all-evidence
datasets separate. Use `processing_view()` for interpretation
and processor inputs: shared only, following the perspective setting, never
a caller override. Keep provenance checks, flows and governance admitted-only.
