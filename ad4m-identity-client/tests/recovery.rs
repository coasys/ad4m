//! The recovery flows (`guardians`, `approve`, `recover`, `cancel`) through `ViaExecutor<ViaStore>`
//! against a real `identity-store` router in process, with a test clock the test moves to cross
//! the delays (the store's `sweep` is the call the 60 s timer makes). Every person here is a
//! phone with its own device key; guardians are separate identities.
#![cfg(not(target_arch = "wasm32"))]

use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Arc;

use ad4m_identity_client::executor::PendingChange;
use ad4m_identity_client::flows::approve::approve;
use ad4m_identity_client::flows::cancel::cancel;
use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::flows::guardians::{accept_share, GuardiansDraft, GuardiansFlow};
use ad4m_identity_client::flows::recover::{
    ask_of, recover, recover_record, RecoveryAsk, ShareKey,
};
use ad4m_identity_client::flows::rotate::rotate;
use ad4m_identity_client::flows::FlowCtx;
use ad4m_identity_client::record::{self, Change, Reader};
use ad4m_identity_client::store::{
    HttpClient, HttpError, HttpRequest, HttpResponse, StoreEndpoint, ViaStore,
};
use ad4m_identity_client::{ClientError, Clock, MemoryVault, OsRandom, SoftEncKey, ViaExecutor};
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::guardian_shares::{SealedShare, ShareError};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster};
use ad4m_identity_core::recovery::{approval_statement, sign_approval};
use ad4m_identity_core::vrc::{sign_terms, Vrc, VrcTerms};
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{
    fold_with, policy_hash, ChainLookup, Event, GuardianHead, GuardianPolicy, KelChain, Op,
};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::{router, Settings, Store, StoreKey};
use tower::ServiceExt;

const STORE_URL: &str = "http://store.test";
const STORE_SECRET: [u8; 32] = [7; 32];
const T0: u64 = 1_800_000_000;
const CHANGE_DELAY_S: u64 = 120;
const POLICY_DELAY_S: u64 = 600;

/// The one clock of the store and every phone: the test moves it.
#[derive(Clone)]
struct Shared(Arc<AtomicU64>);

impl Clock for Shared {
    fn now(&self) -> u64 {
        self.0.load(Ordering::SeqCst)
    }
}

struct RouterHttp {
    router: Router,
}

#[async_trait(?Send)]
impl HttpClient for RouterHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let mut builder = Request::builder()
            .method(request.method.as_str())
            .uri(request.url.as_str());
        for (name, value) in request.headers {
            builder = builder.header(name, value);
        }
        let response = self
            .router
            .clone()
            .oneshot(builder.body(Body::from(request.body)).unwrap())
            .await
            .map_err(|e| HttpError(e.to_string()))?;
        let status = response.status().as_u16();
        let headers = response
            .headers()
            .iter()
            .map(|(k, v)| (k.to_string(), v.to_str().unwrap_or_default().to_string()))
            .collect();
        let body = response
            .into_body()
            .collect()
            .await
            .map_err(|e| HttpError(e.to_string()))?
            .to_bytes()
            .to_vec();
        Ok(HttpResponse {
            status,
            headers,
            body,
        })
    }
}

struct World {
    router: Router,
    store: Arc<Store>,
    clock: Shared,
    _dir: tempfile::TempDir,
}

impl World {
    fn new() -> World {
        let dir = tempfile::tempdir().unwrap();
        let db = Db::open(dir.path().join("store.sqlite")).unwrap();
        let clock = Shared(Arc::new(AtomicU64::new(T0)));
        let read = clock.clone();
        let store = Store::new(
            db,
            StoreKey::from_secret(STORE_SECRET),
            Arc::new(move || read.now()),
            Settings {
                pow_bits: 8,
                identity_burst: 100,
                change_delay_s: CHANGE_DELAY_S,
                min_recover_delay_s: 60,
                max_recover_delay_s: 3600,
                ..Settings::default()
            },
        );
        World {
            router: router(store.clone()),
            store,
            clock,
            _dir: dir,
        }
    }

    /// Moves the test clock on and runs the sweep the store's timer runs.
    fn advance_and_sweep(&self, seconds: u64) {
        self.clock.0.fetch_add(seconds, Ordering::SeqCst);
        self.store.sweep().unwrap();
    }

    /// The raw events of a log as the store serves them.
    async fn events(&self, did: &str) -> Vec<Event> {
        let scid = did.rsplit(':').next().unwrap();
        let reply = self
            .router
            .clone()
            .oneshot(
                Request::builder()
                    .uri(format!("/v1/logs/{scid}?from=0"))
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        let bytes = reply.into_body().collect().await.unwrap().to_bytes();
        let page: serde_json::Value = serde_json::from_slice(&bytes).unwrap();
        page["events"]
            .as_array()
            .unwrap()
            .iter()
            .map(|e| Event::from_json(e).unwrap())
            .collect()
    }
}

fn store_keys() -> Vec<String> {
    let did = StoreKey::from_secret(STORE_SECRET).did();
    vec![did.strip_prefix("did:key:").unwrap().to_string()]
}

/// A person: a phone with its own device key, and the identity it created.
struct Person {
    executor: ViaExecutor<ViaStore>,
    vault: MemoryVault,
    did: String,
    entropy: u8,
    /// The seed of the device key (key id `d1`).
    seed: u8,
}

fn words_of(entropy: u8) -> Words {
    words::from_entropy(&[entropy; 16])
}

fn this_phone() -> DeviceEntry {
    DeviceEntry {
        name: "My phone".to_string(),
        kind: DeviceKind::PhoneApp,
        place: None,
        address: None,
        runs_executor: false,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

fn phone(world: &World, seed: u8) -> ViaExecutor<ViaStore> {
    let key = SigningKey::from_bytes(&[seed; 32]);
    let enc = SoftEncKey::from_ed25519(&key);
    ViaExecutor::new(ViaStore::new(
        Box::new(RouterHttp {
            router: world.router.clone(),
        }),
        Box::new(key),
        Box::new(enc),
        Box::new(world.clock.clone()),
        Box::new(OsRandom),
        StoreEndpoint {
            url: STORE_URL.to_string(),
            keys: store_keys(),
        },
        None,
    ))
}

async fn person(world: &World, seed: u8, entropy: u8) -> Person {
    let executor = phone(world, seed);
    let vault = MemoryVault::new();
    let (mut flow, screen) = CreateFlow::from_words(words_of(entropy));
    let CreateScreen::ShowWords(shown) = screen else {
        panic!("expected the words");
    };
    let list = shown.expose().clone();
    let CreateScreen::ConfirmWords { positions } = flow.words_written(&OsRandom).unwrap() else {
        panic!("expected the confirm screen");
    };
    flow.confirm([&list[positions[0] - 1], &list[positions[1] - 1]])
        .unwrap();
    let did = flow
        .finish(&executor, &vault, this_phone(), &world.clock, &OsRandom)
        .await
        .unwrap()
        .did;
    Person {
        executor,
        vault,
        did,
        entropy,
        seed,
    }
}

/// The relationship credential of `a` and `b`, issued at `issued_ms`: both device keys sign at
/// the heads their logs hold, and both people keep it in their private record, as the
/// `vouch` flow leaves it.
async fn befriend(world: &World, a: &Person, b: &Person, issued_ms: u64) -> Vrc {
    let (lo, hi) = if a.did < b.did { (a, b) } else { (b, a) };
    let head_of = |events: Vec<Event>| ad4m_identity_core::fold(&events).unwrap().head().hash;
    let terms = VrcTerms {
        a: lo.did.clone(),
        b: hi.did.clone(),
        context: "friends".to_string(),
        issued_ms,
        nonce: bs58::encode([lo.seed ^ hi.seed; 16]).into_string(),
        key_a: "d1".to_string(),
        key_b: "d1".to_string(),
        kel_a: head_of(world.events(&lo.did).await),
        kel_b: head_of(world.events(&hi.did).await),
    };
    let key_of = |p: &Person| SigningKey::from_bytes(&[p.seed; 32]);
    let vrc = Vrc::from_parts(
        &terms,
        sign_terms(&terms, &key_of(lo)).unwrap(),
        sign_terms(&terms, &key_of(hi)).unwrap(),
    )
    .unwrap();
    for person in [a, b] {
        record::write(
            &person.executor,
            &person.vault,
            &person.did,
            &[Change::Credential(vrc.clone())],
            &OsRandom,
        )
        .await
        .unwrap();
    }
    vrc
}

fn ctx<'a>(world: &'a World, who: &'a Person) -> FlowCtx<'a, ViaStore> {
    FlowCtx {
        executor: &who.executor,
        vault: &who.vault,
        clock: &world.clock,
        random: &OsRandom,
    }
}

/// A guardian takes the share that was sealed to one of its devices.
async fn hand_over(guardian: &FlowCtx<'_, ViaStore>, owner: &str, sealed: &[SealedShare]) {
    let mut last = None;
    for share in sealed {
        match accept_share(guardian, owner, share).await {
            Ok(()) => return,
            Err(e) => last = Some(e),
        }
    }
    panic!("no sealed share opens for the guardian: {last:?}");
}

/// An owner with `guardians` guardians, their `guard` landed in the log.
struct Family {
    world: World,
    owner: Person,
    guardians: Vec<Person>,
    policy: GuardianPolicy,
}

async fn family(guardians: usize, threshold: u32) -> Family {
    let world = World::new();
    let owner = person(&world, 1, 10).await;
    let mut people = Vec::new();
    for n in 0..guardians {
        people.push(person(&world, 20 + n as u8, 30 + n as u8).await);
    }
    // Each guardian holds a credential with the owner from before the guard.
    for guardian in &people {
        befriend(&world, &owner, guardian, T0 * 1000).await;
    }
    let dids: Vec<String> = people.iter().map(|g| g.did.clone()).collect();
    let owner_ctx = ctx(&world, &owner);
    let draft = GuardiansFlow::start(
        &owner_ctx,
        &owner.did,
        &words_of(owner.entropy),
        &dids,
        threshold,
        POLICY_DELAY_S,
    )
    .await
    .unwrap();
    let policy = draft.policy.clone();
    let waiting = GuardiansFlow::finish(&owner_ctx, &owner.did, &words_of(owner.entropy), &draft)
        .await
        .unwrap();
    // The owner hands each guardian its sealed share; the guardian keeps it in its record.
    for guardian in &people {
        let sealed = &draft.shares[&guardian.did];
        hand_over(&ctx(&world, guardian), &owner.did, sealed).await;
    }
    assert_eq!(waiting.kind, "guard");
    assert_eq!(waiting.state, "pending");
    world.advance_and_sweep(CHANGE_DELAY_S + 1);
    assert!(world
        .events(&owner.did)
        .await
        .iter()
        .any(|e| matches!(e.op, Op::Guard { .. })));
    Family {
        world,
        owner,
        guardians: people,
        policy,
    }
}

/// A family whose last guardian has no credential with the owner when the guard is made: the
/// owner writes the `guard` by hand (the flow refuses such a guardian), and the credential of
/// that guardian is made after the `guard` landed.
async fn family_with_late_guardian() -> Family {
    let world = World::new();
    let owner = person(&world, 1, 10).await;
    let mut people = Vec::new();
    for n in 0..3u8 {
        people.push(person(&world, 20 + n, 30 + n).await);
    }
    for guardian in &people[..2] {
        befriend(&world, &owner, guardian, T0 * 1000).await;
    }
    let mut dids: Vec<String> = people.iter().map(|g| g.did.clone()).collect();
    dids.sort();
    let policy = GuardianPolicy {
        guardians: dids,
        threshold: 2,
        delay_s: POLICY_DELAY_S,
        salt: bs58::encode([5u8; 16]).into_string(),
    };
    let chain = ad4m_identity_core::fold(&world.events(&owner.did).await).unwrap();
    let master = words::master_key(&words::seed(&words_of(owner.entropy)), 0).unwrap();
    let commitment = ad4m_identity_core::build::guard_commitment(&policy).unwrap();
    let event = ad4m_identity_core::build::guard(&chain, &master, &commitment).unwrap();
    // No guardian holds a share here: these tests check the credentials and the nonces, not the
    // record.
    let guardians_key =
        ad4m_identity_core::x25519_multikey_of(&ad4m_identity_core::X25519Secret::from([9u8; 32]));
    GuardiansFlow::finish(
        &ctx(&world, &owner),
        &owner.did,
        &words_of(owner.entropy),
        &GuardiansDraft {
            policy: policy.clone(),
            event,
            guardians_key,
            shares: Default::default(),
        },
    )
    .await
    .unwrap();
    world.advance_and_sweep(CHANGE_DELAY_S + 1);
    // Made now, the credential of the last guardian is as old as the store's clock says: new.
    befriend(&world, &owner, &people[2], world.clock.now() * 1000).await;
    Family {
        world,
        owner,
        guardians: people,
        policy,
    }
}

/// One ask for each of the first `count` guardians (each with its own nonce) for the recovery to
/// the master of `new_words`, the approvals they answer with, and the nonces the owner issued.
async fn approvals_of(
    family: &Family,
    guardians: &[usize],
    new_words: &Words,
) -> (Vec<ad4m_identity_core::Approval>, Vec<String>) {
    let mut out = Vec::new();
    let mut issued = Vec::new();
    let key = ShareKey::new(&OsRandom);
    for &index in guardians {
        let ask = ask_of(
            &ctx(&family.world, &family.owner),
            &family.owner.did,
            new_words,
            &key,
        )
        .await
        .unwrap();
        issued.push(ask.nonce.clone());
        let guardian = &family.guardians[index];
        out.push(
            approve(&ctx(&family.world, guardian), &guardian.did, &ask)
                .await
                .unwrap()
                .approval,
        );
    }
    (out, issued)
}

/// The approvals of the first `count` guardians, as [`approvals_of`].
async fn approvals(
    family: &Family,
    count: usize,
    new_words: &Words,
) -> (Vec<ad4m_identity_core::Approval>, Vec<String>) {
    let first: Vec<usize> = (0..count).collect();
    approvals_of(family, &first, new_words).await
}

/// The owner's recovered log, folded with its guardians' logs.
async fn recovered_chain(family: &Family) -> KelChain {
    let mut logs = std::collections::BTreeMap::new();
    for guardian in &family.guardians {
        let events = family.world.events(&guardian.did).await;
        logs.insert(
            guardian.did.clone(),
            ad4m_identity_core::fold(&events).unwrap(),
        );
    }
    let events = family.world.events(&family.owner.did).await;
    fold_with(&events, &ChainLookup::over(&logs)).unwrap()
}

#[tokio::test]
async fn the_policy_stays_hidden_until_a_recovery_reveals_it() {
    let family = family(3, 2).await;
    let events = family.world.events(&family.owner.did).await;
    let text = serde_json::to_string(&events).unwrap();
    // The log holds the hash of the policy and nothing of the policy.
    let guard = events
        .iter()
        .find_map(|e| match &e.op {
            Op::Guard { recovery } => Some(recovery.clone()),
            _ => None,
        })
        .expect("the guard landed");
    assert_eq!(guard, policy_hash(&family.policy).unwrap());
    for guardian in &family.guardians {
        assert!(!text.contains(&guardian.did), "a guardian is in the log");
    }
    assert!(!text.contains(&family.policy.salt));

    // The record keeps it, for the owner to reveal.
    let kept = GuardiansFlow::policy_of(&ctx(&family.world, &family.owner), &family.owner.did)
        .await
        .unwrap();
    assert_eq!(kept.as_ref(), Some(&family.policy));

    // The recovery reveals it.
    let new_words = words_of(99);
    let (approved, issued) = approvals(&family, 2, &new_words).await;
    let waiting = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .unwrap();
    assert_eq!(waiting.kind, "recover");
    family.world.advance_and_sweep(POLICY_DELAY_S + 1);
    let chain = recovered_chain(&family).await;
    let events = family.world.events(&family.owner.did).await;
    let revealed = events
        .iter()
        .find_map(|e| match &e.op {
            Op::Recover { policy, .. } => Some(policy.clone()),
            _ => None,
        })
        .expect("the recover landed");
    assert_eq!(revealed, family.policy);
    assert_eq!(chain.head().seq, events.last().unwrap().seq);
}

#[tokio::test]
async fn a_guardian_without_a_listed_key_is_refused() {
    let family = family(3, 2).await;
    let new_words = words_of(98);
    let (mut approved, mut issued) = approvals(&family, 1, &new_words).await;

    // The second approval is signed by a key that the guardian's log does not list.
    let ask: RecoveryAsk = ask_of(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &new_words,
        &ShareKey::new(&OsRandom),
    )
    .await
    .unwrap();
    let guardian = &family.guardians[1];
    let owner_events = family.world.events(&family.owner.did).await;
    let owner_chain = ad4m_identity_core::fold(&owner_events).unwrap();
    let guardian_events = family.world.events(&guardian.did).await;
    let head = guardian_events.last().unwrap();
    let head = GuardianHead {
        seq: head.seq,
        hash: ad4m_identity_core::event_hash(head).unwrap(),
    };
    let vrc = befriend(&family.world, &family.owner, guardian, T0 * 1000 + 1).await;
    let statement = approval_statement(
        &owner_chain,
        &guardian.did,
        &head,
        &ask.new_master,
        &ask.next,
        &ask.nonce,
        &vrc,
    );
    let stranger = SigningKey::from_bytes(&[200; 32]);
    issued.push(ask.nonce.clone());
    approved.push(sign_approval(&statement, "d9", vrc, &stranger as &dyn Signer).unwrap());

    let refused = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .expect_err("an approval by an unlisted key is refused");
    assert!(matches!(refused, ClientError::Rpc(_)), "{refused:?}");

    // Nothing waits, and the log has no recover.
    family.world.advance_and_sweep(POLICY_DELAY_S + 1);
    let events = family.world.events(&family.owner.did).await;
    assert!(events.iter().all(|e| !matches!(e.op, Op::Recover { .. })));
}

#[tokio::test]
async fn the_master_cancels_a_pending_recovery() {
    let family = family(3, 2).await;
    let before = family.world.events(&family.owner.did).await.len();
    let new_words = words_of(97);
    let (approved, issued) = approvals(&family, 2, &new_words).await;
    let waiting: PendingChange = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .unwrap();

    let cancelled = cancel(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &words_of(family.owner.entropy),
        &waiting.id,
    )
    .await
    .unwrap();
    assert_eq!(cancelled.state, "cancelled");

    // Past the delay the store appends nothing, and the log is as it was.
    family.world.advance_and_sweep(POLICY_DELAY_S + 1);
    assert_eq!(family.world.events(&family.owner.did).await.len(), before);
}

#[tokio::test]
async fn the_owner_recovers_after_the_delay() {
    let family = family(3, 2).await;
    let new_words = words_of(96);
    let (approved, issued) = approvals(&family, 2, &new_words).await;
    recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .unwrap();

    // Before the delay the store appends nothing.
    family.world.advance_and_sweep(POLICY_DELAY_S / 2);
    assert!(family
        .world
        .events(&family.owner.did)
        .await
        .iter()
        .all(|e| !matches!(e.op, Op::Recover { .. })));

    // After it the same DID has the new master key and no device key stands.
    family.world.advance_and_sweep(POLICY_DELAY_S);
    let chain = recovered_chain(&family).await;
    let state = chain.state();
    assert_eq!(state.did, family.owner.did);
    let master = state.current_master().unwrap();
    let seed = words::seed(&new_words);
    let expected = Signer::key(&words::master_key(&seed, 1).unwrap());
    assert_eq!(master.sign, expected);
    assert!(state
        .keys
        .values()
        .all(|k| k.revoked.is_some() || k.unlinked.is_some()));
}

#[tokio::test]
async fn a_guardian_without_a_credential_cannot_be_named() {
    let world = World::new();
    let owner = person(&world, 1, 10).await;
    let friend = person(&world, 20, 30).await;
    let stranger = person(&world, 21, 31).await;
    befriend(&world, &owner, &friend, T0 * 1000).await;
    let dids = vec![friend.did.clone(), stranger.did.clone()];
    let refused = GuardiansFlow::start(
        &ctx(&world, &owner),
        &owner.did,
        &words_of(owner.entropy),
        &dids,
        2,
        POLICY_DELAY_S,
    )
    .await
    .expect_err("a guardian with no credential is refused");
    assert!(
        matches!(&refused, ClientError::Protocol(why) if why.contains(&stranger.did)),
        "{refused:?}"
    );
}

/// A recovery that landed, as the new device of the owner sees it: the shares the guardians gave
/// with their approvals, sealed to the share key this device made for the recovery.
struct Landed {
    executor: ViaExecutor<ViaStore>,
    vault: MemoryVault,
    key: ShareKey,
    shares: Vec<SealedShare>,
    new_words: Words,
}

impl Landed {
    fn ctx<'a>(&'a self, world: &'a World) -> FlowCtx<'a, ViaStore> {
        FlowCtx {
            executor: &self.executor,
            vault: &self.vault,
            clock: &world.clock,
            random: &OsRandom,
        }
    }
}

/// The first `count` guardians approve a recovery and give their shares, sealed to a share key
/// the new device made. Then the owner's master key moves on, as a recovery moves it: a rotation
/// of the same words stands in for the `recover` here, because the store client of a phone cannot
/// fold a log that holds a `recover` (an executor can; `identity-recovery.test.ts` lands the
/// real one). A new device (`phone(77)`) holds nothing of the owner yet.
async fn landed(family: &Family, count: usize) -> Landed {
    let key = ShareKey::new(&OsRandom);
    let mut shares = Vec::new();
    for guardian in family.guardians.iter().take(count) {
        let ask = ask_of(
            &ctx(&family.world, &family.owner),
            &family.owner.did,
            &words_of(95),
            &key,
        )
        .await
        .unwrap();
        let given = approve(&ctx(&family.world, guardian), &guardian.did, &ask)
            .await
            .unwrap();
        shares.extend(given.share);
    }
    let new_words = words_of(family.owner.entropy);
    rotate(
        &family.owner.executor,
        &family.owner.vault,
        &family.owner.did,
        &new_words,
        &[],
        &family.world.clock,
        &OsRandom,
    )
    .await
    .unwrap();
    Landed {
        executor: phone(&family.world, 77),
        vault: MemoryVault::new(),
        key,
        shares,
        new_words,
    }
}

/// The record of the owner as the new words open it, through the recovery key.
async fn opened_by_new_words(family: &Family, landed: &Landed) -> record::Opened {
    let seed = words::seed(&landed.new_words);
    let secret = words::recovery_secret(&seed);
    let master = ad4m_identity_client::vault::KeySigner::new(
        &words::master_key(&seed, 1).unwrap().to_bytes(),
        1,
    );
    let mut chain = recovered_chain(family).await;
    record::read_as(
        &landed.executor,
        &landed.vault,
        &family.owner.did,
        &mut chain,
        &Reader::Recovery {
            secret: &secret,
            master: &master,
            clock: &family.world.clock,
        },
        &OsRandom,
    )
    .await
    .unwrap()
    .expect("the owner's record is stored")
}

/// A name in the owner's record that only its readers can see.
const TABLET: &str = "Kitchen tablet";

async fn name_the_device(family: &Family) {
    let key_id = family
        .owner
        .executor
        .status()
        .await
        .unwrap()
        .key_id
        .unwrap();
    record::write(
        &family.owner.executor,
        &family.owner.vault,
        &family.owner.did,
        &[record::Change::Rename {
            key_id,
            name: TABLET.to_string(),
        }],
        &OsRandom,
    )
    .await
    .unwrap();
}

#[tokio::test]
async fn the_setup_splits_the_guardians_key_into_a_share_for_each_guardian() {
    let family = family(5, 3).await;
    // Each guardian keeps its share in its own record, made for the log's policy.
    let commitment = policy_hash(&family.policy).unwrap();
    for guardian in &family.guardians {
        let kept = record::read(&guardian.executor, &guardian.vault, &guardian.did)
            .await
            .unwrap()
            .unwrap()
            .record;
        assert_eq!(kept.guardian_shares.len(), 1);
        let held = &kept.guardian_shares[0];
        assert_eq!(held.for_did, family.owner.did);
        assert_eq!(held.policy_hash, commitment);
        assert_eq!(held.threshold, 3);
    }
    // The owner's record names the guardians key, and the owner's device still opens it.
    let owner = record::read(
        &family.owner.executor,
        &family.owner.vault,
        &family.owner.did,
    )
    .await
    .unwrap()
    .unwrap();
    assert!(owner.guardians.is_some(), "the guardians key counts");
}

#[tokio::test]
async fn three_of_five_guardians_restore_the_whole_record() {
    let family = family(5, 3).await;
    name_the_device(&family).await;
    let landed = landed(&family, 3).await;
    assert_eq!(landed.shares.len(), 3);

    // Two shares cannot rebuild the key.
    let too_few = recover_record(
        &landed.ctx(&family.world),
        &family.owner.did,
        &landed.new_words,
        &landed.key,
        &landed.shares[..2],
        &family.policy,
    )
    .await
    .expect_err("two shares are under the threshold");
    assert!(
        matches!(
            too_few,
            ClientError::Share(ShareError::TooFew { have: 2, need: 3 })
        ),
        "{too_few:?}"
    );

    // Three do; the new words then read what the owner wrote before the loss.
    recover_record(
        &landed.ctx(&family.world),
        &family.owner.did,
        &landed.new_words,
        &landed.key,
        &landed.shares,
        &family.policy,
    )
    .await
    .unwrap();
    let opened = opened_by_new_words(&family, &landed).await;
    let names: Vec<&str> = opened
        .record
        .devices
        .values()
        .map(|d| d.name.as_str())
        .collect();
    assert!(names.contains(&TABLET), "{names:?}");
    // The recover revealed the policy, so the old guardians key is gone from the record.
    assert!(opened.guardians_key.is_none());
    assert!(
        opened.recovery.is_some(),
        "the new words' recovery key counts"
    );
}

#[tokio::test]
async fn a_share_for_another_policy_is_refused() {
    let family = family(5, 3).await;
    let landed = landed(&family, 3).await;
    let other = GuardianPolicy {
        salt: "another-salt".to_string(),
        ..family.policy.clone()
    };
    let refused = recover_record(
        &landed.ctx(&family.world),
        &family.owner.did,
        &landed.new_words,
        &landed.key,
        &landed.shares,
        &other,
    )
    .await
    .expect_err("the shares were made for another policy");
    assert!(
        matches!(refused, ClientError::Share(ShareError::WrongPolicy)),
        "{refused:?}"
    );
}

#[tokio::test]
async fn an_approval_carries_the_guardians_credential_the_nonce_and_the_share() {
    let family = family(3, 2).await;
    let key = ShareKey::new(&OsRandom);
    let ask = ask_of(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &words_of(95),
        &key,
    )
    .await
    .unwrap();
    // A fresh nonce for each ask; the share key is the one of the recovery.
    let again = ask_of(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &words_of(95),
        &key,
    )
    .await
    .unwrap();
    assert_ne!(ask.nonce, again.nonce);
    assert_eq!(ask.share_key, again.share_key);
    assert_eq!(&ask.share_key, key.public());

    let guardian = &family.guardians[0];
    let approved = approve(&ctx(&family.world, guardian), &guardian.did, &ask)
        .await
        .unwrap();
    let approval = approved.approval;
    assert_eq!(approval.nonce, ask.nonce);
    let vrc = approval
        .vrc
        .as_ref()
        .expect("the approval carries a credential");
    assert_eq!(
        vrc.partner_of(&guardian.did),
        Some(family.owner.did.as_str())
    );
    assert!(
        approved.share.is_some(),
        "the guardian holds a share for the policy in force"
    );
}

#[tokio::test]
async fn shares_sealed_to_another_share_key_do_not_open() {
    let family = family(5, 3).await;
    let landed = landed(&family, 3).await;
    let stranger = ShareKey::new(&OsRandom);
    let refused = recover_record(
        &landed.ctx(&family.world),
        &family.owner.did,
        &landed.new_words,
        &stranger,
        &landed.shares,
        &family.policy,
    )
    .await
    .expect_err("the shares are not sealed to this key");
    assert!(
        matches!(refused, ClientError::Share(ShareError::Open)),
        "{refused:?}"
    );
}

#[tokio::test]
async fn a_guardian_that_lost_its_credential_does_not_approve() {
    let family = family(3, 2).await;
    let ask = ask_of(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &words_of(94),
        &ShareKey::new(&OsRandom),
    )
    .await
    .unwrap();
    // A guardian with a fresh record that holds no credential.
    let other = person(&family.world, 60, 61).await;
    let refused = approve(&ctx(&family.world, &other), &other.did, &ask)
        .await
        .expect_err("no credential with the owner");
    assert!(matches!(refused, ClientError::Protocol(_)), "{refused:?}");
}

#[tokio::test]
async fn a_nonce_the_owner_did_not_issue_is_refused_before_it_is_sent() {
    let family = family(3, 2).await;
    let new_words = words_of(93);
    let (approved, mut issued) = approvals(&family, 2, &new_words).await;
    issued.pop();
    let refused = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .expect_err("an approval with a nonce nobody issued");
    assert!(matches!(refused, ClientError::Protocol(_)), "{refused:?}");
    family.world.advance_and_sweep(POLICY_DELAY_S + 1);
    let events = family.world.events(&family.owner.did).await;
    assert!(events.iter().all(|e| !matches!(e.op, Op::Recover { .. })));
}

#[tokio::test]
async fn a_guardian_credential_younger_than_the_change_delay_is_refused_until_it_ages() {
    let family = family_with_late_guardian().await;
    let new_words = words_of(92);
    // The late guardian's credential is brand new: the store refuses the recover.
    let (approved, issued) = approvals_of(&family, &[0, 2], &new_words).await;
    let refused = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .expect_err("a credential younger than the change delay");
    assert!(matches!(refused, ClientError::Rpc(_)), "{refused:?}");

    // One second short of the delay: still refused. At the delay it counts.
    family.world.advance_and_sweep(CHANGE_DELAY_S - 1);
    let (approved, issued) = approvals_of(&family, &[0, 2], &new_words).await;
    let short = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await;
    assert!(matches!(short, Err(ClientError::Rpc(_))), "{short:?}");
    family.world.advance_and_sweep(1);
    let (approved, issued) = approvals_of(&family, &[0, 2], &new_words).await;
    let waiting = recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .unwrap();
    assert_eq!(waiting.kind, "recover");
}

#[tokio::test]
async fn two_guardians_who_hold_old_credentials_recover_without_the_third() {
    // The late guardian is left out: the two with old credentials are enough.
    let family = family_with_late_guardian().await;
    let new_words = words_of(91);
    let (approved, issued) = approvals_of(&family, &[0, 1], &new_words).await;
    recover(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &issued,
        approved,
        &family.policy,
        &new_words,
    )
    .await
    .unwrap();
}

#[tokio::test]
async fn a_guardian_gives_no_share_for_a_policy_the_log_no_longer_commits_to() {
    let family = family(3, 2).await;
    let key = ShareKey::new(&OsRandom);
    let ask = ask_of(
        &ctx(&family.world, &family.owner),
        &family.owner.did,
        &words_of(92),
        &key,
    )
    .await
    .unwrap();
    let guardian = &family.guardians[0];
    let given = approve(&ctx(&family.world, guardian), &guardian.did, &ask)
        .await
        .unwrap();
    assert!(given.share.is_some(), "the share of the policy in force");

    // The owner sets a new policy; the guardians have not taken its shares yet.
    let owner_ctx = ctx(&family.world, &family.owner);
    let dids: Vec<String> = family.guardians.iter().map(|g| g.did.clone()).collect();
    let words = words_of(family.owner.entropy);
    let draft = GuardiansFlow::start(
        &owner_ctx,
        &family.owner.did,
        &words,
        &dids,
        2,
        POLICY_DELAY_S,
    )
    .await
    .unwrap();
    GuardiansFlow::finish(&owner_ctx, &family.owner.did, &words, &draft)
        .await
        .unwrap();
    family.world.advance_and_sweep(CHANGE_DELAY_S + 1);

    let ask = ask_of(&owner_ctx, &family.owner.did, &words_of(92), &key)
        .await
        .unwrap();
    let given = approve(&ctx(&family.world, guardian), &guardian.did, &ask)
        .await
        .unwrap();
    assert!(
        given.share.is_none(),
        "a share of an older policy is not given"
    );
}
