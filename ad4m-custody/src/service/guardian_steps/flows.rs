//! The guardian steps against a real identity store in process (`identity_store::router`), with a
//! clock the test moves to cross the store's delays, as `ad4m-identity-client`'s recovery tests
//! do. Each person is a phone with its own device key and a custody vault of its own.

use std::sync::atomic::{AtomicU64, Ordering};

use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::store::{
    HttpClient, HttpError, HttpRequest, HttpResponse, StoreEndpoint, ViaStore,
};
use ad4m_identity_client::{OsRandom, SoftEncKey};
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster};
use ad4m_identity_core::vrc::{sign_terms, Vrc, VrcTerms};
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{Event, Op};
use async_trait::async_trait;
use axum::body::Body;
use axum::http::Request as HttpReq;
use axum::Router;
use ed25519_dalek::SigningKey;
use http_body_util::BodyExt;
use identity_store::db::Db;
use identity_store::{router, Settings, Store, StoreKey};
use tower::ServiceExt;

use super::*;
use crate::store::{MemoryStore, StoreKind};
use crate::PendingIncepts;

const STORE_SECRET: [u8; 32] = [7; 32];
const T0: u64 = 1_800_000_000;
const CHANGE_DELAY_S: u64 = 120;
const POLICY_DELAY_S: u64 = 600;
const TERMS: StoreTerms = StoreTerms {
    change_delay_s: CHANGE_DELAY_S,
    min_recover_delay_s: 60,
    max_recover_delay_s: 3600,
};
const NO_NAME: StepInput = StepInput::Confirm {
    name: None,
    keep_master: false,
    this_name: None,
};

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
        let mut builder = HttpReq::builder()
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
                min_recover_delay_s: TERMS.min_recover_delay_s,
                max_recover_delay_s: TERMS.max_recover_delay_s,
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

    async fn events(&self, did: &str) -> Vec<Event> {
        let scid = did.rsplit(':').next().unwrap();
        let reply = self
            .router
            .clone()
            .oneshot(
                HttpReq::builder()
                    .uri(format!("/v1/logs/{scid}?from=0"))
                    .body(Body::empty())
                    .unwrap(),
            )
            .await
            .unwrap();
        let bytes = reply.into_body().collect().await.unwrap().to_bytes();
        let page: Value = serde_json::from_slice(&bytes).unwrap();
        page["events"]
            .as_array()
            .unwrap()
            .iter()
            .map(|e| Event::from_json(e).unwrap())
            .collect()
    }

    /// A phone: the executor of a device key.
    fn phone(&self, seed: u8) -> ViaExecutor<ViaStore> {
        let key = SigningKey::from_bytes(&[seed; 32]);
        let enc = SoftEncKey::from_ed25519(&key);
        let did = StoreKey::from_secret(STORE_SECRET).did();
        ViaExecutor::new(ViaStore::new(
            Box::new(RouterHttp {
                router: self.router.clone(),
            }),
            Box::new(key),
            Box::new(enc),
            Box::new(self.clock.clone()),
            Box::new(OsRandom),
            StoreEndpoint {
                url: "http://store.test".to_string(),
                keys: vec![did.strip_prefix("did:key:").unwrap().to_string()],
            },
            None,
        ))
    }
}

fn device_vault() -> Arc<DesktopVault> {
    Arc::new(DesktopVault::new(
        Box::new(MemoryStore::as_kind(StoreKind::Keychain)),
        PendingIncepts::memory(),
    ))
}

fn words_of(entropy: u8) -> Words {
    words::from_entropy(&[entropy; 16])
}

struct Someone {
    executor: ViaExecutor<ViaStore>,
    vault: Arc<DesktopVault>,
    did: String,
    seed: u8,
    entropy: u8,
}

async fn someone(world: &World, seed: u8, entropy: u8) -> Someone {
    let executor = world.phone(seed);
    let vault = device_vault();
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
    let entry = DeviceEntry {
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
    };
    let did = flow
        .finish(
            &executor,
            &vault.unlocking(None),
            entry,
            &world.clock,
            &OsRandom,
        )
        .await
        .unwrap()
        .did;
    Someone {
        executor,
        vault,
        did,
        seed,
        entropy,
    }
}

/// The credential of `a` and `b`, issued at `issued_ms`, kept in both records.
async fn befriend(world: &World, a: &Someone, b: &Someone, issued_ms: u64) {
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
    let key_of = |p: &Someone| SigningKey::from_bytes(&[p.seed; 32]);
    let vrc = Vrc::from_parts(
        &terms,
        sign_terms(&terms, &key_of(lo)).unwrap(),
        sign_terms(&terms, &key_of(hi)).unwrap(),
    )
    .unwrap();
    for person in [a, b] {
        record::write(
            &person.executor,
            &person.vault.unlocking(None),
            &person.did,
            &[Change::Credential(vrc.clone())],
            &OsRandom,
        )
        .await
        .unwrap();
    }
}

struct Window {
    tx: mpsc::UnboundedSender<Request>,
}

impl Window {
    async fn step(&self, input: StepInput) -> Screen {
        let (tx, rx) = oneshot::channel();
        self.tx.send(Request::Step(input, tx)).unwrap();
        rx.await.unwrap().unwrap()
    }

    async fn words(&self, entropy: u8) -> Screen {
        self.step(StepInput::TwelveWords {
            words: words_of(entropy).phrase().to_string().into(),
        })
        .await
    }
}

type First = oneshot::Receiver<Result<Screen, CustodyError>>;

fn opened() -> (ExecutorAddress, Rx, Reply, Window, First) {
    let (tx, rx) = mpsc::unbounded_channel();
    let (first_tx, first_rx) = oneshot::channel();
    let address = ExecutorAddress {
        url: "http://127.0.0.1:9".into(),
        credential: Arc::from("x"),
    };
    (address, rx, Some(first_tx), Window { tx }, first_rx)
}

/// A guardian approves the ask in `code` through its own step, and answers its approval code.
async fn guardian_approves(world: &World, guardian: &Someone, code: &str) -> String {
    let (address, mut rx, mut reply, window, first) = opened();
    let ((), code) = tokio::join!(
        approve_recovery_on(
            &guardian.executor,
            &guardian.vault,
            &world.clock,
            &address,
            &mut rx,
            &mut reply
        ),
        async {
            let Screen::EnterAsk { error: None } = first.await.unwrap().unwrap() else {
                panic!("expected the ask screen");
            };
            let shown = window.step(StepInput::Ask { code: code.into() }).await;
            let Screen::ApproveRecovery { context, .. } = shown else {
                panic!("{shown:?}");
            };
            assert_eq!(context, "friends");
            let Screen::RecoveryApproved { code, .. } = window.step(NO_NAME).await else {
                panic!("expected approved");
            };
            code
        }
    );
    code
}

/// The owner chooses `guardians` with `threshold`, and the `guard` is queued: the screen after
/// the words.
async fn choose(world: &World, owner: &Someone, guardians: &[&Someone], threshold: u32) -> Screen {
    let (address, mut rx, mut reply, window, first) = opened();
    let dids: Vec<String> = guardians.iter().map(|g| g.did.clone()).collect();
    let ((), screen) = tokio::join!(
        choose_guardians_on(
            &owner.executor,
            &owner.vault,
            &world.clock,
            &address,
            &mut rx,
            &mut reply,
            TERMS
        ),
        async {
            let Screen::ChooseGuardians { .. } = first.await.unwrap().unwrap() else {
                panic!("expected the guardians screen");
            };
            let shown = window
                .step(StepInput::Guardians {
                    guardians: dids,
                    threshold,
                    delay_s: Some(POLICY_DELAY_S),
                })
                .await;
            assert!(
                matches!(
                    shown,
                    Screen::EnterWords {
                        purpose: "guard",
                        ..
                    }
                ),
                "{shown:?}"
            );
            window.words(owner.entropy).await
        }
    );
    screen
}

#[tokio::test]
async fn guardians_chosen_and_approved_post_a_recover_the_store_applies_after_its_delay() {
    let world = World::new();
    let owner = someone(&world, 1, 10).await;
    let g1 = someone(&world, 20, 30).await;
    let g2 = someone(&world, 21, 31).await;
    for g in [&g1, &g2] {
        befriend(&world, &owner, g, T0 * 1000).await;
    }
    // Made just now, a credential is younger than the change delay: the screen says so and the
    // choice is refused.
    let (address, mut rx, mut reply, window, first) = opened();
    let ((), people) = tokio::join!(
        choose_guardians_on(
            &owner.executor,
            &owner.vault,
            &world.clock,
            &address,
            &mut rx,
            &mut reply,
            TERMS
        ),
        // `move`: the window closes when the script ends, which ends the step.
        async move {
            let Screen::ChooseGuardians {
                people,
                change_delay_s,
                min_delay_s,
                max_delay_s,
                default_delay_s,
                ..
            } = first.await.unwrap().unwrap()
            else {
                panic!("expected the guardians screen");
            };
            assert_eq!((change_delay_s, min_delay_s, max_delay_s), (120, 60, 3600));
            assert!(default_delay_s >= min_delay_s && default_delay_s <= max_delay_s);
            let refused = window
                .step(StepInput::Guardians {
                    guardians: vec![people[0].did.clone()],
                    threshold: 1,
                    delay_s: None,
                })
                .await;
            assert!(
                matches!(&refused, Screen::ChooseGuardians { error: Some(_), .. }),
                "{refused:?}"
            );
            people
        }
    );
    assert_eq!(people.len(), 2);
    assert!(people.iter().all(|p| !p.eligible && p.days_left.is_some()));
    world.advance_and_sweep(CHANGE_DELAY_S + 1);

    let queued = choose(&world, &owner, &[&g1, &g2], 2).await;
    let Screen::GuardiansQueued {
        due_at_ms,
        guardians,
        threshold,
        delay_s,
        handovers,
        card,
        ..
    } = queued
    else {
        panic!("{queued:?}");
    };
    assert_eq!(guardians.len(), 2);
    assert_eq!((threshold, delay_s), (2, POLICY_DELAY_S));
    assert_eq!(due_at_ms / 1000, world.clock.now() + CHANGE_DELAY_S);
    // Each guardian keeps its share.
    assert_eq!(handovers.len(), 2);
    for handover in handovers {
        let who = if handover.guardian == g1.did {
            &g1
        } else {
            &g2
        };
        record_on(
            &who.executor,
            &who.vault,
            &world.clock,
            RecordCall::AcceptShare {
                code: handover.code,
            },
        )
        .await
        .unwrap();
    }
    world.advance_and_sweep(CHANGE_DELAY_S + 1);

    // A computer of no identity recovers the identity with both guardians.
    let fresh = world.phone(99);
    let vault = device_vault();
    let (address, mut rx, mut reply, window, first) = opened();
    let ((), ()) = tokio::join!(
        recover_with_guardians_on(&fresh, &vault, &world.clock, &address, &mut rx, &mut reply),
        async {
            let Screen::EnterIdentity { .. } = first.await.unwrap().unwrap() else {
                panic!("expected the identity screen");
            };
            let shown = window
                .step(StepInput::Identity {
                    did: owner.did.clone(),
                })
                .await;
            // This computer cannot read the record that names the guardians: it asks for the card.
            assert!(matches!(shown, Screen::EnterPolicy { .. }), "{shown:?}");
            let shown = window.step(StepInput::Policy { card }).await;
            let Screen::ShowWords { words } = shown else {
                panic!("{shown:?}");
            };
            let Screen::ConfirmWords { positions, .. } = window.step(StepInput::WordsWritten).await
            else {
                panic!("expected the confirm screen");
            };
            let answers = [
                words[positions[0] - 1].clone().into(),
                words[positions[1] - 1].clone().into(),
            ];
            let shown = window.step(StepInput::Words { answers }).await;
            let Screen::RecoveryAsks {
                asks,
                threshold,
                approved,
                ..
            } = shown
            else {
                panic!("{shown:?}");
            };
            assert_eq!((asks.len(), threshold, approved), (2, 2, 0));
            // Too few approvals: the recover is not posted.
            let shown = window.step(NO_NAME).await;
            assert!(
                matches!(
                    &shown,
                    Screen::RecoveryAsks {
                        error: Some(_),
                        approved: 0,
                        ..
                    }
                ),
                "{shown:?}"
            );
            let mut shown = shown;
            for (ask, guardian) in asks.iter().zip([&g1, &g2]) {
                let approval = guardian_approves(&world, guardian, &ask.code).await;
                shown = window.step(StepInput::Approval { code: approval }).await;
            }
            let Screen::RecoveryAsks { approved, asks, .. } = &shown else {
                panic!("{shown:?}");
            };
            assert_eq!(*approved, 2);
            assert!(asks.iter().all(|a| a.approved_by.is_some()));
            let shown = window.step(NO_NAME).await;
            let Screen::RecoveryWaiting { due_at_ms, .. } = shown else {
                panic!("{shown:?}");
            };
            assert_eq!(due_at_ms / 1000, world.clock.now() + POLICY_DELAY_S);
            // Not yet: the store still holds it.
            let shown = window.step(StepInput::Check).await;
            assert!(matches!(shown, Screen::RecoveryWaiting { .. }), "{shown:?}");
            // The window closes here, which ends the step.
            drop(window);
        }
    );
    // Before the delay the store holds the `recover` back; after it, the log carries it.
    let recovers = |events: &[Event]| {
        events
            .iter()
            .filter(|e| matches!(e.op, Op::Recover { .. }))
            .count()
    };
    assert_eq!(recovers(&world.events(&owner.did).await), 0);
    world.advance_and_sweep(POLICY_DELAY_S + 1);
    assert_eq!(recovers(&world.events(&owner.did).await), 1);
}

#[tokio::test]
async fn a_computer_without_the_master_key_cannot_choose_guardians_or_cancel() {
    let world = World::new();
    let owner = someone(&world, 1, 10).await;
    let g = someone(&world, 20, 30).await;
    befriend(&world, &owner, &g, T0 * 1000).await;
    world.advance_and_sweep(CHANGE_DELAY_S + 1);
    // The same identity on a computer whose vault holds no master key.
    let without = device_vault();
    let (address, mut rx, mut reply, _window, first) = opened();
    choose_guardians_on(
        &owner.executor,
        &without,
        &world.clock,
        &address,
        &mut rx,
        &mut reply,
        TERMS,
    )
    .await;
    let shown = first.await.unwrap().unwrap();
    assert!(matches!(&shown, Screen::Failed { .. }), "{shown:?}");
    let (address, mut rx, mut reply, _window, first) = opened();
    cancel_pending_on(
        &owner.executor,
        &without,
        &world.clock,
        &address,
        &mut rx,
        &mut reply,
        "x".into(),
    )
    .await;
    let shown = first.await.unwrap().unwrap();
    assert!(matches!(&shown, Screen::Failed { .. }), "{shown:?}");
}

#[tokio::test]
async fn the_master_key_cancels_a_queued_guard() {
    let world = World::new();
    let owner = someone(&world, 1, 10).await;
    let g = someone(&world, 20, 30).await;
    befriend(&world, &owner, &g, T0 * 1000).await;
    world.advance_and_sweep(CHANGE_DELAY_S + 1);
    let Screen::GuardiansQueued { id, .. } = choose(&world, &owner, &[&g], 1).await else {
        panic!("expected the guard queued");
    };
    let (address, mut rx, mut reply, window, first) = opened();
    let ((), shown) = tokio::join!(
        cancel_pending_on(
            &owner.executor,
            &owner.vault,
            &world.clock,
            &address,
            &mut rx,
            &mut reply,
            id.clone()
        ),
        async {
            let Screen::EnterWords {
                purpose: "cancel", ..
            } = first.await.unwrap().unwrap()
            else {
                panic!("expected the words");
            };
            // Other words are refused and asked for again.
            let again = window.words(77).await;
            assert!(
                matches!(again, Screen::EnterWords { error: Some(_), .. }),
                "{again:?}"
            );
            window.words(owner.entropy).await
        }
    );
    let Screen::PendingCancelled {
        id: cancelled,
        kind,
        state,
    } = shown
    else {
        panic!("{shown:?}");
    };
    assert_eq!(cancelled, id);
    assert_eq!(kind, "guard");
    assert_eq!(state, "cancelled");
    // The guard never lands.
    world.advance_and_sweep(CHANGE_DELAY_S + 1);
    assert!(!world
        .events(&owner.did)
        .await
        .iter()
        .any(|e| matches!(e.op, Op::Guard { .. })));
}

#[tokio::test]
async fn the_record_calls_list_credentials_and_refuse_what_is_not_theirs() {
    let world = World::new();
    let owner = someone(&world, 1, 10).await;
    let g = someone(&world, 20, 30).await;
    befriend(&world, &owner, &g, T0 * 1000).await;
    let listed = record_on(
        &owner.executor,
        &owner.vault,
        &world.clock,
        RecordCall::Credentials,
    )
    .await
    .unwrap();
    let listed = listed.as_array().unwrap();
    assert_eq!(listed.len(), 1);
    assert_eq!(listed[0]["did"], g.did);
    assert_eq!(listed[0]["madeAtMs"], T0 * 1000);
    // What the app hands to `neighbourhood.requestAdmission`: the credential itself.
    let credential: Vrc = serde_json::from_value(listed[0]["credential"].clone()).unwrap();
    assert!(credential.a == g.did || credential.b == g.did);
    // Text that is no share, and text that is no sealed credential, are refused.
    for call in [
        RecordCall::AcceptShare {
            code: "nope".into(),
        },
        RecordCall::KeepCredential {
            sealed: "nope".into(),
        },
    ] {
        assert!(record_on(&owner.executor, &owner.vault, &world.clock, call)
            .await
            .is_err());
    }
}

/// The wire shapes the identity window sends and draws: the new steps, inputs and screens.
#[test]
fn the_new_steps_inputs_and_screens_have_the_documented_wire_shape() {
    for (kind, json) in [
        ("choose-guardians", r#"{"kind":"choose-guardians"}"#),
        ("approve-recovery", r#"{"kind":"approve-recovery"}"#),
        (
            "recover-with-guardians",
            r#"{"kind":"recover-with-guardians"}"#,
        ),
    ] {
        let step: IdentityStep = serde_json::from_str(json).unwrap();
        assert_eq!(serde_json::to_value(&step).unwrap()["kind"], kind);
    }
    let cancel: IdentityStep =
        serde_json::from_str(r#"{"kind":"cancel-pending","id":"p1"}"#).unwrap();
    assert_eq!(cancel, IdentityStep::CancelPending { id: "p1".into() });

    let input: StepInput = serde_json::from_str(
        r#"{"kind":"guardians","guardians":["did:a"],"threshold":1,"delayS":600}"#,
    )
    .unwrap();
    assert!(matches!(
        input,
        StepInput::Guardians {
            threshold: 1,
            delay_s: Some(600),
            ..
        }
    ));
    for json in [
        r#"{"kind":"ask","code":"c"}"#,
        r#"{"kind":"identity","did":"d"}"#,
        r#"{"kind":"policy","card":"c"}"#,
        r#"{"kind":"approval","code":"c"}"#,
        r#"{"kind":"check"}"#,
    ] {
        serde_json::from_str::<StepInput>(json).unwrap();
    }

    let queued = serde_json::to_value(Screen::GuardiansQueued {
        id: "p1".into(),
        due_at_ms: 5,
        guardians: vec!["did:a".into()],
        threshold: 1,
        delay_s: 600,
        handovers: vec![ShareHandover {
            guardian: "did:a".into(),
            code: "x".into(),
        }],
        card: "card".into(),
    })
    .unwrap();
    assert_eq!(queued["screen"], "guardians-queued");
    assert_eq!(queued["dueAtMs"], 5);
    assert_eq!(queued["handovers"][0]["guardian"], "did:a");
    let asks = serde_json::to_value(Screen::RecoveryAsks {
        did: "d".into(),
        threshold: 2,
        approved: 1,
        asks: vec![AskCode {
            code: "c".into(),
            qr_svg: "<svg/>".into(),
            approved_by: None,
        }],
        error: None,
    })
    .unwrap();
    assert_eq!(asks["screen"], "recovery-asks");
    assert_eq!(asks["asks"][0]["qrSvg"], "<svg/>");
    assert!(asks["asks"][0].get("approvedBy").is_none());
    // The ends of a step are outcomes; a screen that waits for input is not.
    let cancelled = Screen::PendingCancelled {
        id: "p".into(),
        kind: "guard".into(),
        state: "cancelled".into(),
    };
    assert!(cancelled.outcome().is_some());
    assert!(Screen::EnterAsk { error: None }.outcome().is_none());
}
