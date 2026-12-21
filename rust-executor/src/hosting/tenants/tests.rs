//! The gate, the states, the sweep, leave and removal, against a fake `HostEnv`.

use std::collections::HashMap;
use std::sync::Mutex;

use async_trait::async_trait;

use super::*;
use crate::hosting::policy::{HostPolicyPatch, SignupPolicy};
use crate::hosting::ClaimFacts;
use crate::perspectives::interpretation_test_support::ensure_db_init;

/// An env whose answers a test sets and whose effects it reads back.
struct FakeEnv {
    now: Mutex<u64>,
    multi_user: bool,
    logs: Mutex<HashMap<String, Result<(), HostRefusal>>>,
    claim: Mutex<Result<ClaimFacts, HostRefusal>>,
    standing: Mutex<KeyStanding>,
    calls: Mutex<Vec<String>>,
    events: Mutex<Vec<HostEvent>>,
    fail_device: bool,
    /// Whether `leave_person` and `end_device` fail now.
    fail_leave: Mutex<bool>,
    fail_end: Mutex<bool>,
    /// The one key name whose `end_device` fails.
    fail_end_key: Mutex<Option<String>>,
    /// Whether the wallet names keys by email (`owns_new_keys` is false).
    keys_by_email: Mutex<bool>,
    /// Whether `leave_person` never answers.
    pend_leave: Mutex<bool>,
    made: Mutex<u32>,
    /// The tenant whose `undo_first_join` fails.
    fail_undo: Mutex<Option<String>>,
    /// Whether `make_account` fails.
    fail_account: Mutex<bool>,
    /// Whether `make_device` removes the tenant's record, as a concurrent removal would.
    drop_row_on_make: Mutex<bool>,
    /// Whether `claim` never answers: a join held between its row change and its handle.
    pend_claim: Mutex<bool>,
    /// Whether `bind_device` fails.
    fail_bind: Mutex<bool>,
    /// What `key_standing` does while the store call is out: the seconds the clock moves, and the
    /// device DID the tenant's pending row is given (a newer attempt).
    clock_on_standing: Mutex<u64>,
    rekey_on_standing: Mutex<Option<(String, String)>>,
    /// The tenant whose pending row `key_standing` marks as moving kept data (a rejoin whose
    /// move started while the store call was out).
    move_on_standing: Mutex<Option<String>>,
    /// An `Active` record `key_standing` inserts while the store call is out: a join that took
    /// the slot meanwhile.
    fill_on_standing: Mutex<Option<TenantRow>>,
    /// The DIDs that hold a `users` account: a first join's key, a rejoin's moved account.
    accounts: Mutex<std::collections::HashSet<String>>,
    /// Whether `move_kept_account` fails (and leaves the account where it was).
    fail_move: Mutex<bool>,
    /// Whether the move to the new key moves the account, then fails.
    partial_move: Mutex<bool>,
    /// Whether the move back to the old key fails.
    fail_move_back: Mutex<bool>,
    /// Whether the move to the new key never answers.
    pend_move: Mutex<bool>,
    /// What `bind_device` does first, once: a change another call made while the bind was out.
    on_bind: Mutex<Option<Box<dyn FnOnce() + Send>>>,
    /// What `undo_first_join` does first, once: what the abandon of a first join runs under.
    on_undo: Mutex<Option<Box<dyn FnOnce() + Send>>>,
}

const T0: u64 = 1_000_000;

impl FakeEnv {
    fn new() -> Self {
        FakeEnv {
            now: Mutex::new(T0),
            multi_user: true,
            logs: Mutex::new(HashMap::new()),
            claim: Mutex::new(Ok(ClaimFacts {
                is_node: true,
                expires: T0 + 300,
            })),
            standing: Mutex::new(KeyStanding::Unknown),
            calls: Mutex::new(vec![]),
            events: Mutex::new(vec![]),
            fail_device: false,
            fail_leave: Mutex::new(false),
            fail_end: Mutex::new(false),
            fail_end_key: Mutex::new(None),
            keys_by_email: Mutex::new(false),
            pend_leave: Mutex::new(false),
            made: Mutex::new(0),
            fail_undo: Mutex::new(None),
            drop_row_on_make: Mutex::new(false),
            pend_claim: Mutex::new(false),
            fail_bind: Mutex::new(false),
            clock_on_standing: Mutex::new(0),
            rekey_on_standing: Mutex::new(None),
            move_on_standing: Mutex::new(None),
            fail_account: Mutex::new(false),
            fill_on_standing: Mutex::new(None),
            accounts: Mutex::new(Default::default()),
            fail_move: Mutex::new(false),
            partial_move: Mutex::new(false),
            fail_move_back: Mutex::new(false),
            pend_move: Mutex::new(false),
            on_bind: Mutex::new(None),
            on_undo: Mutex::new(None),
        }
    }

    fn knows(&self, did: &str) {
        self.logs.lock().unwrap().insert(did.into(), Ok(()));
    }

    fn advance(&self, secs: u64) {
        *self.now.lock().unwrap() += secs;
    }

    fn calls(&self) -> Vec<String> {
        self.calls.lock().unwrap().clone()
    }

    fn events(&self) -> Vec<HostEvent> {
        self.events.lock().unwrap().clone()
    }

    fn note(&self, call: String) {
        self.calls.lock().unwrap().push(call);
    }
}

#[async_trait]
impl HostEnv for FakeEnv {
    fn now(&self) -> u64 {
        *self.now.lock().unwrap()
    }
    fn multi_user(&self) -> bool {
        self.multi_user
    }
    async fn log_known(&self, did_scid: &str) -> Result<(), HostRefusal> {
        self.logs
            .lock()
            .unwrap()
            .get(did_scid)
            .cloned()
            .unwrap_or(Err(HostRefusal::UnknownIdentity))
    }
    async fn make_device(&self, tenant_id: &str) -> Result<(String, String), String> {
        if self.fail_device {
            return Err("wallet locked".into());
        }
        *self.made.lock().unwrap() += 1;
        let n = *self.made.lock().unwrap();
        self.note(format!("make {tenant_id}"));
        if *self.drop_row_on_make.lock().unwrap() {
            db_backend().remove_tenant_row(tenant_id).unwrap();
        }
        Ok((format!("key-{n}"), format!("did:key:dev{n}")))
    }
    fn make_account(&self, device_did: &str) -> Result<(), String> {
        if *self.fail_account.lock().unwrap() {
            return Err("users table busy".into());
        }
        // What the record names when the account is made: a crash here leaves both for the sweep.
        let named = live_tenant_of_device(device_did)
            .ok()
            .flatten()
            .is_some_and(|t| t.state == TenantState::Pending);
        self.note(format!("account {device_did} recorded={named}"));
        self.accounts.lock().unwrap().insert(device_did.to_string());
        Ok(())
    }
    async fn move_kept_account(&self, from: &str, to: &str) -> Result<(), String> {
        // The move to the key the latest `make_device` made is the forward one; any other is
        // the move back to the key the tenant had.
        let forward = to == format!("did:key:dev{}", *self.made.lock().unwrap());
        if forward {
            if *self.fail_move.lock().unwrap() {
                return Err("the kept data did not move".into());
            }
            if *self.pend_move.lock().unwrap() {
                std::future::pending::<()>().await;
            }
        } else if *self.fail_move_back.lock().unwrap() {
            return Err("the kept data did not move back".into());
        }
        self.note(format!("move {from} {to}"));
        {
            let mut accounts = self.accounts.lock().unwrap();
            accounts.remove(from);
            accounts.insert(to.to_string());
        }
        if forward && *self.partial_move.lock().unwrap() {
            return Err("the kept data moved in part".into());
        }
        Ok(())
    }
    fn holds_account(&self, did: &str) -> Result<bool, String> {
        Ok(self.accounts.lock().unwrap().contains(did))
    }
    async fn claim(&self, device_did: &str, _offer: &str) -> Result<ClaimFacts, HostRefusal> {
        self.note(format!("claim {device_did}"));
        if *self.pend_claim.lock().unwrap() {
            std::future::pending::<()>().await;
        }
        self.claim.lock().unwrap().clone()
    }
    async fn key_standing(&self, _did_scid: &str, _device_did: &str) -> KeyStanding {
        self.advance(*self.clock_on_standing.lock().unwrap());
        if let Some((tenant_id, device)) = self.rekey_on_standing.lock().unwrap().take() {
            let mut row = row_of(&tenant_id).row;
            row.device_did = Some(device);
            db_backend()
                .transition_tenant(&tenant_id, &["pending"], &row)
                .unwrap();
        }
        if let Some(tenant_id) = self.move_on_standing.lock().unwrap().take() {
            let mut row = row_of(&tenant_id).row;
            row.moving_to = row.device_did.clone();
            db_backend()
                .transition_tenant(&tenant_id, &["pending"], &row)
                .unwrap();
        }
        if let Some(row) = self.fill_on_standing.lock().unwrap().take() {
            db_backend().insert_tenant(&row).unwrap();
        }
        *self.standing.lock().unwrap()
    }
    fn unbind_device(&self, device_did: &str) -> Result<(), String> {
        self.note(format!("unbind {device_did}"));
        Ok(())
    }
    fn bind_device(&self, device_did: &str, did_scid: &str, _now: u64) -> Result<(), String> {
        if let Some(change) = self.on_bind.lock().unwrap().take() {
            change();
        }
        if *self.fail_bind.lock().unwrap() {
            return Err("store busy".into());
        }
        self.note(format!("bind {device_did} {did_scid}"));
        Ok(())
    }
    fn end_device(&self, device_did: &str, key_name: &str) -> Result<(), String> {
        if *self.fail_end.lock().unwrap()
            || self.fail_end_key.lock().unwrap().as_deref() == Some(key_name)
        {
            return Err("wallet locked".into());
        }
        self.note(format!("end {device_did} {key_name}"));
        Ok(())
    }
    async fn undo_first_join(
        &self,
        tenant_id: &str,
        device: Option<(&str, &str)>,
    ) -> Result<(), String> {
        if let Some(change) = self.on_undo.lock().unwrap().take() {
            change();
        }
        if self.fail_undo.lock().unwrap().as_deref() == Some(tenant_id) {
            return Err("store busy".into());
        }
        self.note(format!("undo {tenant_id} key={}", device.is_some()));
        Ok(())
    }
    fn guest_device(&self, guest_did: &str) -> Result<(String, String), String> {
        Ok((format!("guest-{guest_did}"), guest_did.to_string()))
    }
    fn owns_new_keys(&self) -> bool {
        !*self.keys_by_email.lock().unwrap()
    }
    async fn leave_person(&self, tenant_id: &str, keep_data: bool) -> Result<LeaveResult, String> {
        if *self.fail_leave.lock().unwrap() {
            return Err("store busy".into());
        }
        if *self.pend_leave.lock().unwrap() {
            std::future::pending::<()>().await;
        }
        self.note(format!("leave {tenant_id} keep={keep_data}"));
        Ok(LeaveResult {
            kept: keep_data,
            removed_perspectives: 0,
            left_shared_perspectives: 0,
        })
    }
    fn emit(&self, event: HostEvent) {
        self.events.lock().unwrap().push(event);
    }
}

fn fresh() {
    ensure_db_init();
    crate::db::Ad4mDb::with_global_instance(|db| {
        db.clear_hosting_for_test().unwrap();
        db.clear_setting_for_test("host_policy").unwrap();
    });
}

fn open(signup: SignupPolicy) {
    policy::set(HostPolicyPatch {
        signup: Some(signup),
        max_tenants: Some(0),
        ..Default::default()
    })
    .unwrap();
}

/// The identity of the test person `name`: a valid sha2-256 SCID made from the name.
fn did(name: &str) -> String {
    did_of(&scid(name))
}

fn scid(name: &str) -> String {
    ad4m_hash_chain::hash_bytes(name.as_bytes())
}

fn offer_for(name: &str) -> String {
    OfferString {
        store: "https://store.test".into(),
        scid: scid(name),
        offer_id: bs58::encode([5u8; 16]).into_string(),
        s: bs58::encode([7u8; 32]).into_string(),
    }
    .encode()
}

fn request(scid: &str, invite: Option<&str>) -> JoinRequest {
    JoinRequest {
        did_scid: did(scid),
        offer: offer_for(scid),
        invite_secret: invite.map(str::to_string),
        join_handle: None,
    }
}

async fn join_as(
    env: &FakeEnv,
    scid: &str,
    invite: Option<&str>,
) -> Result<JoinResult, HostRefusal> {
    join(
        env,
        &RateLimiter::new(1000, 3600),
        "10.0.0.1",
        request(scid, invite),
        None,
    )
    .await
}

/// [`join_as`] from a session of `device` (a held tenant's own device).
async fn join_from(
    env: &FakeEnv,
    scid: &str,
    invite: Option<&str>,
    device: &str,
) -> Result<JoinResult, HostRefusal> {
    join(
        env,
        &RateLimiter::new(1000, 3600),
        "10.0.0.1",
        request(scid, invite),
        Some(device),
    )
    .await
}

/// [`join_as`] that retries the pending join of `handle`.
async fn join_again(
    env: &FakeEnv,
    scid: &str,
    invite: Option<&str>,
    handle: &str,
) -> Result<JoinResult, HostRefusal> {
    let mut retry = request(scid, invite);
    retry.join_handle = Some(handle.to_string());
    join(env, &RateLimiter::new(1000, 3600), "10.0.0.1", retry, None).await
}

fn row_of(id: &str) -> Tenant {
    tenant(id).unwrap().unwrap()
}

// ---- The gate, check by check ----------------------------------------------------------

#[tokio::test]
async fn check_1_multi_user_off_is_not_a_host() {
    fresh();
    open(SignupPolicy::Anyone);
    let mut env = FakeEnv::new();
    env.multi_user = false;
    env.knows(&did("a"));
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::NotAHost
    );
}

#[tokio::test]
async fn check_2_the_eleventh_join_in_an_hour_is_rate_limited_with_retry_after() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let limiter = RateLimiter::new(JOINS_PER_HOUR, 3600);
    for _ in 0..JOINS_PER_HOUR {
        // Unknown identities refuse at check 3, after the limiter counted the call.
        let _ = join(&env, &limiter, "10.0.0.9", request("ghost", None), None).await;
    }
    env.advance(60);
    let refused = join(&env, &limiter, "10.0.0.9", request("ghost", None), None).await;
    assert_eq!(
        refused.unwrap_err(),
        HostRefusal::RateLimited {
            retry_after_secs: 3540
        }
    );
    // Another address is not limited.
    let other = join(&env, &limiter, "10.0.0.8", request("ghost", None), None).await;
    assert_eq!(other.unwrap_err(), HostRefusal::UnknownIdentity);
}

#[tokio::test]
async fn check_3_no_key_log_is_unknown_identity_and_a_down_store_is_store_unreachable() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    assert_eq!(
        join_as(&env, "nolog", None).await.unwrap_err(),
        HostRefusal::UnknownIdentity
    );
    env.logs
        .lock()
        .unwrap()
        .insert(did("down"), Err(HostRefusal::StoreUnreachable));
    assert_eq!(
        join_as(&env, "down", None).await.unwrap_err(),
        HostRefusal::StoreUnreachable
    );
    let mut bad = request("x", None);
    bad.did_scid = "not-a-did".into();
    let refused = join(&env, &RateLimiter::new(9, 9), "p", bad, None).await;
    assert_eq!(refused.unwrap_err(), HostRefusal::UnknownIdentity);
}

#[tokio::test]
async fn check_5_an_active_record_is_already_a_tenant() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
}

#[tokio::test]
async fn check_6_no_one_refuses_and_a_new_executor_starts_there() {
    fresh();
    let env = FakeEnv::new();
    env.knows(&did("a"));
    // No policy row at all: the start value.
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::SignupsClosed
    );
    open(SignupPolicy::NoOne);
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::SignupsClosed
    );
    assert!(env.calls().is_empty(), "nothing is made for a refused join");
}

#[tokio::test]
async fn check_6_by_invite_needs_an_invite_that_is_open() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );
    assert_eq!(
        join_as(&env, "a", Some("AAAA")).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );
    assert_eq!(
        join_as(&env, "a", Some("not base64!")).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );

    let (id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let joined = join_as(&env, "a", Some(&secret)).await.unwrap();
    assert_eq!(
        row_of(&joined.tenant_id).row.joined_via,
        JoinRoute::Invite {
            invite_id: id.clone()
        }
        .json()
    );
    // It is spent: another identity cannot use it.
    env.knows(&did("b"));
    assert_eq!(
        join_as(&env, "b", Some(&secret)).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );
}

#[tokio::test]
async fn check_6_a_revoked_or_expired_invite_is_invalid() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (id, secret, _) = create_invite(&env, "operator", Some(1), None).unwrap();
    assert!(revoke_invite(&id).unwrap());
    assert_eq!(
        join_as(&env, "a", Some(&secret)).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );

    let (_, expiring, _) = create_invite(&env, "operator", Some(1), None).unwrap();
    env.advance(86_400);
    assert_eq!(
        join_as(&env, "a", Some(&expiring)).await.unwrap_err(),
        HostRefusal::InviteInvalid
    );
}

#[tokio::test]
async fn check_6_anyone_takes_a_join_without_an_invite() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    assert_eq!(
        row_of(&joined.tenant_id).row.joined_via,
        JoinRoute::Anyone.json()
    );
    assert!(!joined.rejoin);
}

#[tokio::test]
async fn check_7_the_cap_counts_active_and_pending() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("a"));
    env.knows(&did("b"));
    let first = join_as(&env, "a", None).await.unwrap();
    assert_eq!(
        join_as(&env, "b", None).await.unwrap_err(),
        HostRefusal::HostFull
    );
    assert!(is_full().unwrap());
    // The pending join of `a` is theirs to retry: `host.join` admits it at the cap.
    join_again(&env, "a", None, &first.join_handle)
        .await
        .unwrap();
}

#[tokio::test]
async fn check_8_an_offer_that_does_not_parse_or_names_another_identity_is_offer_invalid() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let mut garbled = request("a", None);
    garbled.offer = "coasys:offer:1:zzz".into();
    let limiter = RateLimiter::new(99, 9);
    assert_eq!(
        join(&env, &limiter, "p", garbled, None).await.unwrap_err(),
        HostRefusal::OfferInvalid
    );
    let mut other = request("a", None);
    other.offer = offer_for("someone-else");
    assert_eq!(
        join(&env, &limiter, "p", other, None).await.unwrap_err(),
        HostRefusal::OfferInvalid
    );
    assert!(env.calls().is_empty(), "no key is made before check 8");
}

#[tokio::test]
async fn the_gate_stops_at_the_first_refusal_in_order() {
    fresh();
    // Setting closed, offer garbage: the setting answers first.
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let mut bad = request("a", None);
    bad.offer = "junk".into();
    let refused = join(&env, &RateLimiter::new(9, 9), "p", bad, None).await;
    assert_eq!(refused.unwrap_err(), HostRefusal::SignupsClosed);
    // Open, still garbage: the offer answers, and no email check stands in front of it.
    open(SignupPolicy::Anyone);
    let mut bad = request("a", None);
    bad.offer = "junk".into();
    let refused = join(&env, &RateLimiter::new(9, 9), "p", bad, None).await;
    assert_eq!(refused.unwrap_err(), HostRefusal::OfferInvalid);
}

// ---- The join sequence ---------------------------------------------------------------------

#[tokio::test]
async fn a_join_makes_a_pending_record_a_key_and_a_claim_and_activates_when_the_key_is_listed() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    let pending = row_of(&joined.tenant_id);
    assert_eq!(pending.state, TenantState::Pending);
    assert_eq!(pending.row.pending_expires_at, Some(T0 + PENDING_SECS));
    assert_eq!(
        pending.row.device_did.as_deref(),
        Some(joined.device_did.as_str())
    );
    assert_eq!(
        env.calls(),
        vec![
            format!("make {}", joined.tenant_id),
            format!("account {} recorded=true", joined.device_did),
            format!("claim {}", joined.device_did)
        ]
    );
    assert_eq!(join_status(&joined.join_handle).unwrap().state, "pending");

    // The key is not listed yet: nothing changes.
    assert_eq!(sweep(&env).await.unwrap(), SweepReport::default());
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let report = sweep(&env).await.unwrap();
    assert_eq!(report.activated, vec![joined.tenant_id.clone()]);
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    assert_eq!(join_status(&joined.join_handle).unwrap().state, "active");
    assert!(env
        .calls()
        .contains(&format!("bind {} {}", joined.device_did, did("a"))));
    assert_eq!(
        env.events(),
        vec![HostEvent::TenantJoined {
            tenant_id: joined.tenant_id,
            did_scid: did("a"),
            route: "anyone".into()
        }]
    );
}

#[tokio::test]
async fn an_offer_that_is_not_a_node_offer_or_expired_removes_the_record_and_unspends_the_invite() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    *env.claim.lock().unwrap() = Ok(ClaimFacts {
        is_node: false,
        expires: T0 + 300,
    });
    assert_eq!(
        join_as(&env, "a", Some(&secret)).await.unwrap_err(),
        HostRefusal::OfferInvalid
    );
    assert!(live_tenant_of(&did("a")).unwrap().is_none());
    assert!(env
        .calls()
        .iter()
        .any(|c| c.starts_with("undo ") && c.ends_with("key=true")));
    assert_eq!(db_backend().invite(&id).unwrap().unwrap().used_by, None);

    *env.claim.lock().unwrap() = Ok(ClaimFacts {
        is_node: true,
        expires: T0,
    });
    assert_eq!(
        join_as(&env, "a", Some(&secret)).await.unwrap_err(),
        HostRefusal::OfferInvalid
    );
    // The invite is whole again and a good claim works.
    *env.claim.lock().unwrap() = Ok(ClaimFacts {
        is_node: true,
        expires: T0 + 300,
    });
    assert!(join_as(&env, "a", Some(&secret)).await.is_ok());
}

#[tokio::test]
async fn a_failed_claim_removes_the_record_the_key_and_the_person_and_unspends_the_invite() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    *env.claim.lock().unwrap() = Err(HostRefusal::StoreUnreachable);
    assert_eq!(
        join_as(&env, "a", Some(&secret)).await.unwrap_err(),
        HostRefusal::StoreUnreachable
    );
    assert!(live_tenant_of(&did("a")).unwrap().is_none());
    assert!(env.calls().iter().any(|c| c.starts_with("undo ")));
    assert_eq!(db_backend().invite(&id).unwrap().unwrap().used_by, None);
}

#[tokio::test]
async fn a_device_that_cannot_be_made_leaves_no_record() {
    fresh();
    open(SignupPolicy::Anyone);
    let mut env = FakeEnv::new();
    env.fail_device = true;
    env.knows(&did("a"));
    assert!(matches!(
        join_as(&env, "a", None).await,
        Err(HostRefusal::Internal(_))
    ));
    assert!(live_tenant_of(&did("a")).unwrap().is_none());
}

#[tokio::test]
async fn a_pending_record_past_its_time_is_removed_with_its_key_and_person_and_its_invite_comes_back(
) {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let joined = join_as(&env, "a", Some(&secret)).await.unwrap();
    env.advance(PENDING_SECS - 1);
    assert!(sweep(&env).await.unwrap().expired.is_empty());
    env.advance(1);
    let report = sweep(&env).await.unwrap();
    assert_eq!(report.expired, vec![joined.tenant_id.clone()]);
    assert!(tenant(&joined.tenant_id).unwrap().is_none());
    assert!(env
        .calls()
        .iter()
        .any(|c| c == &format!("undo {} key=true", joined.tenant_id)));
    assert_eq!(db_backend().invite(&id).unwrap().unwrap().used_by, None);
    assert_eq!(join_status(&joined.join_handle).unwrap().state, "expired");
}

#[tokio::test]
async fn a_new_join_replaces_a_pending_record_of_the_same_identity_even_on_the_same_invite() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (_, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let first = join_as(&env, "a", Some(&secret)).await.unwrap();
    let second = join_again(&env, "a", Some(&secret), &first.join_handle)
        .await
        .unwrap();
    assert_ne!(first.tenant_id, second.tenant_id);
    assert!(tenant(&first.tenant_id).unwrap().is_none());
    assert_eq!(live_tenants().unwrap().len(), 1);
    assert!(env
        .calls()
        .iter()
        .any(|c| c == &format!("undo {} key=true", first.tenant_id)));
}

#[tokio::test]
async fn a_pending_replacement_does_not_count_against_the_cap_twice() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let first = join_as(&env, "a", None).await.unwrap();
    assert!(join_again(&env, "a", None, &first.join_handle)
        .await
        .is_ok());
}

// ---- Revocation and rejoin -------------------------------------------------------------------

async fn active(env: &FakeEnv, scid: &str) -> JoinResult {
    env.knows(&did(scid));
    let joined = join_as(env, scid, None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(env).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Unknown;
    joined
}

#[tokio::test]
async fn the_pending_poll_does_not_ask_about_active_keys() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    *env.standing.lock().unwrap() = KeyStanding::Gone;
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    // The full pass does.
    assert_eq!(sweep(&env).await.unwrap().detached, vec![joined.tenant_id]);
}

#[tokio::test]
async fn the_sweep_detaches_an_active_tenant_whose_key_is_gone_and_keeps_it_on_no_verdict() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    // The log cannot be read: no change.
    assert_eq!(sweep(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);

    *env.standing.lock().unwrap() = KeyStanding::Gone;
    let report = sweep(&env).await.unwrap();
    assert_eq!(report.detached, vec![joined.tenant_id.clone()]);
    let detached = row_of(&joined.tenant_id);
    assert_eq!(detached.state, TenantState::Detached);
    assert_eq!(detached.row.device_key_name, None, "the wallet key is gone");
    assert_eq!(
        detached.row.device_did.as_deref(),
        Some(joined.device_did.as_str()),
        "the record remembers its last device"
    );
    assert!(env.calls().iter().any(|c| c.starts_with("end did:key:dev")));
    assert_eq!(
        env.events().last(),
        Some(&HostEvent::TenantLeft {
            tenant_id: joined.tenant_id,
            did_scid: did("a"),
            kept: true,
            cause: "revoked".into()
        })
    );
}

#[tokio::test]
async fn a_detached_tenant_rejoins_with_a_new_key_and_keeps_its_person() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);

    let again = join_as(&env, "a", None).await.unwrap();
    assert!(again.rejoin);
    assert_eq!(again.tenant_id, first.tenant_id);
    assert_ne!(again.device_did, first.device_did);
    assert!(env.calls().contains(&format!("make {}", first.tenant_id)));
    assert_eq!(
        env.calls()
            .iter()
            .filter(|c| c.starts_with("account "))
            .count(),
        1,
        "only the first join made an account: a rejoin's kept one moves"
    );
    let pending = row_of(&again.tenant_id);
    assert_eq!(pending.state, TenantState::Pending);
    assert_eq!(
        JoinRoute::of(&pending.row).unwrap(),
        JoinRoute::Rejoin {
            previous_device_did: first.device_did.clone(),
            invite_id: None,
        }
    );
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&again.tenant_id).state, TenantState::Active);
}

#[tokio::test]
async fn a_rejoin_passes_the_setting_like_a_first_join() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();
    open(SignupPolicy::NoOne);
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::SignupsClosed
    );
}

#[tokio::test]
async fn an_abandoned_rejoin_returns_to_detached_with_its_data() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();
    let again = join_as(&env, "a", None).await.unwrap();
    env.advance(PENDING_SECS);
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&again.tenant_id).state, TenantState::Detached);
    assert!(
        !env.calls().iter().any(|c| c.starts_with("undo ")),
        "the person stays"
    );
    // The rejoin moved the account and data to the new key, so the record names that key.
    assert_eq!(
        row_of(&again.tenant_id).row.device_did,
        Some(again.device_did.clone())
    );
}

// ---- Leave and removal ----------------------------------------------------------------------

#[tokio::test]
async fn while_its_leave_runs_a_tenant_may_only_read() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    let device = row_of(&joined.tenant_id).row.device_did.unwrap();
    assert!(admit_call(&device, "perspective.addLink", false).is_ok());
    leaving().lock().unwrap().insert(joined.tenant_id.clone());
    assert_eq!(
        admit_call(&device, "perspective.addLink", false),
        Err(HostRefusal::NotAdmitted)
    );
    assert_eq!(
        admit_call(&device, "host.leave", false),
        Err(HostRefusal::NotAdmitted),
        "no second leave"
    );
    assert!(admit_call(&device, "perspective.queryLinks", true).is_ok());
    leaving().lock().unwrap().remove(&joined.tenant_id);
}

#[tokio::test]
async fn leave_keep_detaches_and_keeps_the_data_then_ends_the_key() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    let result = leave(&env, &joined.tenant_id, true).await.unwrap();
    assert!(result.kept);
    let calls = env.calls();
    let end = calls.iter().position(|c| c.starts_with("end ")).unwrap();
    let left = calls.iter().position(|c| c.starts_with("leave ")).unwrap();
    assert!(
        left < end,
        "the key and its sessions end last, so the leave call still answers"
    );
    assert!(calls.contains(&format!("leave {} keep=true", joined.tenant_id)));
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Detached);
    assert!(!is_leaving(&joined.tenant_id));
    assert_eq!(
        env.events().last(),
        Some(&HostEvent::TenantLeft {
            tenant_id: joined.tenant_id,
            did_scid: did("a"),
            kept: true,
            cause: "leave".into()
        })
    );
}

/// A leave that stopped before it ended (the data step failed, or the process went down)
/// stays a leave: the record keeps the key name and the keep or delete choice, writes are
/// refused from the record alone, and the sweep finishes it.
#[tokio::test]
async fn a_leave_that_fails_is_finished_by_the_sweep_with_its_choice_and_key() {
    for keep in [true, false] {
        fresh();
        open(SignupPolicy::Anyone);
        let env = FakeEnv::new();
        let joined = active(&env, "a").await;
        let key = row_of(&joined.tenant_id).row.device_key_name.clone();
        assert!(key.is_some());
        *env.fail_leave.lock().unwrap() = true;
        assert!(leave(&env, &joined.tenant_id, keep).await.is_err());

        let stopped = row_of(&joined.tenant_id);
        assert!(
            !matches!(stopped.state, TenantState::Detached | TenantState::Deleted),
            "keep={keep}: a leave that did not finish is not done: {:?}",
            stopped.state
        );
        assert_eq!(
            stopped.row.device_key_name, key,
            "keep={keep}: the key stays"
        );
        assert!(!env.calls().iter().any(|c| c.starts_with("end ")));
        assert!(!is_leaving(&joined.tenant_id));
        let device = joined.device_did.clone();
        assert_eq!(
            admit_call(&device, "perspective.addLink", false),
            Err(HostRefusal::NotAdmitted),
            "keep={keep}: a leaving tenant takes no writes, whatever this process remembers"
        );
        assert!(admit_call(&device, "perspective.queryLinks", true).is_ok());

        *env.fail_leave.lock().unwrap() = false;
        sweep_pending(&env).await.unwrap();
        let done = row_of(&joined.tenant_id);
        assert_eq!(
            done.state,
            if keep {
                TenantState::Detached
            } else {
                TenantState::Deleted
            }
        );
        assert_eq!(done.row.device_key_name, None);
        let calls = env.calls();
        assert!(calls.contains(&format!("leave {} keep={keep}", joined.tenant_id)));
        assert!(
            calls.contains(&format!(
                "end {} {}",
                joined.device_did,
                key.clone().unwrap()
            )),
            "keep={keep}: the sweep ends the key the record kept: {calls:?}"
        );
        assert!(matches!(
            env.events().last(),
            Some(HostEvent::TenantLeft { kept, cause, .. }) if *kept == keep && cause == "leave"
        ));
    }
}

#[tokio::test]
async fn a_leave_whose_key_does_not_end_keeps_its_key_name_until_it_does() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    let key = row_of(&joined.tenant_id).row.device_key_name.clone();
    *env.fail_end.lock().unwrap() = true;
    assert!(leave(&env, &joined.tenant_id, true).await.is_err());
    let stopped = row_of(&joined.tenant_id);
    assert_ne!(stopped.state, TenantState::Detached);
    assert_eq!(stopped.row.device_key_name, key);

    *env.fail_end.lock().unwrap() = false;
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Detached);
    assert!(env
        .calls()
        .contains(&format!("end {} {}", joined.device_did, key.unwrap())));
}

#[tokio::test]
async fn the_sweep_leaves_a_leave_that_is_running_to_its_caller() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    *env.fail_leave.lock().unwrap() = true;
    assert!(leave(&env, &joined.tenant_id, true).await.is_err());
    *env.fail_leave.lock().unwrap() = false;
    leaving().lock().unwrap().insert(joined.tenant_id.clone());
    sweep_pending(&env).await.unwrap();
    assert!(!env.calls().iter().any(|c| c.starts_with("leave ")));
    leaving().lock().unwrap().remove(&joined.tenant_id);
}

/// A join that stopped between making the person and recording its key has no device DID:
/// its time still runs out, and the person goes with it.
#[tokio::test]
async fn a_pending_record_without_a_device_expires_too() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let row = TenantRow {
        id: "t-halfway".into(),
        did_scid: did("a"),
        device_key_name: None,
        device_did: None,
        state: TenantState::Pending.as_str().into(),
        joined_via: JoinRoute::Anyone.json(),
        created_at: T0,
        activated_at: None,
        detached_at: None,
        pending_expires_at: Some(T0 + PENDING_SECS),
        moving_to: None,
    };
    db_backend().insert_tenant(&row).unwrap();
    assert!(sweep_pending(&env).await.unwrap().expired.is_empty());
    env.advance(PENDING_SECS);
    let report = sweep_pending(&env).await.unwrap();
    assert_eq!(report.expired, vec!["t-halfway".to_string()]);
    assert!(tenant("t-halfway").unwrap().is_none());
    assert!(env
        .calls()
        .contains(&"undo t-halfway key=false".to_string()));
}

/// The caller of `host.leave` may go (the request is cancelled) while the leave awaits: the
/// running mark goes with it, and the sweep finishes the leave.
#[tokio::test]
async fn a_leave_whose_future_is_dropped_is_finished_by_the_sweep() {
    use futures::FutureExt;
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    *env.pend_leave.lock().unwrap() = true;
    assert!(leave(&env, &joined.tenant_id, true)
        .now_or_never()
        .is_none());
    assert!(
        !is_leaving(&joined.tenant_id),
        "the dropped leave still runs"
    );

    *env.pend_leave.lock().unwrap() = false;
    let report = sweep_pending(&env).await.unwrap();
    assert_eq!(report.left, vec![joined.tenant_id.clone()]);
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Detached);
}

/// One leave that cannot finish does not stop the sweep: the next row is finished, the failed
/// one stays for the next pass.
#[tokio::test]
async fn a_leave_that_fails_in_the_sweep_does_not_stop_the_others() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    let second = active(&env, "b").await;
    *env.fail_leave.lock().unwrap() = true;
    assert!(leave(&env, &first.tenant_id, true).await.is_err());
    assert!(leave(&env, &second.tenant_id, true).await.is_err());
    *env.fail_leave.lock().unwrap() = false;
    let key_of_first = row_of(&first.tenant_id).row.device_key_name.unwrap();
    *env.fail_end_key.lock().unwrap() = Some(key_of_first);

    let report = sweep_pending(&env).await.unwrap();
    assert_eq!(report.left, vec![second.tenant_id.clone()]);
    assert_eq!(row_of(&second.tenant_id).state, TenantState::Detached);
    assert_eq!(row_of(&first.tenant_id).state, TenantState::LeavingKeep);
    assert!(!is_leaving(&first.tenant_id));

    *env.fail_end_key.lock().unwrap() = None;
    let report = sweep_pending(&env).await.unwrap();
    assert_eq!(report.left, vec![first.tenant_id.clone()]);
}

#[tokio::test]
async fn leave_delete_tombstones_the_record_and_frees_the_identity_for_a_new_join() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    db_backend()
        .count_ai_run(&joined.tenant_id, "2026-11-20")
        .unwrap();
    leave(&env, &joined.tenant_id, false).await.unwrap();
    assert!(env
        .calls()
        .contains(&format!("leave {} keep=false", joined.tenant_id)));
    let gone = row_of(&joined.tenant_id);
    assert_eq!(gone.state, TenantState::Deleted);
    assert_eq!(
        gone.row.did_scid,
        did_hash(&did("a")),
        "only a hash of the identity stays"
    );
    assert_eq!(
        db_backend()
            .ai_runs(&joined.tenant_id, "2026-11-20")
            .unwrap(),
        0
    );
    assert!(live_tenant_of(&did("a")).unwrap().is_none());
    let again = join_as(&env, "a", None).await.unwrap();
    assert!(!again.rejoin);
    assert_ne!(again.tenant_id, joined.tenant_id);
}

#[tokio::test]
async fn only_an_active_or_held_tenant_leaves() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let pending = join_as(&env, "a", None).await.unwrap();
    assert_eq!(
        leave(&env, &pending.tenant_id, true).await.unwrap_err(),
        HostRefusal::NotATenant
    );
    assert_eq!(
        leave(&env, "t-nobody", true).await.unwrap_err(),
        HostRefusal::NotATenant
    );
}

#[tokio::test]
async fn remove_tenant_deletes_a_detached_tenants_data_and_refuses_the_others() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    assert_eq!(
        remove_tenant(&env, &joined.tenant_id).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    leave(&env, &joined.tenant_id, true).await.unwrap();
    assert!(remove_tenant(&env, &joined.tenant_id).await.unwrap());
    assert!(env
        .calls()
        .contains(&format!("leave {} keep=false", joined.tenant_id)));
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Deleted);
    assert_eq!(
        env.events().last(),
        Some(&HostEvent::TenantLeft {
            tenant_id: joined.tenant_id.clone(),
            did_scid: did("a"),
            kept: false,
            cause: "removed".into()
        })
    );
    assert!(!remove_tenant(&env, &joined.tenant_id).await.unwrap());
    assert!(!remove_tenant(&env, "t-nobody").await.unwrap());
}

// ---- A claimed guest ----------------------------------------------------------------------

#[tokio::test]
async fn a_claimed_guest_is_admitted_under_anyone_and_keeps_its_did_as_the_id() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    let admitted = admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    assert_eq!(
        admitted,
        ClaimAdmission::Admitted {
            tenant_id: "did:key:guest-1".into()
        }
    );
    let t = row_of("did:key:guest-1");
    assert_eq!(t.state, TenantState::Active);
    assert_eq!(JoinRoute::of(&t.row).unwrap(), JoinRoute::GuestClaim);
    assert_eq!(t.row.device_did.as_deref(), Some("did:key:guest-1"));
    assert!(env
        .calls()
        .contains(&format!("bind did:key:guest-1 {}", did("g"))));
    assert_eq!(env.events().len(), 1);
}

#[tokio::test]
async fn a_claimed_guest_is_held_when_the_setting_or_the_capacity_does_not_admit_it() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    let held = admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    assert_eq!(
        held,
        ClaimAdmission::HeldOnly {
            tenant_id: "did:key:guest-1".into(),
            reason: HostRefusal::SignupsClosed
        }
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
    assert!(
        env.events().is_empty(),
        "a held guest is not a joined tenant"
    );

    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    env.knows(&did("h"));
    let first = admit_claimed_guest(&env, "did:key:guest-2", &did("h")).await;
    assert!(matches!(first, ClaimAdmission::Admitted { .. }));
    env.knows(&did("i"));
    let full = admit_claimed_guest(&env, "did:key:guest-3", &did("i")).await;
    assert_eq!(
        full,
        ClaimAdmission::HeldOnly {
            tenant_id: "did:key:guest-3".into(),
            reason: HostRefusal::HostFull
        }
    );
}

#[tokio::test]
async fn a_claimed_guest_makes_no_record_for_checks_1_3_and_5() {
    fresh();
    open(SignupPolicy::Anyone);
    let mut off = FakeEnv::new();
    off.multi_user = false;
    off.knows(&did("g"));
    assert_eq!(
        admit_claimed_guest(&off, "did:key:g1", &did("g")).await,
        ClaimAdmission::Refused(HostRefusal::NotAHost)
    );
    let env = FakeEnv::new();
    assert_eq!(
        admit_claimed_guest(&env, "did:key:g1", &did("g")).await,
        ClaimAdmission::Refused(HostRefusal::UnknownIdentity)
    );
    env.knows(&did("g"));
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:g1", &did("g")).await,
        ClaimAdmission::Admitted { .. }
    ));
    assert_eq!(
        admit_claimed_guest(&env, "did:key:g2", &did("g")).await,
        ClaimAdmission::Refused(HostRefusal::AlreadyATenant)
    );
    assert!(tenant("did:key:g2").unwrap().is_none());
}

#[tokio::test]
async fn a_held_tenant_turns_active_on_a_join_that_passes_the_gate_with_no_new_key() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let calls_before = env.calls().len();
    // Still ByInvite and no invite: refused.
    assert_eq!(
        join_from(&env, "g", None, "did:key:guest-1")
            .await
            .unwrap_err(),
        HostRefusal::InviteInvalid
    );
    open(SignupPolicy::Anyone);
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let joined = join_from(&env, "g", None, "did:key:guest-1").await.unwrap();
    assert_eq!(joined.tenant_id, "did:key:guest-1");
    assert_eq!(joined.device_did, "did:key:guest-1");
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Active);
    assert!(
        !env.calls()[calls_before..]
            .iter()
            .any(|c| c.starts_with("make ") || c.starts_with("claim ")),
        "a held record is activated with its key; no offer is claimed"
    );
}

#[tokio::test]
async fn a_held_tenant_with_no_verdict_on_its_key_keeps_its_row_and_its_invite() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    // The log cannot be read: no verdict.
    assert_eq!(
        join_from(&env, "g", Some(&secret), "did:key:guest-1")
            .await
            .unwrap_err(),
        HostRefusal::StoreUnreachable
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
    assert_eq!(
        db_backend().invite(&invite_id).unwrap().unwrap().used_by,
        None
    );
}

#[tokio::test]
async fn a_held_tenant_whose_key_is_gone_detaches_and_rejoins_with_a_new_key() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Gone;
    let joined = join_from(&env, "g", Some(&secret), "did:key:guest-1")
        .await
        .unwrap();
    assert!(joined.rejoin, "the held key is not valid: a new key joins");
    assert_ne!(joined.device_did, "did:key:guest-1");
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Pending);
    assert_eq!(
        db_backend().invite(&invite_id).unwrap().unwrap().used_by,
        Some(joined.tenant_id.clone()),
        "the invite is spent once, by the rejoin"
    );
}

#[tokio::test]
async fn a_handle_of_an_earlier_attempt_expires_when_the_tenant_rejoins() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    *env.standing.lock().unwrap() = KeyStanding::Gone;
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
    let second = join_as(&env, "a", None).await.unwrap();
    assert_eq!(second.tenant_id, first.tenant_id, "a rejoin reuses the id");
    assert_ne!(second.join_handle, first.join_handle);
    assert_eq!(join_status(&second.join_handle).unwrap().state, "pending");
    assert_eq!(
        join_status(&first.join_handle).unwrap().state,
        "expired",
        "the old handle does not report the new attempt"
    );
}

#[tokio::test]
async fn a_join_whose_record_changed_under_it_claims_no_offer_and_ends_only_its_key() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    *env.drop_row_on_make.lock().unwrap() = true;
    assert!(join_as(&env, "a", None).await.is_err());
    let calls = env.calls();
    assert!(
        !calls.iter().any(|c| c.starts_with("claim ")),
        "no offer is claimed for an unrecorded device: {calls:?}"
    );
    assert!(
        !calls.iter().any(|c| c.starts_with("account ")),
        "no person is made for a record that is gone: {calls:?}"
    );
    assert!(
        calls.iter().any(|c| c.starts_with("end did:key:dev1")),
        "the key this attempt made ends: {calls:?}"
    );
}

#[tokio::test]
async fn a_sweep_whose_bind_fails_leaves_the_row_pending_for_the_next_pass() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    *env.fail_bind.lock().unwrap() = true;
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    assert_eq!(
        row_of(&joined.tenant_id).state,
        TenantState::Pending,
        "no Active tenant whose device is not bound"
    );
    *env.fail_bind.lock().unwrap() = false;
    assert_eq!(
        sweep_pending(&env).await.unwrap().activated,
        vec![joined.tenant_id.clone()]
    );
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
}

#[tokio::test]
async fn a_held_join_whose_bind_fails_stays_held_and_keeps_its_invite() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    *env.fail_bind.lock().unwrap() = true;
    assert!(join_from(&env, "g", Some(&secret), "did:key:guest-1")
        .await
        .is_err());
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
    assert_eq!(
        db_backend().invite(&invite_id).unwrap().unwrap().used_by,
        None
    );
    *env.fail_bind.lock().unwrap() = false;
    join_from(&env, "g", Some(&secret), "did:key:guest-1")
        .await
        .unwrap();
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Active);
}

#[tokio::test]
async fn an_invite_that_expires_during_the_key_check_is_not_spent() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let (invite_id, secret, _) = create_invite(&env, "operator", Some(1), None).unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    *env.clock_on_standing.lock().unwrap() = 2 * 86_400;
    assert_eq!(
        join_from(&env, "g", Some(&secret), "did:key:guest-1")
            .await
            .unwrap_err(),
        HostRefusal::InviteInvalid
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
    assert_eq!(
        db_backend().invite(&invite_id).unwrap().unwrap().used_by,
        None
    );
}

#[tokio::test]
async fn a_held_tenant_does_not_take_a_slot_that_filled_during_the_key_check() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("x"));
    env.knows(&did("g"));
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-x", &did("x")).await,
        ClaimAdmission::Admitted { .. }
    ));
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-g", &did("g")).await,
        ClaimAdmission::HeldOnly { .. }
    ));
    // The slot frees; the held tenant joins, and another join takes it during the key check.
    let mut gone = row_of("did:key:guest-x").row;
    gone.state = "detached".into();
    assert!(db_backend()
        .transition_tenant("did:key:guest-x", &["active"], &gone)
        .unwrap());
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    *env.fill_on_standing.lock().unwrap() = Some(TenantRow {
        id: "t-filler".into(),
        did_scid: did("filler"),
        device_key_name: Some("k".into()),
        device_did: Some("did:key:filler".into()),
        state: "active".into(),
        joined_via: JoinRoute::Anyone.json(),
        created_at: T0,
        activated_at: Some(T0),
        detached_at: None,
        pending_expires_at: None,
        moving_to: None,
    });
    assert_eq!(
        join_from(&env, "g", None, "did:key:guest-g")
            .await
            .unwrap_err(),
        HostRefusal::HostFull
    );
    assert_eq!(row_of("did:key:guest-g").state, TenantState::Held);
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 1);
}

#[tokio::test]
async fn a_key_verdict_for_an_earlier_attempt_does_not_activate_a_newer_one() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    *env.rekey_on_standing.lock().unwrap() =
        Some((joined.tenant_id.clone(), "did:key:newer".to_string()));
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Pending);
    assert_eq!(
        row_of(&joined.tenant_id).row.device_did.as_deref(),
        Some("did:key:newer")
    );
}

#[tokio::test]
async fn one_rows_failed_cleanup_does_not_stop_the_sweep_of_the_others() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    env.knows(&did("b"));
    let a = join_as(&env, "a", None).await.unwrap();
    // A sorts first (it is older), so a sweep that stopped at its error would miss B.
    env.advance(1);
    let b = join_as(&env, "b", None).await.unwrap();
    env.advance(PENDING_SECS);
    assert_eq!(
        live_tenants().unwrap()[0].row.id,
        a.tenant_id,
        "the failing row sorts first"
    );
    *env.fail_undo.lock().unwrap() = Some(a.tenant_id.clone());
    let report = sweep_pending(&env).await.unwrap();
    assert_eq!(report.expired, vec![b.tenant_id.clone()]);
    assert_eq!(
        row_of(&a.tenant_id).state,
        TenantState::Pending,
        "the failed row stays for the next pass"
    );
    *env.fail_undo.lock().unwrap() = None;
    assert_eq!(
        sweep_pending(&env).await.unwrap().expired,
        vec![a.tenant_id.clone()]
    );
}

// ---- Invites ------------------------------------------------------------------------------

#[test]
fn a_host_keeps_at_most_a_hundred_open_invites() {
    fresh();
    let env = FakeEnv::new();
    for _ in 0..MAX_OPEN_INVITES {
        create_invite(&env, "operator", None, None).unwrap();
    }
    assert!(create_invite(&env, "operator", None, None).is_err());
    let first = list_invites().unwrap().remove(0);
    revoke_invite(&first.id).unwrap();
    assert!(create_invite(&env, "operator", None, None).is_ok());
}

#[test]
fn an_invite_stores_only_the_hash_of_its_secret_and_expires_in_one_to_thirty_days() {
    fresh();
    let env = FakeEnv::new();
    let (id, secret, expires_at) =
        create_invite(&env, "operator", Some(30), Some("for Sam".into())).unwrap();
    let row = db_backend().invite(&id).unwrap().unwrap();
    assert_eq!(row.expires_at, T0 + 30 * 86_400);
    assert_eq!(
        expires_at, row.expires_at,
        "the answer carries the stored expiry"
    );
    assert_eq!(row.secret_hash, secret_hash(&secret).unwrap());
    assert_ne!(row.secret_hash, secret.as_bytes());
    assert!(create_invite(&env, "operator", Some(0), None).is_err());
    assert!(create_invite(&env, "operator", Some(31), None).is_err());
}

#[test]
fn the_rate_limiter_forgets_calls_that_left_the_window() {
    let limiter = RateLimiter::new(2, 10);
    limiter.check("a", 100).unwrap();
    limiter.check("a", 105).unwrap();
    assert_eq!(
        limiter.check("a", 106).unwrap_err(),
        HostRefusal::RateLimited {
            retry_after_secs: 4
        }
    );
    limiter.check("a", 110).unwrap();
}

#[test]
fn every_refusal_has_its_code_and_status() {
    let table = [
        (HostRefusal::NotAHost, "not-a-host", 404),
        (HostRefusal::SignupsClosed, "signups-closed", 403),
        (HostRefusal::InviteInvalid, "invite-invalid", 403),
        (HostRefusal::AlreadyATenant, "already-a-tenant", 409),
        (HostRefusal::HostFull, "host-full", 503),
        (HostRefusal::UnknownIdentity, "unknown-identity", 404),
        (HostRefusal::OfferInvalid, "offer-invalid", 400),
        (
            HostRefusal::RateLimited {
                retry_after_secs: 7,
            },
            "rate-limited",
            429,
        ),
        (HostRefusal::StoreUnreachable, "store-unreachable", 503),
        (HostRefusal::PinnedByConfig, "pinned-by-config", 409),
        (HostRefusal::NotAdmitted, "not-admitted", 403),
        (HostRefusal::NotATenant, "not-a-tenant", 403),
        (
            HostRefusal::KeepDataUnavailable,
            "keep-data-unavailable",
            409,
        ),
    ];
    for (refusal, code, status) in table {
        assert_eq!(refusal.code(), code);
        assert_eq!(refusal.status(), status);
        assert!(refusal.to_string().starts_with(&format!("{code}: ")));
        let rpc: crate::api::ws_handler::WsRpcError = refusal.into();
        assert_eq!(rpc.code, status);
    }
    let limited: crate::api::ws_handler::WsRpcError = HostRefusal::RateLimited {
        retry_after_secs: 7,
    }
    .into();
    assert_eq!(limited.data, Some(serde_json::json!({ "retryAfter": 7 })));
}

// ---- An open `host.join` changes no record on the DID alone (Data's review 6413946616) ----

#[tokio::test]
async fn a_held_record_does_not_change_on_a_join_from_anyone_but_its_device() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    open(SignupPolicy::Anyone);
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let calls_before = env.calls().len();
    // No session, and a session of another agent: neither is the held device.
    assert_eq!(
        join_as(&env, "g", None).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(
        join_from(&env, "g", None, "did:key:stranger")
            .await
            .unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
    assert_eq!(env.calls().len(), calls_before, "nothing was asked or made");
    assert!(env.events().is_empty());
}

#[tokio::test]
async fn a_held_record_does_not_change_on_an_offer_that_names_another_identity() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    open(SignupPolicy::Anyone);
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let mut wrong = request("g", None);
    wrong.offer = offer_for("x");
    assert_eq!(
        join(
            &env,
            &RateLimiter::new(9, 9),
            "p",
            wrong,
            Some("did:key:guest-1")
        )
        .await
        .unwrap_err(),
        HostRefusal::OfferInvalid
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
}

#[tokio::test]
async fn a_replayed_offer_does_not_drop_a_pending_join() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let first = join_as(&env, "a", None).await.unwrap();
    // The same offer again, without the handle: someone else's replay.
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
    assert_eq!(join_status(&first.join_handle).unwrap().state, "pending");
    assert!(!env
        .calls()
        .iter()
        .any(|c| c.starts_with(&format!("undo {}", first.tenant_id))));
    // A wrong handle is no better.
    assert_eq!(
        join_again(&env, "a", None, "not-the-handle")
            .await
            .unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
}

#[tokio::test]
async fn an_expired_pending_join_is_replaced_without_its_handle() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let first = join_as(&env, "a", None).await.unwrap();
    env.advance(PENDING_SECS + 1);
    *env.claim.lock().unwrap() = Ok(ClaimFacts {
        is_node: true,
        expires: T0 + 3 * PENDING_SECS,
    });
    let second = join_as(&env, "a", None).await.unwrap();
    assert_ne!(first.tenant_id, second.tenant_id);
    assert!(tenant(&first.tenant_id).unwrap().is_none());
}

// ---- Email sign-up and host.join admit the same people (Data's review 6413946616) ----

#[tokio::test]
async fn an_email_sign_up_passes_the_setting_host_join_checks() {
    fresh();
    open(SignupPolicy::NoOne);
    assert_eq!(admit_email_signup(), Err(HostRefusal::SignupsClosed));
    open(SignupPolicy::ByInvite);
    assert_eq!(admit_email_signup(), Err(HostRefusal::SignupsClosed));
    open(SignupPolicy::Anyone);
    assert_eq!(admit_email_signup(), Ok(()));
}

#[tokio::test]
async fn an_email_sign_up_counts_against_the_cap_both_ways() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    admit_email_signup().unwrap();
    record_email_tenant(&env, "did:key:email-1").unwrap();
    assert_eq!(
        row_of_device("did:key:email-1").state,
        TenantState::Active,
        "an email sign-up has a tenant record"
    );
    // The host is full now, for a second sign-up and for host.join.
    assert_eq!(admit_email_signup(), Err(HostRefusal::HostFull));
    env.knows(&did("a"));
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::HostFull
    );
    // And a host.join tenant fills it for email.
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    env.knows(&did("b"));
    join_as(&env, "b", None).await.unwrap();
    assert_eq!(admit_email_signup(), Err(HostRefusal::HostFull));
}

#[tokio::test]
async fn an_email_tenant_is_admitted_as_a_tenant_and_the_sweep_leaves_it_alone() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    record_email_tenant(&env, "did:key:email-1").unwrap();
    assert_eq!(
        admit_call("did:key:email-1", "perspective.add", false),
        Ok(())
    );
    // It has no key log: the full sweep does not ask the store and does not detach it.
    *env.standing.lock().unwrap() = KeyStanding::Gone;
    assert_eq!(sweep(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of_device("did:key:email-1").state, TenantState::Active);
}

fn row_of_device(device: &str) -> Tenant {
    live_tenant_of_device(device).unwrap().unwrap()
}

// ---- The leave of an email tenant ------------------------------------------------------------

#[tokio::test]
async fn an_email_tenants_leave_ends_its_key_and_deletes_its_account() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    record_email_tenant(&env, "did:key:email-9").unwrap();
    let id = row_of_device("did:key:email-9").row.id;
    assert_eq!(
        row_of(&id).row.device_key_name.as_deref(),
        Some("guest-did:key:email-9"),
        "the record names the account's wallet key"
    );

    // Kept data has no way back for an account with no key log: refused before any change.
    assert_eq!(
        leave(&env, &id, true).await.unwrap_err(),
        HostRefusal::KeepDataUnavailable
    );
    assert_eq!(row_of(&id).state, TenantState::Active);
    assert!(env.calls().is_empty(), "{:?}", env.calls());

    leave(&env, &id, false).await.unwrap();
    assert!(env
        .calls()
        .contains(&"end did:key:email-9 guest-did:key:email-9".to_string()));
    assert!(env.calls().contains(&format!("leave {id} keep=false")));
    assert_eq!(row_of(&id).state, TenantState::Deleted);
}

// ---- The email sign-up as one step ------------------------------------------------------------

/// The record of an email sign-up, written alone (the sign-up writes it with its login).
fn record_email_tenant(env: &FakeEnv, did: &str) -> Result<String, HostRefusal> {
    let row = email_tenant_row(env, did)?;
    db_backend().insert_tenant(&row).map_err(db_err)?;
    Ok(row.id)
}

/// What `create_local_user` does with the record `record` answered: the record and the login of
/// the account `did`, written in one transaction.
fn write_login(did: &str, record: Option<TenantRow>) -> Result<(), String> {
    match record {
        Some(row) => db_backend()
            .add_user_with_tenant(&row, did, &format!("{did}@example.org"), "hash")
            .map(|_| ())
            .map_err(|e| e.to_string()),
        None => Ok(()),
    }
}

/// [`sign_up_email_tenant`] with a `create` that makes the account `did` as `create_local_user`
/// does: the key, then `record`, then the login with the record (counted in `logins`).
fn sign_up(
    env: &FakeEnv,
    operator: bool,
    did: &str,
    published: &std::sync::atomic::AtomicU32,
    logins: &std::sync::atomic::AtomicU32,
) -> Result<String, HostRefusal> {
    tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(sign_up_email_tenant(
            env,
            operator,
            || {
                // The key and the password hash: made before the admission lock is taken.
                std::thread::sleep(std::time::Duration::from_millis(30));
                Ok((did.to_string(), ()))
            },
            |(), record| {
                assert!(ADMISSION.try_lock().is_err(), "written without the lock");
                write_login(did, record(did)?)?;
                logins.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                Ok((did.to_string(), ()))
            },
            |_, _| {
                published.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            },
        ))
}

#[test]
fn concurrent_email_sign_ups_do_not_overshoot_the_cap() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(2),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    let published = std::sync::atomic::AtomicU32::new(0);
    let logins = std::sync::atomic::AtomicU32::new(0);
    let answers: Vec<_> = std::thread::scope(|s| {
        let spawned: Vec<_> = (0..6)
            .map(|i| {
                let (env, published, logins) = (&env, &published, &logins);
                s.spawn(move || {
                    sign_up(
                        env,
                        false,
                        &format!("did:key:email-c{i}"),
                        published,
                        logins,
                    )
                })
            })
            .collect();
        spawned.into_iter().map(|h| h.join().unwrap()).collect()
    });
    assert_eq!(
        answers.iter().filter(|a| a.is_ok()).count(),
        2,
        "{answers:?}"
    );
    assert!(answers
        .iter()
        .filter_map(|a| a.as_ref().err())
        .all(|e| *e == HostRefusal::HostFull));
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 2);
    assert_eq!(published.load(std::sync::atomic::Ordering::SeqCst), 2);
}

#[test]
fn the_operator_adds_an_email_account_on_a_full_host() {
    fresh();
    open(SignupPolicy::NoOne);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    let published = std::sync::atomic::AtomicU32::new(0);
    let logins = std::sync::atomic::AtomicU32::new(0);
    sign_up(&env, true, "did:key:email-op1", &published, &logins).unwrap();
    sign_up(&env, true, "did:key:email-op2", &published, &logins).unwrap();
    assert_eq!(
        sign_up(&env, false, "did:key:email-op3", &published, &logins).unwrap_err(),
        HostRefusal::SignupsClosed
    );
    assert_eq!(published.load(std::sync::atomic::Ordering::SeqCst), 2);
}

#[test]
fn a_sign_up_whose_record_fails_takes_the_account_and_its_key_out_and_publishes_nothing() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    // A live record of this identity exists already: the new record cannot be written.
    db_backend()
        .insert_tenant(&TenantRow {
            id: "t-taken".into(),
            did_scid: "did:key:email-dup".into(),
            device_key_name: None,
            device_did: None,
            state: TenantState::Active.as_str().into(),
            joined_via: JoinRoute::Anyone.json(),
            created_at: T0,
            activated_at: Some(T0),
            detached_at: None,
            pending_expires_at: None,
            moving_to: None,
        })
        .unwrap();
    let published = std::sync::atomic::AtomicU32::new(0);
    let logins = std::sync::atomic::AtomicU32::new(0);
    assert_eq!(
        sign_up(&env, false, "did:key:email-dup", &published, &logins).unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(
        logins.load(std::sync::atomic::Ordering::SeqCst),
        0,
        "no login is written for an account without its record"
    );
    assert!(
        env.calls()
            .contains(&"undo did:key:email-dup key=true".to_string()),
        "{:?}",
        env.calls()
    );
    assert_eq!(published.load(std::sync::atomic::Ordering::SeqCst), 0);
}

#[test]
fn a_sign_up_whose_cleanup_fails_too_leaves_no_account_to_sign_in_to() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    db_backend()
        .insert_tenant(&TenantRow {
            id: "t-taken".into(),
            did_scid: "did:key:email-stuck".into(),
            device_key_name: None,
            device_did: None,
            state: TenantState::Active.as_str().into(),
            joined_via: JoinRoute::Anyone.json(),
            created_at: T0,
            activated_at: Some(T0),
            detached_at: None,
            pending_expires_at: None,
            moving_to: None,
        })
        .unwrap();
    // Taking the key back out fails as well.
    *env.fail_undo.lock().unwrap() = Some("did:key:email-stuck".into());
    let published = std::sync::atomic::AtomicU32::new(0);
    let logins = std::sync::atomic::AtomicU32::new(0);
    assert_eq!(
        sign_up(&env, false, "did:key:email-stuck", &published, &logins).unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(
        logins.load(std::sync::atomic::Ordering::SeqCst),
        0,
        "the login is written only after the record"
    );
    assert_eq!(published.load(std::sync::atomic::Ordering::SeqCst), 0);
}

// ---- A rejoin moves nothing before the offer is claimed ---------------------------------------

#[tokio::test]
async fn a_rejoin_whose_offer_fails_the_claim_moves_no_account() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();

    *env.claim.lock().unwrap() = Err(HostRefusal::OfferInvalid);
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::OfferInvalid
    );
    assert!(
        !env.calls().iter().any(|c| c.starts_with("move ")),
        "nothing moved: {:?}",
        env.calls()
    );
    // The record is back, owning the account of the key it had.
    let back = row_of(&first.tenant_id);
    assert_eq!(back.state, TenantState::Detached);
    assert_eq!(
        back.row.device_did.as_deref(),
        Some(first.device_did.as_str())
    );
    assert!(env.holds_account(&first.device_did).unwrap());
}

#[tokio::test]
async fn a_rejoin_whose_move_fails_ends_the_new_key_and_keeps_the_old_account() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();

    *env.fail_move.lock().unwrap() = true;
    assert!(join_as(&env, "a", None).await.is_err());
    let back = row_of(&first.tenant_id);
    assert_eq!(back.state, TenantState::Detached);
    assert_eq!(
        back.row.device_did.as_deref(),
        Some(first.device_did.as_str())
    );
    assert!(env
        .calls()
        .iter()
        .any(|c| c.starts_with("end did:key:dev2")));
}

#[tokio::test]
async fn a_rejoin_that_loses_its_reservation_moves_no_account() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();

    // The record is removed while the new key is made (a concurrent removal).
    *env.drop_row_on_make.lock().unwrap() = true;
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert!(
        !env.calls().iter().any(|c| c.starts_with("move ")),
        "nothing moved: {:?}",
        env.calls()
    );
    assert!(env
        .calls()
        .iter()
        .any(|c| c.starts_with("end did:key:dev2")));
    assert!(env.holds_account(&first.device_did).unwrap());
}

// ---- A removal is not raced by a rejoin ---------------------------------------------------------

#[tokio::test]
async fn a_removal_starts_with_a_durable_state_and_a_rejoin_that_came_first_stops_it() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();

    // A removal that stops in its data step leaves the record `leaving_delete`: no rejoin can
    // take it, and the sweep finishes the removal.
    *env.fail_leave.lock().unwrap() = true;
    assert!(remove_tenant(&env, &first.tenant_id).await.is_err());
    assert_eq!(row_of(&first.tenant_id).state, TenantState::LeavingDelete);
    assert_eq!(
        join_as(&env, "a", None).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    *env.fail_leave.lock().unwrap() = false;
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Deleted);

    // A rejoin that moved the record to `pending` first: the removal touches no data.
    let env = FakeEnv::new();
    let first = active(&env, "b").await;
    leave(&env, &first.tenant_id, true).await.unwrap();
    join_as(&env, "b", None).await.unwrap();
    assert_eq!(
        remove_tenant(&env, &first.tenant_id).await.unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert!(!env
        .calls()
        .iter()
        .any(|c| c.starts_with(&format!("leave {} keep=false", first.tenant_id))));
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
}

#[tokio::test]
async fn the_tombstone_needs_a_record_whose_deletion_started() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    assert!(!db_backend()
        .tombstone_tenant(&joined.tenant_id, "hash", T0)
        .unwrap());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
}

// ---- A held guest promotes itself with host.join ----------------------------------------------

#[tokio::test]
async fn a_held_device_may_call_host_join_but_a_leaving_one_may_not() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    assert_eq!(
        admit_call("did:key:guest-1", "host.join", false),
        Ok(()),
        "the held device's own join is the way to be promoted"
    );
    assert_eq!(
        admit_call("did:key:guest-1", "perspective.add", false),
        Err(HostRefusal::NotAdmitted)
    );
    // Promoted through the join the call admitted.
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let (_, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    join_from(&env, "g", Some(&secret), "did:key:guest-1")
        .await
        .unwrap();
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Active);

    // A record whose leave stopped half way admits nothing but reads, `host.join` included.
    env.knows(&did("h"));
    admit_claimed_guest(&env, "did:key:guest-2", &did("h")).await;
    *env.fail_leave.lock().unwrap() = true;
    assert!(leave(&env, "did:key:guest-2", true).await.is_err());
    assert_eq!(row_of("did:key:guest-2").state, TenantState::LeavingKeep);
    assert_eq!(
        admit_call("did:key:guest-2", "host.join", false),
        Err(HostRefusal::NotAdmitted)
    );
}

// ---- An activation is for the attempt it was decided on ------------------------------------------

#[tokio::test]
async fn a_pending_row_that_a_retry_replaced_during_the_bind_is_not_activated() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    // A retry gives the row a new device while the sweep binds the old one.
    let id = joined.tenant_id.clone();
    *env.on_bind.lock().unwrap() = Some(Box::new(move || {
        let mut row = row_of(&id).row;
        row.device_did = Some("did:key:retry".into());
        assert!(db_backend()
            .transition_tenant(&id, &["pending"], &row)
            .unwrap());
    }));
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    let now = row_of(&joined.tenant_id);
    assert_eq!(now.state, TenantState::Pending, "the retry's row stays");
    assert_eq!(now.row.device_did.as_deref(), Some("did:key:retry"));
    assert!(
        env.calls()
            .contains(&format!("unbind {}", joined.device_did)),
        "the bind of the replaced attempt is undone: {:?}",
        env.calls()
    );
    assert!(env.events().is_empty(), "no tenant joined");
}

#[tokio::test]
async fn the_device_is_bound_while_the_row_is_pending_and_the_write_follows() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let at_bind = std::sync::Arc::new(Mutex::new(None));
    let (id, seen) = (joined.tenant_id.clone(), at_bind.clone());
    *env.on_bind.lock().unwrap() = Some(Box::new(move || {
        *seen.lock().unwrap() = Some(row_of(&id).state);
    }));
    assert_eq!(
        sweep_pending(&env).await.unwrap().activated,
        vec![joined.tenant_id.clone()]
    );
    assert_eq!(
        *at_bind.lock().unwrap(),
        Some(TenantState::Pending),
        "the bind comes before the row turns Active"
    );
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    assert!(
        !env.calls().iter().any(|c| c.starts_with("unbind ")),
        "{:?}",
        env.calls()
    );
}

#[tokio::test]
async fn a_held_promotion_that_loses_its_row_spends_no_invite_and_unbinds_nothing() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await;
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    // The record leaves `held` while the promotion binds the device.
    *env.on_bind.lock().unwrap() = Some(Box::new(|| {
        let mut row = row_of("did:key:guest-1").row;
        row.state = TenantState::Detached.as_str().into();
        assert!(db_backend()
            .transition_tenant("did:key:guest-1", &["held"], &row)
            .unwrap());
    }));
    assert_eq!(
        join_from(&env, "g", Some(&secret), "did:key:guest-1")
            .await
            .unwrap_err(),
        HostRefusal::AlreadyATenant
    );
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Detached);
    assert_eq!(
        db_backend().invite(&invite_id).unwrap().unwrap().used_by,
        None,
        "the invite is spent with the promotion or not at all"
    );
    assert!(
        !env.calls().iter().any(|c| c.starts_with("unbind ")),
        "a held device was bound when it was claimed: {:?}",
        env.calls()
    );
}

// ---- A move of kept data is finished or reversed ----------------------------------------------------

/// A tenant `a` that left keeping its data, so a join of `a` is a rejoin: the old key
/// `did:key:dev1` holds the account, and the rejoin makes `did:key:dev2`.
async fn kept_tenant(env: &FakeEnv) -> JoinResult {
    let first = active(env, "a").await;
    leave(env, &first.tenant_id, true).await.unwrap();
    first
}

#[tokio::test]
async fn a_rejoin_whose_move_stops_part_way_gives_the_data_back_to_the_old_key() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;

    *env.partial_move.lock().unwrap() = true;
    assert!(join_as(&env, "a", None).await.is_err());
    let back = row_of(&first.tenant_id);
    assert_eq!(back.state, TenantState::Detached);
    assert_eq!(
        back.row.device_did.as_deref(),
        Some(first.device_did.as_str()),
        "the record names the key that owns the data again"
    );
    assert_eq!(back.row.moving_to, None);
    assert!(env.holds_account(&first.device_did).unwrap());
    assert!(!env.holds_account("did:key:dev2").unwrap());
    assert!(
        env.calls()
            .contains(&"move did:key:dev2 did:key:dev1".to_string()),
        "the part that moved goes back: {:?}",
        env.calls()
    );
}

#[tokio::test]
async fn a_move_back_that_fails_leaves_the_marker_and_the_sweep_finishes_it() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;

    *env.partial_move.lock().unwrap() = true;
    *env.fail_move_back.lock().unwrap() = true;
    assert!(join_as(&env, "a", None).await.is_err());
    let stuck = row_of(&first.tenant_id);
    assert_eq!(
        stuck.state,
        TenantState::Pending,
        "the record is not given up"
    );
    assert_eq!(stuck.row.moving_to.as_deref(), Some("did:key:dev2"));

    // Valid key, move outstanding: the row does not turn Active.
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);

    // The move back works again, and the pass at the expiry finishes it.
    *env.fail_move_back.lock().unwrap() = false;
    *env.partial_move.lock().unwrap() = false;
    env.advance(PENDING_SECS + 1);
    assert_eq!(
        sweep_pending(&env).await.unwrap().expired,
        vec![first.tenant_id.clone()]
    );
    let back = row_of(&first.tenant_id);
    assert_eq!(back.state, TenantState::Detached);
    assert_eq!(
        back.row.device_did.as_deref(),
        Some(first.device_did.as_str())
    );
    assert_eq!(back.row.moving_to, None);
    assert!(env.holds_account(&first.device_did).unwrap());
}

#[tokio::test]
async fn a_rejoin_whose_move_never_answers_is_not_activated_and_is_reversed_at_its_expiry() {
    use futures::FutureExt;
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;

    *env.pend_move.lock().unwrap() = true;
    // The join is stopped at the move (the process ends there): the record carries the target.
    assert!(join_as(&env, "a", None).now_or_never().is_none());
    let stuck = row_of(&first.tenant_id);
    assert_eq!(stuck.state, TenantState::Pending);
    assert_eq!(stuck.row.moving_to.as_deref(), Some("did:key:dev2"));

    *env.standing.lock().unwrap() = KeyStanding::Valid;
    assert_eq!(
        sweep_pending(&env).await.unwrap(),
        SweepReport::default(),
        "no Active tenant while the data may be in two places"
    );
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);

    *env.pend_move.lock().unwrap() = false;
    env.advance(PENDING_SECS + 1);
    assert_eq!(
        sweep_pending(&env).await.unwrap().expired,
        vec![first.tenant_id.clone()]
    );
    let back = row_of(&first.tenant_id);
    assert_eq!(back.state, TenantState::Detached);
    assert_eq!(
        back.row.device_did.as_deref(),
        Some(first.device_did.as_str())
    );
    assert!(env.holds_account(&first.device_did).unwrap());
}

#[tokio::test]
async fn a_rejoin_that_finishes_its_move_clears_the_marker_and_may_activate() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;
    let joined = join_as(&env, "a", None).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).row.moving_to, None);
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    assert_eq!(
        sweep_pending(&env).await.unwrap().activated,
        vec![joined.tenant_id]
    );
}

// ---- The last slot --------------------------------------------------------------------------------

/// An email sign-up and a `host.join` that race for the last slot: exactly one gets it.
#[test]
fn an_email_sign_up_and_a_join_that_race_for_the_last_slot_leave_exactly_one_winner() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("racer"));
    let start = std::sync::Barrier::new(2);
    let (email, joined) = std::thread::scope(|s| {
        let email = s.spawn(|| {
            start.wait();
            tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap()
                .block_on(sign_up_email_tenant(
                    &env,
                    false,
                    || Ok(("did:key:email-racer".to_string(), ())),
                    |(), record| {
                        write_login("did:key:email-racer", record("did:key:email-racer")?)?;
                        Ok(("did:key:email-racer".to_string(), ()))
                    },
                    |_, _| {},
                ))
        });
        let join = s.spawn(|| {
            start.wait();
            tokio::runtime::Builder::new_current_thread()
                .build()
                .unwrap()
                .block_on(join_as(&env, "racer", None))
        });
        (email.join().unwrap(), join.join().unwrap())
    });
    assert_eq!(
        email.is_ok() as u32 + joined.is_ok() as u32,
        1,
        "{email:?} {joined:?}"
    );
    let refusal = match (email, joined) {
        (Ok(_), Err(e)) => e,
        (Err(e), Ok(_)) => e,
        both => panic!("exactly one wins: {both:?}"),
    };
    assert_eq!(refusal, HostRefusal::HostFull);
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 1);
}

// ---- Review of PR 1759: what an abandoned or failed attempt leaves behind ----------------------

#[tokio::test]
async fn an_abandoned_rejoin_releases_only_the_invite_it_reserved() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (first_invite, first_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let (again_invite, again_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let first = join_as(&env, "a", Some(&first_secret)).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(&env).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Unknown;
    leave(&env, &first.tenant_id, true).await.unwrap();

    // The rejoin reuses the tenant id and reserves a second invite.
    let again = join_as(&env, "a", Some(&again_secret)).await.unwrap();
    assert_eq!(again.tenant_id, first.tenant_id);
    assert_eq!(
        db_backend().invite(&again_invite).unwrap().unwrap().used_by,
        Some(first.tenant_id.clone())
    );
    env.advance(PENDING_SECS);
    sweep(&env).await.unwrap();

    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
    assert_eq!(
        db_backend().invite(&again_invite).unwrap().unwrap().used_by,
        None,
        "the abandoned attempt gives its own invite back"
    );
    assert_eq!(
        db_backend().invite(&first_invite).unwrap().unwrap().used_by,
        Some(first.tenant_id.clone()),
        "the invite the first admission spent stays spent"
    );
}

#[tokio::test]
async fn a_pending_rejoin_retry_accepts_only_the_invite_its_attempt_reserved() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (first_invite, first_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let (again_invite, again_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let first = join_as(&env, "a", Some(&first_secret)).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(&env).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Unknown;
    leave(&env, &first.tenant_id, true).await.unwrap();

    let again = join_as(&env, "a", Some(&again_secret)).await.unwrap();
    // The retry names the invite the first admission spent: the rejoin's id spent it, and it is
    // not the one this attempt reserved.
    assert!(matches!(
        join_again(&env, "a", Some(&first_secret), &again.join_handle).await,
        Err(HostRefusal::InviteInvalid)
    ));
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
    assert_eq!(
        db_backend().invite(&again_invite).unwrap().unwrap().used_by,
        Some(first.tenant_id.clone()),
        "the refused retry leaves the attempt and its invite as they were"
    );
    assert_eq!(
        db_backend().invite(&first_invite).unwrap().unwrap().used_by,
        Some(first.tenant_id.clone())
    );

    // The invite the attempt reserved is accepted.
    assert!(
        join_again(&env, "a", Some(&again_secret), &again.join_handle)
            .await
            .is_ok()
    );
}

#[tokio::test]
async fn a_rejoin_names_its_invite_only_in_the_write_that_spends_it() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (first_invite, first_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let (again_invite, again_secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let first = join_as(&env, "a", Some(&first_secret)).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    sweep(&env).await.unwrap();
    *env.standing.lock().unwrap() = KeyStanding::Unknown;
    leave(&env, &first.tenant_id, true).await.unwrap();

    // The invite is spent by another before the rejoin reaches it.
    assert!(db_backend()
        .spend_invite(&again_invite, "t-other", env.now())
        .unwrap());
    assert!(matches!(
        join_as(&env, "a", Some(&again_secret)).await,
        Err(HostRefusal::InviteInvalid)
    ));
    // The record never named it, so no later undo gives it back to the one that holds it.
    assert_eq!(
        db_backend().invite(&again_invite).unwrap().unwrap().used_by,
        Some("t-other".to_string())
    );
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
    assert_eq!(
        db_backend().invite(&first_invite).unwrap().unwrap().used_by,
        Some(first.tenant_id.clone())
    );
}

#[tokio::test]
async fn the_reversal_waits_while_the_move_forward_runs() {
    use futures::FutureExt;
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;

    *env.pend_move.lock().unwrap() = true;
    let mut forward = Box::pin(join_as(&env, "a", None));
    assert!((&mut forward).now_or_never().is_none());
    env.advance(PENDING_SECS + 1);
    // The join still runs its move: the pass at the expiry must not start the move back.
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
    // The device the move finishes with is untouched: not ended, and the row still names it.
    assert!(
        !env.calls()
            .iter()
            .any(|c| c.starts_with("end did:key:dev2")),
        "{:?}",
        env.calls()
    );
    assert_eq!(
        row_of(&first.tenant_id).row.device_did.as_deref(),
        Some("did:key:dev2")
    );
    assert!(
        !env.calls()
            .iter()
            .any(|c| *c == format!("move did:key:dev2 {}", first.device_did)),
        "{:?}",
        env.calls()
    );

    // The join is over: the next pass reverses.
    drop(forward);
    *env.pend_move.lock().unwrap() = false;
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
}

/// A rejoin reuses the tenant id. An old attempt that is abandoned after a newer rejoin took
/// the record changes nothing, and the newer attempt's handle still answers its state.
#[tokio::test]
async fn abandoning_an_old_attempt_leaves_the_handle_of_a_newer_rejoin() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;
    let old = join_as(&env, "a", None).await.unwrap();
    let old_row = row_of(&first.tenant_id).row;
    env.advance(PENDING_SECS + 1);
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
    // The offer of the newer attempt is still valid at the later time.
    if let Ok(facts) = env.claim.lock().unwrap().as_mut() {
        facts.expires = T0 + 10 * PENDING_SECS;
    }
    let newer = join_as(&env, "a", None).await.unwrap();
    assert_eq!(newer.tenant_id, old.tenant_id);
    assert_eq!(join_status(&newer.join_handle).unwrap().state, "pending");

    abandon(&env, &old_row).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Pending);
    assert_eq!(join_status(&newer.join_handle).unwrap().state, "pending");
}

#[tokio::test]
async fn an_abandon_that_ends_its_attempt_leaves_a_handle_published_after_its_write() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;
    let old = join_as(&env, "a", None).await.unwrap();
    let old_row = row_of(&first.tenant_id).row;
    // A newer attempt of the same tenant, with another device, has its handle when the old
    // abandon ends handles (it can publish it between the abandon's write and that step).
    let newer = new_handle(&old.tenant_id, Some("did:key:newer-device"));
    abandon(&env, &old_row).await.unwrap();
    assert_eq!(join_status(&old.join_handle).unwrap().state, "expired");
    assert!(handles().lock().unwrap().contains_key(&newer));
}

#[tokio::test]
async fn an_abandon_from_a_read_taken_before_the_move_finished_changes_nothing() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = kept_tenant(&env).await;
    let again = join_as(&env, "a", None).await.unwrap();
    // The sweep read the record while the move still ran, then the join cleared the marker and
    // let the mark go.
    let done = row_of(&again.tenant_id).row;
    assert_eq!(done.moving_to, None);
    let read = TenantRow {
        moving_to: Some(again.device_did.clone()),
        ..done.clone()
    };
    env.advance(PENDING_SECS);
    assert!(!abandon(&env, &read).await.unwrap());
    assert_eq!(row_of(&again.tenant_id).row, done);
    assert!(!env
        .calls()
        .iter()
        .any(|c| c.starts_with(&format!("end {}", again.device_did))
            || *c == format!("move {} {}", again.device_did, first.device_did)));
}

#[tokio::test]
async fn an_abandon_and_an_activation_of_one_record_do_not_interleave() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let joined = join_as(&env, "a", None).await.unwrap();
    let read = row_of(&joined.tenant_id).row;

    // While an abandon holds the tenant's mark, the sweep leaves the record for the next pass.
    *env.standing.lock().unwrap() = KeyStanding::Valid;
    let held = begin_leaving(&joined.tenant_id).unwrap();
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Pending);
    drop(held);

    // An abandon from a read taken before the activation changes nothing and ends no device.
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    assert!(!abandon(&env, &read).await.unwrap());
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
    assert!(
        !env.calls()
            .iter()
            .any(|c| c.starts_with("undo ") || c.starts_with("end ")),
        "{:?}",
        env.calls()
    );
}

#[tokio::test]
async fn a_first_join_whose_account_is_not_made_removes_its_record_and_its_key() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    *env.fail_account.lock().unwrap() = true;
    assert!(join_as(&env, "a", None).await.is_err());
    assert!(live_tenant_of(&did("a")).unwrap().is_none());
    // The record named the key before the account step, so the undo has the key to remove.
    assert!(
        env.calls()
            .iter()
            .any(|c| c.starts_with("undo ") && c.ends_with("key=true")),
        "{:?}",
        env.calls()
    );
}

#[tokio::test]
async fn a_move_that_starts_during_the_sweeps_store_call_keeps_the_row_for_the_next_pass() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    leave(&env, &first.tenant_id, true).await.unwrap();
    let again = join_as(&env, "a", None).await.unwrap();
    env.advance(PENDING_SECS);
    // The move of the kept data starts while the sweep asks the store about the key.
    *env.move_on_standing.lock().unwrap() = Some(again.tenant_id.clone());
    assert_eq!(sweep_pending(&env).await.unwrap(), SweepReport::default());
    let row = row_of(&again.tenant_id);
    assert_eq!(row.state, TenantState::Pending);
    assert_eq!(
        row.row.moving_to.as_deref(),
        Some(again.device_did.as_str())
    );

    // The next pass sees the marker and puts the data back before it detaches the row.
    sweep_pending(&env).await.unwrap();
    assert_eq!(row_of(&again.tenant_id).state, TenantState::Detached);
    assert!(env
        .calls()
        .iter()
        .any(|c| *c == format!("move {} {}", again.device_did, first.device_did)));
}

#[test]
fn a_login_write_that_fails_rolls_back_the_record_written_with_it() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    crate::db::Ad4mDb::with_global_instance(|db| {
        db.exec_for_test(
            "CREATE TRIGGER no_logins BEFORE INSERT ON users
             BEGIN SELECT RAISE(ABORT, 'no login'); END",
        )
    })
    .unwrap();
    let failed = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(sign_up_email_tenant(
            &env,
            false,
            || Ok(("did:key:email-atomic".to_string(), ())),
            |(), record| {
                write_login("did:key:email-atomic", record("did:key:email-atomic")?)?;
                Ok(("did:key:email-atomic".to_string(), ()))
            },
            |_, _: ()| panic!("nothing is published for a failed sign-up"),
        ));
    let dropped =
        crate::db::Ad4mDb::with_global_instance(|db| db.exec_for_test("DROP TRIGGER no_logins"));
    dropped.unwrap();
    assert!(failed.is_err());
    assert!(live_tenant_of_device("did:key:email-atomic")
        .unwrap()
        .is_none());
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 0);
}

#[test]
fn a_failed_sign_up_on_a_wallet_that_names_keys_by_email_removes_nothing() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    *env.keys_by_email.lock().unwrap() = true;
    // The wallet handed the sign-up the key of an account that gets its login while the
    // sign-up fails (adopted from the shared database): the undo leaves that account.
    let taken = "did:key:email-existing";
    let failed = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(sign_up_email_tenant(
            &env,
            false,
            || Ok((taken.to_string(), ())),
            |(), record| {
                record(taken)?;
                db_backend()
                    .add_user_prehashed(taken, Some("taken@example.org"), Some("hash"))
                    .unwrap();
                Err("the login did not write".to_string())
            },
            |_, _: ()| panic!("nothing is published for a failed sign-up"),
        ));
    assert!(failed.is_err());
    assert!(
        !env.calls().iter().any(|c| c.starts_with("undo ")),
        "{:?}",
        env.calls()
    );
    assert!(db_backend().get_user_by_did(taken).unwrap().is_some());
}

#[test]
fn a_sign_up_whose_login_write_fails_gives_its_cap_slot_back() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    let failed = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap()
        .block_on(sign_up_email_tenant(
            &env,
            false,
            || Ok(("did:key:email-nologin".to_string(), ())),
            |(), record| {
                let row = record("did:key:email-nologin")?;
                // The record is written with the login, not before it: a stop between the two
                // leaves nothing that holds a slot.
                assert!(live_tenant_of_device("did:key:email-nologin")
                    .unwrap()
                    .is_none());
                assert_eq!(db_backend().count_serving_tenants().unwrap(), 0);
                assert!(row.is_some());
                Err("the login did not write".to_string())
            },
            |_, _: ()| panic!("nothing is published for a failed sign-up"),
        ));
    assert!(failed.is_err());
    assert!(live_tenant_of_device("did:key:email-nologin")
        .unwrap()
        .is_none());
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 0);

    let published = std::sync::atomic::AtomicU32::new(0);
    let logins = std::sync::atomic::AtomicU32::new(0);
    assert_eq!(
        sign_up(&env, false, "did:key:email-next", &published, &logins).unwrap(),
        "did:key:email-next"
    );
}

#[tokio::test]
async fn a_claimed_guest_whose_bind_fails_leaves_no_record_and_can_try_again() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("g"));
    *env.fail_bind.lock().unwrap() = true;
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::Refused(_)
    ));
    assert!(tenant("did:key:guest-1").unwrap().is_none());
    assert_eq!(db_backend().count_serving_tenants().unwrap(), 0);

    *env.fail_bind.lock().unwrap() = false;
    assert_eq!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::Admitted {
            tenant_id: "did:key:guest-1".into()
        }
    );
}

#[tokio::test]
async fn a_second_claim_by_an_admitted_guest_leaves_its_binding() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::Admitted { .. }
    ));
    assert_eq!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::Refused(HostRefusal::AlreadyATenant)
    );
    assert!(
        !env.calls().iter().any(|c| c.starts_with("unbind")),
        "the second claim unbound the first one's device: {:?}",
        env.calls()
    );
}

#[tokio::test]
async fn a_guest_whose_bind_fails_is_not_held_and_one_who_binds_is_held_when_the_setting_is_closed()
{
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("g"));
    *env.fail_bind.lock().unwrap() = true;
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::Refused(_)
    ));
    assert!(tenant("did:key:guest-1").unwrap().is_none());
    *env.fail_bind.lock().unwrap() = false;
    assert!(matches!(
        admit_claimed_guest(&env, "did:key:guest-1", &did("g")).await,
        ClaimAdmission::HeldOnly { .. }
    ));
    assert_eq!(row_of("did:key:guest-1").state, TenantState::Held);
}

// ---- Review fixes ---------------------------------------------------------------------------

/// A join that replaces its pending record removes the old one and writes the new one under the
/// admission lock: the slot the removal frees is not there for another join to take in between.
#[tokio::test]
async fn the_replaced_pending_record_is_removed_under_the_admission_lock() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    env.knows(&did("a"));
    env.knows(&did("b"));
    let first = join_as(&env, "a", None).await.unwrap();
    let held = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let seen = held.clone();
    *env.on_undo.lock().unwrap() = Some(Box::new(move || {
        seen.store(
            ADMISSION.try_lock().is_err(),
            std::sync::atomic::Ordering::SeqCst,
        );
    }));
    let second = join_again(&env, "a", None, &first.join_handle)
        .await
        .unwrap();
    assert!(
        held.load(std::sync::atomic::Ordering::SeqCst),
        "the old record went with the lock free: another join could take its slot"
    );
    assert_ne!(second.tenant_id, first.tenant_id);
    // The competitor that waited for the lock finds the host full.
    assert_eq!(
        join_as(&env, "b", None).await.unwrap_err(),
        HostRefusal::HostFull
    );
}

/// A first join by invite writes its record and spends the invite in one write: an invite that
/// is spent meanwhile leaves no record and makes no key, person or abandon.
#[tokio::test]
async fn a_first_join_by_invite_inserts_and_spends_in_one_write() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let lock = ADMISSION.lock().await;
    let waiting = join_as(&env, "a", Some(&secret));
    let revoke = async {
        // The join is past the gate, waiting for the lock: the invite goes now.
        assert!(revoke_invite(&invite_id).unwrap());
        drop(lock);
    };
    let (joined, ()) = tokio::join!(waiting, revoke);
    assert_eq!(joined.unwrap_err(), HostRefusal::InviteInvalid);
    assert!(live_tenant_of(&did("a")).unwrap().is_none(), "no record");
    let calls = env.calls();
    assert!(
        !calls
            .iter()
            .any(|c| c.starts_with("make ") || c.starts_with("undo ")),
        "{calls:?}"
    );
}

/// The record of a first join by invite names its invite from the first write.
#[tokio::test]
async fn a_pending_record_of_an_invite_join_names_its_invite_at_once() {
    fresh();
    open(SignupPolicy::ByInvite);
    let env = FakeEnv::new();
    env.knows(&did("a"));
    let (invite_id, secret, _) = create_invite(&env, "operator", None, None).unwrap();
    let joined = join_as(&env, "a", Some(&secret)).await.unwrap();
    assert_eq!(
        JoinRoute::of(&row_of(&joined.tenant_id).row).unwrap(),
        JoinRoute::Invite { invite_id }
    );
}

/// A leave whose record is no longer in the state it runs in says nothing: no `TenantLeft`.
#[tokio::test]
async fn a_leave_whose_record_changed_is_a_failure_and_says_nothing() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let joined = active(&env, "a").await;
    let row = row_of(&joined.tenant_id).row;
    // The record is `active`, neither `leaving_keep` nor `leaving_delete`.
    assert!(complete_leave(&env, &row, true, "test").await.is_err());
    assert!(complete_leave(&env, &row, false, "test").await.is_err());
    assert!(
        !env.events()
            .iter()
            .any(|e| matches!(e, HostEvent::TenantLeft { .. })),
        "{:?}",
        env.events()
    );
    assert_eq!(row_of(&joined.tenant_id).state, TenantState::Active);
}

/// A rejoin whose tenant mark is held by another step after the offer is claimed is not told it
/// is a tenant; the record keeps its move mark, and the abandon at its expiry puts it back.
#[tokio::test]
async fn a_rejoin_that_finds_the_mark_taken_is_retryable_and_undone_at_expiry() {
    fresh();
    open(SignupPolicy::Anyone);
    let env = FakeEnv::new();
    let first = active(&env, "a").await;
    *env.standing.lock().unwrap() = KeyStanding::Gone;
    sweep(&env).await.unwrap();
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
    let mark = begin_leaving(&first.tenant_id).expect("the mark is free");
    let refused = join_as(&env, "a", None).await.unwrap_err();
    assert!(matches!(refused, HostRefusal::Internal(_)), "{refused:?}");
    drop(mark);
    let pending = row_of(&first.tenant_id);
    assert_eq!(pending.state, TenantState::Pending);
    assert!(pending.row.moving_to.is_some(), "the move stays marked");
    env.advance(PENDING_SECS + 1);
    *env.standing.lock().unwrap() = KeyStanding::Unknown;
    assert_eq!(
        sweep_pending(&env).await.unwrap().expired,
        vec![first.tenant_id.clone()]
    );
    assert_eq!(row_of(&first.tenant_id).state, TenantState::Detached);
}

/// An email sign-up makes its key and hash before the admission lock and writes under it; a
/// sign-up the host is full for makes no key.
#[tokio::test]
async fn an_email_sign_up_prepares_outside_the_admission_lock() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    let did = "did:key:email-outside";
    let signed = sign_up_email_tenant(
        &env,
        false,
        || {
            assert!(ADMISSION.try_lock().is_ok(), "prepared under the lock");
            Ok((did.to_string(), ()))
        },
        |(), record| {
            assert!(ADMISSION.try_lock().is_err(), "written without the lock");
            write_login(did, record(did)?)?;
            Ok((did.to_string(), ()))
        },
        |_, ()| {},
    )
    .await;
    assert_eq!(signed.unwrap(), did);
    // Full now: refused before any key is made.
    let refused = sign_up_email_tenant(
        &env,
        false,
        || -> Result<(String, ()), String> { panic!("a refused sign-up makes no key") },
        |(), _| Err("unreachable".to_string()),
        |_, ()| {},
    )
    .await;
    assert_eq!(refused.unwrap_err(), HostRefusal::HostFull);
}

/// A sign-up that took the last slot between the first check and the lock removes its key.
#[tokio::test]
async fn an_email_sign_up_that_loses_the_slot_after_preparing_removes_its_key() {
    fresh();
    open(SignupPolicy::Anyone);
    policy::set(HostPolicyPatch {
        max_tenants: Some(1),
        ..Default::default()
    })
    .unwrap();
    let env = FakeEnv::new();
    let refused = sign_up_email_tenant(
        &env,
        false,
        || {
            // Another sign-up takes the slot while this one makes its key.
            db_backend()
                .insert_tenant(&TenantRow {
                    id: "t-other".into(),
                    did_scid: "did:key:other".into(),
                    device_key_name: None,
                    device_did: None,
                    state: TenantState::Active.as_str().into(),
                    joined_via: JoinRoute::Email.json(),
                    created_at: T0,
                    activated_at: Some(T0),
                    detached_at: None,
                    pending_expires_at: None,
                    moving_to: None,
                })
                .unwrap();
            Ok(("did:key:email-late".to_string(), ()))
        },
        |(), _| Err("unreachable".to_string()),
        |_, ()| {},
    )
    .await;
    assert_eq!(refused.unwrap_err(), HostRefusal::HostFull);
    assert!(env
        .calls()
        .iter()
        .any(|c| c.starts_with("undo did:key:email-late")));
}
