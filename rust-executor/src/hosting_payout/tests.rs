use super::*;
use serde_json::json;
use std::collections::HashMap;
use std::sync::Mutex;

const ADDR: &str = "uhCAkAddress";

#[derive(Default)]
struct MemStore(Mutex<HashMap<String, String>>);

impl Store for MemStore {
    fn get(&self, key: &str) -> Result<Option<String>, String> {
        Ok(self.0.lock().unwrap().get(key).cloned())
    }
    fn set_all(&self, rows: &[(&str, &str)]) -> Result<(), String> {
        let mut all = self.0.lock().unwrap();
        for (key, value) in rows {
            all.insert((*key).into(), (*value).into());
        }
        Ok(())
    }
}

struct FakeWallet {
    balance: Mutex<Result<Hf, String>>,
    send_result: Mutex<Result<String, SendError>>,
    sent: Mutex<Vec<(String, String)>>,
    pending: Mutex<Vec<(String, String, String)>>,
    /// Payout id to proposal hash.
    recorded: Mutex<HashMap<String, String>>,
    pending_error: Option<String>,
    network: Mutex<Network>,
    fee: Fee,
}

impl FakeWallet {
    fn with_balance(b: &str) -> Self {
        Self {
            balance: Mutex::new(Ok(Hf::parse(b).unwrap())),
            send_result: Mutex::new(Ok("uhCkkTx".into())),
            sent: Mutex::new(vec![]),
            pending: Mutex::new(vec![]),
            recorded: Mutex::default(),
            pending_error: None,
            network: Mutex::new(None),
            fee: Fee::FREE,
        }
    }
    fn record(&self, id: &str, tx: &str) {
        self.recorded.lock().unwrap().insert(id.into(), tx.into());
    }
    fn sent(&self) -> Vec<(String, String)> {
        self.sent.lock().unwrap().clone()
    }
}

#[async_trait::async_trait]
impl Wallet for FakeWallet {
    async fn funds(&self) -> Result<Funds, String> {
        Ok(Funds {
            spendable: self.balance.lock().unwrap().clone()?,
            fee: self.fee,
            network: self.network.lock().unwrap().clone(),
        })
    }
    async fn send(
        &self,
        _network: Network,
        address: &str,
        amount: &str,
        id: &str,
    ) -> Result<String, SendError> {
        let r = self.send_result.lock().unwrap().clone();
        if let Ok(tx) = &r {
            let mut recorded = self.recorded.lock().unwrap();
            recorded.insert(id.into(), tx.clone());
            self.sent
                .lock()
                .unwrap()
                .push((address.into(), amount.into()));
        }
        r
    }
    fn pending_sends(&self) -> Result<Vec<(String, String, String)>, String> {
        match &self.pending_error {
            Some(e) => Err(e.clone()),
            None => Ok(self.pending.lock().unwrap().clone()),
        }
    }
    fn sent_for(&self, id: &str) -> Result<Option<String>, String> {
        self.pending_sends()?;
        let recorded = self.recorded.lock().unwrap();
        Ok(recorded.get(id).cloned())
    }
}

fn refused(reason: &str) -> SendError {
    SendError {
        reason: reason.into(),
        nothing_sent: true,
    }
}

fn at(s: &str) -> DateTime<Utc> {
    DateTime::parse_from_rfc3339(s).unwrap().with_timezone(&Utc)
}

fn any_addr(_: &str) -> bool {
    true
}

async fn manual(
    store: &dyn Store,
    wallet: &dyn Wallet,
    now: DateTime<Utc>,
) -> Result<PayoutLogEntry, PayNowError> {
    let asked = Asked {
        config: load_config(store).map_err(PayNowError::Failed)?,
        network: wallet.funds().await.map_err(PayNowError::Failed)?.network,
        expected: None,
    };
    run_manual_payout(store, wallet, asked, now).await
}

/// An armed config (address confirmed), times 02:00 and 14:00, set at `now`.
fn armed(store: &MemStore, now: DateTime<Utc>) {
    set_config(
        store,
        SetPayoutConfigParams {
            enabled: Some(true),
            address: Some(ADDR.into()),
            ..Default::default()
        },
        any_addr,
        now,
    )
    .unwrap();
    let mut c = load_config(store).unwrap();
    c.address_confirmed = true;
    save(store, CONFIG_KEY, &c).unwrap();
}

#[test]
fn hf_parses_and_formats() {
    assert_eq!(Hf::parse("12").unwrap().to_string(), "12");
    assert_eq!(Hf::parse("0.5").unwrap().to_string(), "0.5");
    assert_eq!(Hf::parse("10 HF").unwrap().to_string(), "10");
    assert_eq!(Hf::parse("1.1234567").unwrap().to_string(), "1.123456");
    assert_eq!(Hf::parse("-3"), Some(Hf::ZERO));
    assert_eq!(Hf::parse("abc"), None);
    assert_eq!(Hf::parse(""), None);
    assert_eq!(
        Hf::parse("2.1")
            .unwrap()
            .saturating_sub(Hf::parse("0.5").unwrap())
            .to_string(),
        "1.6"
    );
    assert_eq!(
        Hf::parse("0.1")
            .unwrap()
            .saturating_sub(Hf::parse("1").unwrap()),
        Hf::ZERO
    );
}

/// The shape is a real `get_ledger` answer from the test network.
#[test]
fn ledger_balance_is_the_hf_entry_less_fees() {
    let hf = |v: Value| spendable_from_ledger(&v, "0").map(|h| h.to_string());
    let ledger = |balance: Value, fees: Value| {
        json!({
            "balance": balance, "carry_forward_units": {}, "fees_owed": fees,
            "proposed_balance": {}
        })
    };
    let read = |b, f| hf(ledger(b, f));
    assert_eq!(read(json!({"0": "5"}), json!({})).as_deref(), Some("5"));
    assert_eq!(read(json!({"0": 5}), json!({})).as_deref(), Some("5"));
    assert_eq!(read(json!({"0": "-5"}), json!({})).as_deref(), Some("0"));
    assert_eq!(
        read(json!({"0": "5"}), json!({"0": "0.5"})).as_deref(),
        Some("4.5")
    );
    // A new wallet has no entry yet: nothing to pay out, not an error.
    assert_eq!(read(json!({}), json!({})).as_deref(), Some("0"));
    // What open proposals reserve, fee included, is still in the balance.
    let reserving = |proposed: Value| {
        hf(json!({"balance": {"0": "10"}, "fees_owed": {"0": "0.5"}, "proposed_balance": proposed}))
    };
    assert_eq!(reserving(json!({"0": "-4.04"})).as_deref(), Some("5.46"));
    assert_eq!(reserving(json!({"0": "-20"})).as_deref(), Some("0"));
    assert_eq!(reserving(json!({"3": "-4"})).as_deref(), Some("9.5"));
    // A debit rounds up, the balance down.
    assert_eq!(
        reserving(json!({"0": "-4.0000001"})).as_deref(),
        Some("5.499999")
    );
    // A reservation is a debit; anything else, or none at all, is not guessed at.
    assert_eq!(reserving(json!({"0": "4"})), None);
    assert_eq!(reserving(json!(null)), None);
    assert_eq!(hf(json!({"balance": {"0": "10"}})), None);
    assert_eq!(hf(json!({"balance": {}})).as_deref(), Some("0"));
    // Another unit's number is never read as HoloFuel.
    assert_eq!(read(json!({"3": "70"}), json!({})).as_deref(), Some("0"));
    // Unknown shapes are refused.
    assert_eq!(hf(json!({"balance": "10"})), None);
    assert_eq!(hf(json!({"0": "4"})), None);
    assert_eq!(read(json!({"0": {"x": 1}}), json!({})), None);
    assert_eq!(hf(json!(null)), None);
}

#[test]
fn config_validation() {
    let base = PayoutConfig::default();
    assert_eq!(base.times_utc, vec!["02:00", "14:00"]);
    // Turning on without an address is refused.
    assert!(apply_config(
        &base,
        SetPayoutConfigParams {
            enabled: Some(true),
            ..Default::default()
        },
        any_addr
    )
    .is_err());
    // A bad address is refused.
    assert!(apply_config(
        &base,
        SetPayoutConfigParams {
            address: Some("nope".into()),
            ..Default::default()
        },
        |_| false
    )
    .is_err());
    // Times are normalised, sorted, deduplicated; bad ones refused.
    let (c, changed) = apply_config(
        &base,
        SetPayoutConfigParams {
            address: Some(ADDR.into()),
            times_utc: Some(vec!["14:00".into(), "2:05".into(), "14:00".into()]),
            keep_balance: Some("0.25".into()),
            ..Default::default()
        },
        any_addr,
    )
    .unwrap();
    assert!(changed);
    assert_eq!(c.times_utc, vec!["02:05", "14:00"]);
    assert_eq!(c.keep_balance, "0.25");
    for bad in [
        vec![],
        vec!["25:00".to_string()],
        vec!["1:00".to_string(); 5],
    ] {
        assert!(apply_config(
            &base,
            SetPayoutConfigParams {
                times_utc: Some(bad),
                ..Default::default()
            },
            any_addr
        )
        .is_err());
    }
    assert!(apply_config(
        &base,
        SetPayoutConfigParams {
            min_amount: Some("-1".into()),
            ..Default::default()
        },
        any_addr
    )
    .is_err());
    // Changing the address resets the confirmation.
    let confirmed = PayoutConfig {
        address_confirmed: true,
        ..c.clone()
    };
    let (c2, changed) = apply_config(
        &confirmed,
        SetPayoutConfigParams {
            address: Some("uhCAkOther".into()),
            ..Default::default()
        },
        any_addr,
    )
    .unwrap();
    assert!(changed && !c2.address_confirmed);
    let (c3, changed) =
        apply_config(&confirmed, SetPayoutConfigParams::default(), any_addr).unwrap();
    assert!(!changed && c3.address_confirmed);
}

#[test]
fn config_persists() {
    let store = MemStore::default();
    assert_eq!(load_config(&store).unwrap(), PayoutConfig::default());
    armed(&store, at("2026-12-18T10:00:00Z"));
    let c = load_config(&store).unwrap();
    assert!(c.enabled);
    assert_eq!(c.address.as_deref(), Some(ADDR));
}

#[test]
fn slots() {
    let times = vec!["02:00".to_string(), "14:00".to_string()];
    let now = at("2026-12-18T10:00:00Z");
    assert_eq!(latest_slot(&times, now), Some(at("2026-12-18T02:00:00Z")));
    assert_eq!(next_slot(&times, now), Some(at("2026-12-18T14:00:00Z")));
    let early = at("2026-12-18T01:00:00Z");
    assert_eq!(latest_slot(&times, early), Some(at("2026-12-17T14:00:00Z")));
    assert_eq!(
        next_slot(&times, at("2026-12-18T15:00:00Z")),
        Some(at("2026-12-19T02:00:00Z"))
    );
    // Due only when the latest slot is newer than the last handled.
    let last = at("2026-12-18T02:00:00Z").timestamp();
    assert_eq!(due_slot(&times, Some(last), now), None);
    assert_eq!(
        due_slot(&times, Some(last), at("2026-12-18T14:00:00Z")),
        Some(at("2026-12-18T14:00:00Z"))
    );
    // Missed slots (executor off for a day) collapse into one catch-up.
    let old = at("2026-12-16T02:00:00Z").timestamp();
    assert_eq!(
        due_slot(&times, Some(old), now),
        Some(at("2026-12-18T02:00:00Z"))
    );
}

#[tokio::test]
async fn scheduled_payout_sends_balance_minus_reserve_once_per_slot() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("2.1");
    armed(&store, at("2026-12-18T10:00:00Z"));
    // Enabling does not run the slot that already passed.
    assert!(tick(&store, &wallet, at("2026-12-18T10:01:00Z"))
        .await
        .unwrap()
        .is_none());
    let entry = tick(&store, &wallet, at("2026-12-18T14:00:30Z"))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(entry.outcome, PayoutOutcome::Sent);
    assert_eq!(entry.amount.as_deref(), Some("1.6"));
    assert_eq!(wallet.sent(), vec![(ADDR.to_string(), "1.6".to_string())]);
    // Same slot: no second payout.
    assert!(tick(&store, &wallet, at("2026-12-18T14:05:00Z"))
        .await
        .unwrap()
        .is_none());
    assert_eq!(wallet.sent().len(), 1);
    let st = status(&store, at("2026-12-18T14:05:00Z")).unwrap();
    assert_eq!(st.phase, PayoutPhase::Armed);
    assert_eq!(st.next_run_at, Some(at("2026-12-19T02:00:00Z").timestamp()));
    assert_eq!(st.last_run.unwrap().tx.as_deref(), Some("uhCkkTx"));
    assert!(load_state(&store).unwrap().in_flight.is_none());
}

#[tokio::test]
async fn small_balance_is_skipped() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("1.2");
    armed(&store, at("2026-12-18T10:00:00Z"));
    let entry = tick(&store, &wallet, at("2026-12-18T14:00:00Z"))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(entry.outcome, PayoutOutcome::Skipped);
    assert!(wallet.sent().is_empty());
}

#[tokio::test]
async fn disarmed_states_do_not_send() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("100");
    // Address set but not confirmed.
    set_config(
        &store,
        SetPayoutConfigParams {
            enabled: Some(true),
            address: Some(ADDR.into()),
            ..Default::default()
        },
        any_addr,
        at("2026-12-18T10:00:00Z"),
    )
    .unwrap();
    assert_eq!(
        status(&store, at("2026-12-18T10:00:00Z")).unwrap().phase,
        PayoutPhase::AwaitingConfirmation
    );
    assert!(tick(&store, &wallet, at("2026-12-18T14:00:00Z"))
        .await
        .unwrap()
        .is_none());
    assert!(wallet.sent().is_empty());
    // A manual payout confirms the address.
    let e = manual(&store, &wallet, at("2026-12-18T15:00:00Z"))
        .await
        .unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Sent);
    assert!(load_config(&store).unwrap().address_confirmed);
    // The 14:00 slot passed while disarmed: it is not replayed.
    assert!(tick(&store, &wallet, at("2026-12-18T15:01:00Z"))
        .await
        .unwrap()
        .is_none());
    assert_eq!(wallet.sent().len(), 1);
}

#[tokio::test]
async fn failures_retry_with_backoff_then_pause() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    *wallet.send_result.lock().unwrap() = Err(refused("network down"));
    armed(&store, at("2026-12-18T10:00:00Z"));
    let t0 = at("2026-12-18T14:00:00Z");
    let e = tick(&store, &wallet, t0).await.unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Failed);
    assert_eq!(
        load_state(&store).unwrap().retry_at,
        Some(t0.timestamp() + 300)
    );
    // Not yet due.
    assert!(tick(&store, &wallet, t0 + Duration::seconds(299))
        .await
        .unwrap()
        .is_none());
    let t1 = t0 + Duration::seconds(300);
    tick(&store, &wallet, t1).await.unwrap().unwrap();
    assert_eq!(
        load_state(&store).unwrap().retry_at,
        Some(t1.timestamp() + 900)
    );
    let t2 = t1 + Duration::seconds(900);
    tick(&store, &wallet, t2).await.unwrap().unwrap();
    let st = status(&store, t2).unwrap();
    assert_eq!(st.phase, PayoutPhase::Failed);
    assert_eq!(st.consecutive_failures, 3);
    assert!(st.paused_reason.unwrap().contains("network down"));
    // Paused: later slots do nothing.
    *wallet.send_result.lock().unwrap() = Ok("uhCkkTx".into());
    assert!(tick(&store, &wallet, at("2026-12-19T02:00:00Z"))
        .await
        .unwrap()
        .is_none());
    // A manual payout that succeeds re-arms.
    manual(&store, &wallet, at("2026-12-19T03:00:00Z"))
        .await
        .unwrap();
    assert_eq!(
        status(&store, at("2026-12-19T03:00:00Z")).unwrap().phase,
        PayoutPhase::Armed
    );
}

#[tokio::test]
async fn over_cap_pauses_and_manual_sends() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("1000");
    armed(&store, at("2026-12-18T10:00:00Z"));
    let e = tick(&store, &wallet, at("2026-12-18T14:00:00Z"))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Failed);
    assert!(wallet.sent().is_empty());
    assert_eq!(
        status(&store, at("2026-12-18T14:00:00Z")).unwrap().phase,
        PayoutPhase::Failed
    );
    let e = manual(&store, &wallet, at("2026-12-18T14:10:00Z"))
        .await
        .unwrap();
    assert_eq!(e.amount.as_deref(), Some("999.5"));
    assert_eq!(
        status(&store, at("2026-12-18T14:10:00Z")).unwrap().phase,
        PayoutPhase::Armed
    );
}

#[tokio::test]
async fn pending_send_blocks_a_second_payout() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    wallet
        .pending
        .lock()
        .unwrap()
        .push((ADDR.into(), "9.5".into(), "uhCkkOld".into()));
    armed(&store, at("2026-12-18T10:00:00Z"));
    let e = tick(&store, &wallet, at("2026-12-18T14:00:00Z"))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Skipped);
    assert!(wallet.sent().is_empty());
}

#[test]
fn restart_mid_payout_is_resolved() {
    let now = at("2026-12-18T14:01:00Z");
    let flight = PayoutInFlight {
        id: "p1".into(),
        started_at: now.timestamp() - 30,
        amount: "9.5".into(),
        address: ADDR.into(),
        trigger: PayoutTrigger::Scheduled,
        wallet: None,
    };

    // The proposal was recorded before the stop: it counts as sent.
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("0.5");
    wallet.record("p1", "uhCkkDone");
    save(
        &store,
        STATE_KEY,
        &PayoutState {
            in_flight: Some(flight.clone()),
            ..Default::default()
        },
    )
    .unwrap();
    let e = recover(&store, &wallet, now).unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Sent);
    assert_eq!(e.tx.as_deref(), Some("uhCkkDone"));
    assert!(load_state(&store).unwrap().in_flight.is_none());
    assert!(recover(&store, &wallet, now).unwrap().is_none());

    // Nothing recorded: a proposal may still exist, so automatic payouts wait for the owner.
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    save(
        &store,
        STATE_KEY,
        &PayoutState {
            in_flight: Some(flight),
            ..Default::default()
        },
    )
    .unwrap();
    let e = recover(&store, &wallet, now).unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Interrupted);
    let st = load_state(&store).unwrap();
    assert_eq!((st.retry_at, st.in_flight), (None, None));
    assert_eq!(st.paused_reason, e.reason);
    assert!(e.reason.unwrap().contains("check the wallet"));
    assert_eq!(load_log(&store).unwrap().len(), 1);
}

#[test]
fn log_is_capped_newest_first() {
    let store = MemStore::default();
    for i in 0..(LOG_CAP + 5) {
        finish(
            &store,
            &Default::default(),
            &Default::default(),
            load_log(&store).unwrap(),
            &PayoutLogEntry {
                id: i.to_string(),
                at: i as i64,
                trigger: PayoutTrigger::Manual,
                outcome: PayoutOutcome::Skipped,
                amount: None,
                address: None,
                tx: None,
                reason: None,
            },
        )
        .unwrap();
    }
    let log = load_log(&store).unwrap();
    assert_eq!(log.len(), LOG_CAP);
    assert_eq!(log[0].id, (LOG_CAP + 4).to_string());
}

/// A transfer to another address does not stop a payout, and `spendable` (the ledger) has its
/// reservation off already: it is not subtracted twice.
#[tokio::test]
async fn unsettled_transfers_to_others_do_not_block_a_payout() {
    let store = MemStore::default();
    let now = at("2026-12-18T10:00:00Z");
    armed(&store, now);
    let wallet = FakeWallet::with_balance("6");
    *wallet.pending.lock().unwrap() = vec![("uhCAkOther".into(), "4".into(), "uhCkkA".into())];
    manual(&store, &wallet, now).await.unwrap();
    assert_eq!(wallet.sent(), vec![(ADDR.to_string(), "5.5".to_string())]);
}

/// A timeout can follow a written proposal: nothing sends again until the owner looked.
#[tokio::test]
async fn a_send_with_an_unknown_result_pauses_at_once() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    *wallet.send_result.lock().unwrap() = Err(SendError {
        reason: "timed out".into(),
        nothing_sent: false,
    });
    armed(&store, at("2026-12-18T10:00:00Z"));
    let t0 = at("2026-12-18T14:00:00Z");
    let e = tick(&store, &wallet, t0).await.unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Failed);
    assert!(e.reason.unwrap().contains("timed out"));
    let state = load_state(&store).unwrap();
    assert_eq!((state.retry_at, state.in_flight), (None, None));
    assert_eq!(status(&store, t0).unwrap().phase, PayoutPhase::Failed);
    *wallet.send_result.lock().unwrap() = Ok("uhCkkTx".into());
    for later in [t0 + Duration::seconds(300), at("2026-12-19T02:00:00Z")] {
        assert!(tick(&store, &wallet, later).await.unwrap().is_none());
    }
    assert!(wallet.sent().is_empty());
}

/// An owner whose wallet never settles gets a pause, not a payout that skips for ever.
#[tokio::test]
async fn three_slots_behind_an_unsettled_payout_pause() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    *wallet.pending.lock().unwrap() = vec![(ADDR.into(), "9.5".into(), "uhCkkOld".into())];
    armed(&store, at("2026-12-18T10:00:00Z"));
    let slots = [
        "2026-12-18T14:00:00Z",
        "2026-12-19T02:00:00Z",
        "2026-12-19T14:00:00Z",
    ];
    for (i, slot) in slots.iter().enumerate() {
        assert_eq!(status(&store, at(slot)).unwrap().phase, PayoutPhase::Armed);
        let e = tick(&store, &wallet, at(slot)).await.unwrap().unwrap();
        assert_eq!(e.outcome, PayoutOutcome::Skipped);
        assert_eq!(
            load_state(&store).unwrap().consecutive_failures,
            i as u32 + 1
        );
    }
    let st = status(&store, at(slots[2])).unwrap();
    assert_eq!(st.phase, PayoutPhase::Failed);
    assert!(st.paused_reason.unwrap().contains("waits for settlement"));
}

/// A store that loses its writes from the first one on, as a stop at that point does.
struct StopsBeforeWrite<'a>(&'a MemStore);

impl Store for StopsBeforeWrite<'_> {
    fn get(&self, key: &str) -> Result<Option<String>, String> {
        self.0.get(key)
    }
    fn set_all(&self, _: &[(&str, &str)]) -> Result<(), String> {
        Err("stopped".into())
    }
}

#[tokio::test]
async fn a_stop_before_the_marker_leaves_the_slot_due() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    armed(&store, at("2026-12-18T10:00:00Z"));
    let slot = at("2026-12-18T14:00:00Z");
    assert!(tick(&StopsBeforeWrite(&store), &wallet, slot)
        .await
        .is_err());
    assert!(wallet.sent().is_empty(), "no marker, no transfer");
    let e = tick(&store, &wallet, slot + Duration::seconds(60))
        .await
        .unwrap()
        .unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Sent);
    assert_eq!(wallet.sent().len(), 1);
}

#[tokio::test]
async fn a_config_change_waits_for_the_running_payout() {
    let store = MemStore::default();
    let now = at("2026-12-18T10:00:00Z");
    armed(&store, now);
    let other = || SetPayoutConfigParams {
        address: Some("uhCAkOther".into()),
        ..Default::default()
    };
    let wallet = FakeWallet::with_balance("10");
    let running = PAYOUT_LOCK.lock().await;
    assert!(change_config(&store, &wallet, other(), any_addr, now).is_err());
    assert_eq!(load_config(&store).unwrap().address.as_deref(), Some(ADDR));
    drop(running);
    // The other tests share the lock, so wait for it instead of assuming it is free.
    while change_config(&store, &wallet, other(), any_addr, now).is_err() {
        tokio::task::yield_now().await;
    }
    let config = load_config(&store).unwrap();
    assert_eq!(config.address.as_deref(), Some("uhCAkOther"));
    assert!(!config.address_confirmed);
}

#[tokio::test]
async fn a_marker_stays_until_the_transfers_can_be_read() {
    let store = MemStore::default();
    let now = at("2026-12-18T10:00:00Z");
    armed(&store, now);
    let state = PayoutState {
        in_flight: Some(PayoutInFlight {
            id: "a".into(),
            started_at: now.timestamp(),
            amount: "9.5".into(),
            address: ADDR.into(),
            trigger: PayoutTrigger::Scheduled,
            wallet: None,
        }),
        ..load_state(&store).unwrap()
    };
    save(&store, STATE_KEY, &state).unwrap();
    let mut wallet = FakeWallet::with_balance("10");
    wallet.pending_error = Some("database is locked".into());
    assert!(tick(&store, &wallet, now).await.is_err());
    assert_eq!(load_state(&store).unwrap().in_flight, state.in_flight);

    wallet.pending_error = None;
    wallet.record("a", "uhCkkA");
    assert_eq!(tick(&store, &wallet, now).await.unwrap(), None);
    assert_eq!(load_state(&store).unwrap().in_flight, None);
    let last = load_log(&store).unwrap().remove(0);
    assert_eq!(last.outcome, PayoutOutcome::Sent);
    assert_eq!(last.tx.as_deref(), Some("uhCkkA"));
    assert!(wallet.sent().is_empty());
}

/// The first manual payout was cut off after its transfer was recorded, and even settled: it
/// counts as sent and confirms the address, unless the address changed since.
#[tokio::test]
async fn a_recovered_manual_payout_confirms_its_address() {
    let now = at("2026-12-18T10:00:00Z");
    for (address, confirmed) in [(ADDR, true), ("uhCAkOther", false)] {
        let store = MemStore::default();
        let config = PayoutConfig {
            enabled: true,
            address: Some(address.into()),
            ..Default::default()
        };
        save(&store, CONFIG_KEY, &config).unwrap();
        let state = PayoutState {
            last_slot: Some(now.timestamp()),
            in_flight: Some(PayoutInFlight {
                id: "a".into(),
                started_at: now.timestamp(),
                amount: "9.5".into(),
                address: ADDR.into(),
                trigger: PayoutTrigger::Manual,
                wallet: None,
            }),
            ..Default::default()
        };
        save(&store, STATE_KEY, &state).unwrap();
        let wallet = FakeWallet::with_balance("0.5");
        wallet.record("a", "uhCkkA");
        tick(&store, &wallet, now).await.unwrap();
        let last = load_log(&store).unwrap().remove(0);
        assert_eq!(last.outcome, PayoutOutcome::Sent);
        assert_eq!(load_config(&store).unwrap().address_confirmed, confirmed);
    }
}

/// A store whose reads fail.
struct Unreadable;

impl Store for Unreadable {
    fn get(&self, _: &str) -> Result<Option<String>, String> {
        Err("database is locked".into())
    }
    fn set_all(&self, _: &[(&str, &str)]) -> Result<(), String> {
        panic!("a default must not be written over what could not be read");
    }
}

#[tokio::test]
async fn a_failed_read_writes_and_sends_nothing() {
    let now = at("2026-12-18T14:00:00Z");
    let wallet = FakeWallet::with_balance("10");
    assert!(tick(&Unreadable, &wallet, now).await.is_err());
    assert!(manual(&Unreadable, &wallet, now).await.is_err());
    assert!(set_config(&Unreadable, Default::default(), any_addr, now).is_err());
    assert!(status(&Unreadable, now).is_err());
    assert!(wallet.sent().is_empty());

    for key in [CONFIG_KEY, STATE_KEY, LOG_KEY] {
        let broken = MemStore::default();
        armed(&broken, now - Duration::hours(1));
        broken.set_all(&[(key, "{")]).unwrap();
        assert!(tick(&broken, &wallet, now).await.is_err(), "{key}");
        assert!(wallet.sent().is_empty(), "{key}");
    }
}

/// A store that refuses the writes of one key after the first `allowed` ones.
struct RefusesKey<'a> {
    inner: &'a MemStore,
    key: &'static str,
    allowed: Mutex<u32>,
}

impl Store for RefusesKey<'_> {
    fn get(&self, key: &str) -> Result<Option<String>, String> {
        self.inner.get(key)
    }
    fn set_all(&self, rows: &[(&str, &str)]) -> Result<(), String> {
        if rows.iter().any(|(key, _)| *key == self.key) {
            let mut allowed = self.allowed.lock().unwrap();
            if *allowed == 0 {
                return Err("disk full".into());
            }
            *allowed -= 1;
        }
        self.inner.set_all(rows)
    }
}

fn refuses<'a>(inner: &'a MemStore, key: &'static str, allowed: u32) -> RefusesKey<'a> {
    RefusesKey {
        inner,
        key,
        allowed: Mutex::new(allowed),
    }
}

#[tokio::test]
async fn a_failed_schedule_change_changes_nothing_and_runs_no_past_slot() {
    let wallet = FakeWallet::with_balance("10");
    let now = at("2026-12-18T15:00:00Z");
    // The new times have an earlier last slot than the old ones (14:00), or a later one.
    for times in ["09:00", "14:30"] {
        for key in [STATE_KEY, CONFIG_KEY] {
            let store = MemStore::default();
            armed(&store, now);
            let change = SetPayoutConfigParams {
                times_utc: Some(vec![times.into()]),
                ..Default::default()
            };
            let before = load_config(&store).unwrap();
            let broken = refuses(&store, key, 0);
            assert!(set_config(&broken, change, any_addr, now).is_err());
            assert_eq!(load_config(&store).unwrap(), before);
            assert_eq!(tick(&store, &wallet, now).await.unwrap(), None, "{times}");
        }
    }
    assert!(wallet.sent().is_empty());
}

fn a_network() -> Network {
    use holochain::prelude::{AgentPubKey, CellId, DnaHash};
    Some(CellId::new(
        DnaHash::from_raw_36(vec![1; 36]),
        AgentPubKey::from_raw_36(vec![2; 36]),
    ))
}

#[tokio::test]
async fn another_wallet_needs_its_own_confirmation() {
    let store = MemStore::default();
    let wallet = FakeWallet::with_balance("10");
    armed(&store, at("2026-12-18T10:00:00Z"));
    *wallet.network.lock().unwrap() = a_network();
    let slot = at("2026-12-18T14:00:00Z");
    let e = tick(&store, &wallet, slot).await.unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Skipped);
    assert!(wallet.sent().is_empty());
    assert_eq!(
        status(&store, slot).unwrap().phase,
        PayoutPhase::AwaitingConfirmation
    );
    manual(&store, &wallet, slot).await.unwrap();
    let next = at("2026-12-19T02:00:00Z");
    let e = tick(&store, &wallet, next).await.unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Sent);
    assert_eq!(wallet.sent().len(), 2);
}

/// The log entry is written together with the end of the marker, so no failed write loses it.
#[tokio::test]
async fn a_failed_write_after_the_send_keeps_one_log_entry() {
    let now = at("2026-12-18T10:00:00Z");
    // The log write fails; the state write that clears the marker fails.
    for (key, allowed) in [(LOG_KEY, 0), (STATE_KEY, 1)] {
        let store = MemStore::default();
        armed(&store, now);
        let wallet = FakeWallet::with_balance("10");
        assert!(manual(&refuses(&store, key, allowed), &wallet, now)
            .await
            .is_err());
        assert_eq!(wallet.sent().len(), 1);
        tick(&store, &wallet, now).await.unwrap();
        let log = load_log(&store).unwrap();
        assert_eq!(log.len(), 1);
        assert_eq!(log[0].tx.as_deref(), Some("uhCkkTx"));
        assert_eq!(load_state(&store).unwrap().in_flight, None);
    }
}

#[tokio::test]
async fn a_manual_payout_with_old_settings_is_refused() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    armed(&store, now);
    let wallet = FakeWallet::with_balance("10");
    let asked = Asked {
        config: load_config(&store).unwrap(),
        network: None,
        expected: None,
    };
    let change = SetPayoutConfigParams {
        address: Some("uhCAkOther".into()),
        ..Default::default()
    };
    set_config(&store, change, any_addr, now).unwrap();
    assert!(run_manual_payout(&store, &wallet, asked, now)
        .await
        .is_err());
    assert!(wallet.sent().is_empty());
}

/// `expected` names the address and the reserve the operator approved. A config that no
/// longer holds them refuses the payout before anything is sent: the refusal is typed
/// ([`PayNowError::ExpectedMismatch`]), and config, state and log stay as an ordinary
/// refusal leaves them.
#[tokio::test]
async fn a_manual_payout_with_stale_expected_is_refused() {
    let now = at("2026-12-18T10:00:00Z");
    for expected in [
        // The address moved.
        PayoutExpected {
            address: "uhCAkSeen".into(),
            keep_balance: "0.5".into(),
        },
        // Only the reserve did.
        PayoutExpected {
            address: ADDR.into(),
            keep_balance: "2".into(),
        },
    ] {
        let store = MemStore::default();
        armed(&store, now);
        let config = load_config(&store).unwrap();
        let state = load_state(&store).unwrap();
        let wallet = FakeWallet::with_balance("10");
        let asked = Asked {
            config: config.clone(),
            network: None,
            expected: Some(expected),
        };
        let e = run_manual_payout(&store, &wallet, asked, now)
            .await
            .expect_err("a stale expected is refused");
        assert!(
            matches!(e, PayNowError::ExpectedMismatch { ref actual, .. } if *actual == config),
            "{e:?}"
        );
        assert!(wallet.sent().is_empty());
        assert!(load_log(&store).unwrap().is_empty());
        assert_eq!(load_config(&store).unwrap(), config);
        assert_eq!(load_state(&store).unwrap(), state);
    }
}

/// The reserve compares as an amount, not as text: `0.50` is the `0.5` the config holds, so
/// the call pays. `expected` is also the stronger anchor — with one, a config that changed
/// while the call waited still pays when it holds the approved values (`asked.config` is
/// only the anchor of a call that names no `expected`).
#[tokio::test]
async fn a_manual_payout_with_matching_expected_pays() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    armed(&store, now);
    let wallet = FakeWallet::with_balance("10");
    let asked = Asked {
        config: PayoutConfig {
            // What the call loaded before it waited: no longer the truth, and no anchor.
            keep_balance: "2".into(),
            ..load_config(&store).unwrap()
        },
        network: None,
        expected: Some(PayoutExpected {
            address: ADDR.into(),
            keep_balance: "0.50".into(),
        }),
    };
    let e = run_manual_payout(&store, &wallet, asked, now)
        .await
        .unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Sent);
    assert_eq!(wallet.sent().len(), 1);
}

/// `expected.keepBalance` reads with the decimal parser every amount in the config does: a
/// value it cannot read is not "the same number", so it mismatches instead of paying.
#[test]
fn expected_matches_as_amounts() {
    let config = PayoutConfig {
        address: Some(ADDR.into()),
        keep_balance: "0.5".into(),
        ..Default::default()
    };
    let expected = |address: &str, keep_balance: &str| PayoutExpected {
        address: address.into(),
        keep_balance: keep_balance.into(),
    };
    for keep_balance in ["0.5", "0.50", ".5", " 0.5 "] {
        assert!(
            expected(ADDR, keep_balance).matches(&config),
            "{keep_balance}"
        );
    }
    for keep_balance in ["0.50001", "2", "abc", ""] {
        assert!(
            !expected(ADDR, keep_balance).matches(&config),
            "{keep_balance}"
        );
    }
    assert!(!expected("uhCAkOther", "0.5").matches(&config));
}

#[test]
fn a_settings_change_keeps_the_pause_after_an_unknown_send() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    armed(&store, now);
    let state = PayoutState {
        paused_reason: Some("check".into()),
        unknown_send: true,
        ..load_state(&store).unwrap()
    };
    save(&store, STATE_KEY, &state).unwrap();
    let set = |enabled, max: Option<&str>| {
        let params = SetPayoutConfigParams {
            enabled,
            max_amount: max.map(Into::into),
            ..Default::default()
        };
        set_config(&store, params, any_addr, now).unwrap();
        load_state(&store).unwrap().paused_reason.is_some()
    };
    assert!(set(None, Some("50")));
    assert!(set(Some(true), None));
    assert!(set(Some(false), None));
    assert!(!set(Some(true), None));
}

/// Changing the address away and back does not let the earlier payout confirm it.
#[tokio::test]
async fn an_earlier_payout_does_not_confirm_later_settings() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    armed(&store, now);
    let state = PayoutState {
        in_flight: Some(PayoutInFlight {
            id: "a".into(),
            started_at: now.timestamp(),
            amount: "9.5".into(),
            address: ADDR.into(),
            trigger: PayoutTrigger::Manual,
            wallet: None,
        }),
        ..load_state(&store).unwrap()
    };
    save(&store, STATE_KEY, &state).unwrap();
    let wallet = FakeWallet::with_balance("0.5");
    wallet.record("a", "uhCkkA");
    for address in ["uhCAkOther", ADDR] {
        let params = || SetPayoutConfigParams {
            address: Some(address.into()),
            ..Default::default()
        };
        // The other tests share the lock.
        while change_config(&store, &wallet, params(), any_addr, now).is_err() {
            tokio::task::yield_now().await;
        }
    }
    tick(&store, &wallet, now).await.unwrap();
    assert!(!load_config(&store).unwrap().address_confirmed);
}

/// The owner asks on one wallet; another one runs when the payout gets the lock.
#[tokio::test]
async fn a_manual_payout_asked_on_another_wallet_is_refused() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    armed(&store, now);
    let mut config = load_config(&store).unwrap();
    config.address_confirmed = false;
    save(&store, CONFIG_KEY, &config).unwrap();
    let wallet = FakeWallet::with_balance("10");
    let asked = Asked {
        config,
        network: None,
        expected: None,
    };
    let running = PAYOUT_LOCK.lock().await;
    let payout = run_manual_payout(&store, &wallet, asked, now);
    tokio::pin!(payout);
    assert!(futures::poll!(payout.as_mut()).is_pending());
    *wallet.network.lock().unwrap() = a_network();
    drop(running);
    let e = payout.await.unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Failed);
    assert!(e.reason.unwrap().contains("the wallet changed"));
    assert!(wallet.sent().is_empty());
    assert!(!load_config(&store).unwrap().address_confirmed);
    assert_eq!(load_state(&store).unwrap().confirmed_wallet, None);
}

/// A settled transfer of the same amount to the same address, recorded just before the marker, is
/// not the payout that stopped before its own transfer.
#[tokio::test]
async fn an_equal_transfer_is_not_taken_for_the_interrupted_payout() {
    let now = at("2026-12-18T10:00:00Z");
    let store = MemStore::default();
    let config = PayoutConfig {
        enabled: true,
        address: Some(ADDR.into()),
        ..Default::default()
    };
    save(&store, CONFIG_KEY, &config).unwrap();
    let state = PayoutState {
        in_flight: Some(PayoutInFlight {
            id: "a".into(),
            started_at: now.timestamp(),
            amount: "9.5".into(),
            address: ADDR.into(),
            trigger: PayoutTrigger::Manual,
            wallet: None,
        }),
        ..Default::default()
    };
    save(&store, STATE_KEY, &state).unwrap();
    let wallet = FakeWallet::with_balance("10");
    wallet.record("earlier", "uhCkkEarlier");
    let e = recover(&store, &wallet, now).unwrap().unwrap();
    assert_eq!(e.outcome, PayoutOutcome::Interrupted);
    assert!(load_state(&store).unwrap().paused_reason.is_some());
    assert!(!load_config(&store).unwrap().address_confirmed);
}

/// The definition's shape is that of the alliance DNA (`UnitFee`, `Fraction`).
fn fee_of(percent: (i64, i64), cap: Value) -> Fee {
    let definition = json!({"system_rave_agreements": {"compute_transaction_fee": {
        "agreement": "uhCkkFee",
        "unit_fees": [
            {"unit_index": 3, "spender_pay_percent": {"numerator": 9, "denominator": 10},
             "fee_cap": null, "fee_trigger": "1", "exempt_agents": []},
            {"unit_index": 0,
             "spender_pay_percent": {"numerator": percent.0, "denominator": percent.1},
             "fee_cap": cap, "fee_trigger": "100", "exempt_agents": ["uhCAkFree"]},
        ],
    }}});
    let free = Fee::from_definition(&definition, "0", "uhCAkFree");
    assert_eq!(free, Some(Fee::FREE));
    assert_eq!(
        Fee::from_definition(&definition, "1", "uhCAkMe"),
        Some(Fee::FREE)
    );
    Fee::from_definition(&definition, "0", "uhCAkMe").unwrap()
}

#[test]
fn the_amount_and_its_fee_fit_the_budget_and_one_more_does_not() {
    let charge = |amount: i128, (n, d): (i64, i64), cap: Option<i128>| {
        let fee = (amount * i128::from(n) + i128::from(d) - 1) / i128::from(d);
        cap.map_or(fee, |cap| fee.min(cap))
    };
    for percent in [(0, 1), (1, 100), (3, 200), (1, 3), (1, 1), (7, 2)] {
        for cap in [None, Some("0"), Some("0.04"), Some("2")] {
            let fee = fee_of(percent, cap.map_or(json!(null), |c| json!(c)));
            let cap = cap.map(|c| Hf::parse(c).unwrap().0);
            for budget in [0, 1, 2, 99, 101, 39_999, 40_001, 4_040_000, 9_500_000] {
                let Hf(amount) = fee.largest_within(Hf(budget)).unwrap();
                let total = |a| a + charge(a, percent, cap);
                assert!(total(amount) <= budget, "{percent:?} {cap:?} {budget}");
                assert!(total(amount + 1) > budget, "{percent:?} {cap:?} {budget}");
            }
        }
    }
    let empty = json!({"system_rave_agreements": {"compute_transaction_fee": {"unit_fees": []}}});
    assert_eq!(
        Fee::from_definition(&empty, "0", "uhCAkMe"),
        Some(Fee::FREE)
    );
    // An unknown shape is not read as "no fee".
    for unknown in [
        json!({}),
        json!({"system_rave_agreements": {"compute_transaction_fee": {"unit_fees": [{"x": 1}]}}}),
    ] {
        assert_eq!(Fee::from_definition(&unknown, "0", "uhCAkMe"), None);
    }
}

#[tokio::test]
async fn the_payout_fee_does_not_touch_the_reserve() {
    let now = at("2026-12-18T10:00:00Z");
    for (keep, sent) in [("0", "10"), ("0.1", "9.90099")] {
        let store = MemStore::default();
        armed(&store, now);
        let params = SetPayoutConfigParams {
            keep_balance: Some(keep.into()),
            ..Default::default()
        };
        set_config(&store, params, any_addr, now).unwrap();
        let mut wallet = FakeWallet::with_balance("10.1");
        wallet.fee = fee_of((1, 100), json!(null));
        manual(&store, &wallet, now).await.unwrap();
        assert_eq!(wallet.sent(), vec![(ADDR.to_string(), sent.to_string())]);
    }
}
