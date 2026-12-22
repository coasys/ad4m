//! Automatic HoloFuel payout: the executor sends its spendable HoloFuel, minus a reserve, to
//! the host owner's Unyt address on a schedule. It runs inside the executor, so it works with
//! every app closed.
//!
//! State lives in three `settings` rows (JSON): the config, the scheduler state and the log.
//!
//! Safety rules:
//! - One outgoing transfer is planned and proposed at a time ([`PAYOUT_LOCK`]): the timer,
//!   `hosting.payoutNow` and `runtime.unytSendHot` share it, so two never spend one balance
//!   reading. Each runs in its own task: a caller that goes away does not free the lock early.
//!   A config change is refused while one runs, so it cannot be overwritten by its result.
//! - A changed address, or another wallet (a reset, a new network), pauses automatic payouts
//!   until one manual payout succeeds.
//! - A scheduled payout above `maxAmount` stops and waits for a manual payout.
//! - Three failed scheduled attempts in a row pause automatic payouts (`failed`). A slot that
//!   finds the last payout still unsettled counts as one.
//! - A send whose result is unknown (a timeout can follow a written proposal) pauses automatic
//!   payouts at once. Only a send that surely wrote nothing is retried.
//! - Before the transfer, an in-flight marker is written. After a restart, the marker is
//!   resolved against the `pending_sends` table: a recorded proposal counts as sent, else the
//!   attempt is logged as `interrupted` and automatic payouts pause. A payout never starts
//!   while an earlier transfer to the address still waits for settlement. A transfer that was
//!   dispatched but not recorded never settles, because the executor accepts commitments on
//!   recorded proposals only. So neither a restart nor a retry can pay twice.
//! - HoloFuel reserved by an open proposal is not paid out, recorded here or not: the ledger's
//!   `proposed_balance` holds it, fees included.

use chrono::{DateTime, Duration, NaiveTime, TimeZone, Utc};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use ts_rs::TS;

pub const CONFIG_KEY: &str = "hosting_payout_config";
pub const STATE_KEY: &str = "hosting_payout_state";
pub const LOG_KEY: &str = "hosting_payout_log";
/// Log entries kept, newest first.
pub const LOG_CAP: usize = 200;
/// Scheduled attempts that fail in a row before automatic payouts pause.
pub const MAX_FAILURES: u32 = 3;
/// First retry delay after a failed scheduled attempt; each next one is 3× longer.
pub const RETRY_BASE_SECS: i64 = 5 * 60;
/// How often the scheduler wakes up.
pub const TICK_SECS: u64 = 60;
/// Decimal places of a HoloFuel amount (as `billing::amount::MAX_AMOUNT_DECIMALS`).
const DECIMALS: u32 = 6;
const SCALE: i128 = 10i128.pow(DECIMALS);

static PAYOUT_LOCK: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

// ── Amounts ─────────────────────────────────────────────────────────────────

/// A non-negative HoloFuel amount in millionths.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Hf(i128);

impl Hf {
    pub const ZERO: Hf = Hf(0);

    /// Parses a plain decimal (`12`, `0.5`). Digits after the sixth decimal are dropped
    /// (rounded down, never up). A leading `-` gives zero: a negative balance has nothing
    /// to spend. A trailing unit (`10 HF`) is ignored.
    pub fn parse(s: &str) -> Option<Hf> {
        let token = s.split_whitespace().next()?;
        let (negative, token) = match token.strip_prefix('-') {
            Some(rest) => (true, rest),
            None => (false, token.strip_prefix('+').unwrap_or(token)),
        };
        let (int, frac) = token.split_once('.').unwrap_or((token, ""));
        if int.is_empty() && frac.is_empty() {
            return None;
        }
        let digits = |p: &str| p.bytes().all(|b| b.is_ascii_digit());
        if !digits(int) || !digits(frac) || int.len() > 24 {
            return None;
        }
        let whole: i128 = if int.is_empty() { 0 } else { int.parse().ok()? };
        let mut micros: i128 = 0;
        for (i, b) in frac.bytes().take(DECIMALS as usize).enumerate() {
            micros += i128::from(b - b'0') * 10i128.pow(DECIMALS - 1 - i as u32);
        }
        if negative {
            return Some(Hf::ZERO);
        }
        Some(Hf(whole * SCALE + micros))
    }

    /// The size of a debit (a fee, or the negative `proposed_balance`): the sign must be
    /// `negative` or the amount zero, and digits after the sixth decimal round it up, so a
    /// debit is never read too small.
    fn parse_debit(s: &str, negative: bool) -> Option<Hf> {
        let token = s.split_whitespace().next()?;
        let digits = token.strip_prefix(['-', '+']).unwrap_or(token);
        if digits.starts_with(['-', '+']) {
            return None;
        }
        let Hf(size) = Hf::parse(digits)?;
        let dropped = digits
            .split_once('.')
            .is_some_and(|(_, frac)| frac.bytes().skip(DECIMALS as usize).any(|b| b != b'0'));
        let size = size + i128::from(dropped);
        (size == 0 || token.starts_with('-') == negative).then_some(Hf(size))
    }

    pub fn saturating_sub(self, other: Hf) -> Hf {
        Hf((self.0 - other.0).max(0))
    }

    pub fn is_zero(self) -> bool {
        self.0 == 0
    }
}

impl std::fmt::Display for Hf {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let whole = self.0 / SCALE;
        let frac = self.0 % SCALE;
        if frac == 0 {
            write!(f, "{whole}")
        } else {
            let s = format!("{frac:06}");
            write!(f, "{whole}.{}", s.trim_end_matches('0'))
        }
    }
}

/// The spendable HoloFuel in a Unyt `get_ledger` answer: the HF entry of its `balance` unit
/// map, less the HF entry of `fees_owed` and what open proposals reserve. Unyt keeps a
/// reservation (amount and fee) in `proposed_balance` as a negative number, and takes it from
/// `balance` only when the transfer is accepted, so `balance` alone would spend it twice. A map
/// without an HF entry holds no HoloFuel, so it reads as zero (a new wallet answers
/// `{"balance": {}}`). `None` when the answer has another shape, or holds HoloFuel without a
/// `proposed_balance`: a guess could pay out another unit's number, or reserved money.
pub fn spendable_from_ledger(ledger: &Value, hf_index: &str) -> Option<Hf> {
    let entry =
        |units: &Value, read: &dyn Fn(&str) -> Option<Hf>| match units.as_object()?.get(hf_index) {
            None => Some(Hf::ZERO),
            Some(Value::String(amount)) => read(amount),
            Some(Value::Number(amount)) => read(&amount.to_string()),
            Some(_) => None,
        };
    let balance = entry(ledger.get("balance")?, &Hf::parse)?;
    if balance.is_zero() {
        return Some(balance);
    }
    let fees = match ledger.get("fees_owed") {
        None => Hf::ZERO,
        Some(fees) => entry(fees, &|s| Hf::parse_debit(s, false))?,
    };
    let reserved = entry(ledger.get("proposed_balance")?, &|s| {
        Hf::parse_debit(s, true)
    })?;
    Some(balance.saturating_sub(fees).saturating_sub(reserved))
}

// ── Config ──────────────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PayoutConfig {
    pub enabled: bool,
    /// The owner's Unyt address (an agent key, `uhCAk…`); `null` until set.
    pub address: Option<String>,
    /// Daily payout times, `HH:MM` in UTC. One to four entries.
    pub times_utc: Vec<String>,
    /// HoloFuel left on the node after a payout (decimal string).
    pub keep_balance: String,
    /// A scheduled payout smaller than this is skipped (decimal string).
    pub min_amount: String,
    /// A scheduled payout larger than this stops and waits for `hosting.payoutNow`.
    pub max_amount: String,
    /// `false` after the address changed, until one manual payout to it succeeded.
    /// Read-only: `hosting.setPayoutConfig` ignores it.
    #[serde(default)]
    pub address_confirmed: bool,
}

impl Default for PayoutConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            address: None,
            times_utc: vec!["02:00".into(), "14:00".into()],
            keep_balance: "0.5".into(),
            min_amount: "1".into(),
            max_amount: "500".into(),
            address_confirmed: false,
        }
    }
}

/// `hosting.setPayoutConfig` params: omitted fields keep their value.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SetPayoutConfigParams {
    #[ts(optional)]
    pub enabled: Option<bool>,
    /// An empty string clears the address.
    #[ts(optional)]
    pub address: Option<String>,
    #[ts(optional)]
    pub times_utc: Option<Vec<String>>,
    #[ts(optional)]
    pub keep_balance: Option<String>,
    #[ts(optional)]
    pub min_amount: Option<String>,
    #[ts(optional)]
    pub max_amount: Option<String>,
}

pub fn parse_time(s: &str) -> Option<NaiveTime> {
    NaiveTime::parse_from_str(s.trim(), "%H:%M").ok()
}

fn check_amount(name: &str, s: &str) -> Result<(), String> {
    let t = s.trim();
    let ok = !t.is_empty()
        && !t.starts_with('-')
        && t.bytes().all(|b| b.is_ascii_digit() || b == b'.')
        && Hf::parse(t).is_some();
    if ok {
        Ok(())
    } else {
        Err(format!("'{name}' must be a decimal number, like 1 or 0.5"))
    }
}

/// Applies `params` to `current`. `valid_address` checks an address. Returns the new config
/// and whether the address changed.
pub fn apply_config(
    current: &PayoutConfig,
    params: SetPayoutConfigParams,
    valid_address: impl Fn(&str) -> bool,
) -> Result<(PayoutConfig, bool), String> {
    let mut next = current.clone();
    if let Some(enabled) = params.enabled {
        next.enabled = enabled;
    }
    if let Some(address) = params.address {
        let address = address.trim();
        next.address = if address.is_empty() {
            None
        } else if valid_address(address) {
            Some(address.to_string())
        } else {
            return Err("That is not a HoloFuel wallet address.".into());
        };
    }
    if let Some(times) = params.times_utc {
        if times.is_empty() || times.len() > 4 {
            return Err("'timesUtc' needs one to four times".into());
        }
        let mut parsed = Vec::new();
        for t in &times {
            let time = parse_time(t).ok_or_else(|| format!("'{t}' is not a time like 02:00"))?;
            parsed.push(time.format("%H:%M").to_string());
        }
        parsed.sort();
        parsed.dedup();
        next.times_utc = parsed;
    }
    for (name, field, value) in [
        ("keepBalance", &mut next.keep_balance, params.keep_balance),
        ("minAmount", &mut next.min_amount, params.min_amount),
        ("maxAmount", &mut next.max_amount, params.max_amount),
    ] {
        if let Some(value) = value {
            check_amount(name, &value)?;
            *field = value.trim().to_string();
        }
    }
    let address_changed = next.address != current.address;
    if address_changed {
        next.address_confirmed = false;
    }
    if next.enabled && next.address.is_none() {
        return Err("Set a payout address before turning payouts on.".into());
    }
    Ok((next, address_changed))
}

// ── Schedule ────────────────────────────────────────────────────────────────

/// The latest slot at or before `now` (today's or yesterday's times).
pub fn latest_slot(times: &[String], now: DateTime<Utc>) -> Option<DateTime<Utc>> {
    let today = now.date_naive();
    [today - Duration::days(1), today]
        .iter()
        .flat_map(|day| {
            times
                .iter()
                .filter_map(|t| parse_time(t))
                .map(move |t| Utc.from_utc_datetime(&day.and_time(t)))
        })
        .filter(|slot| *slot <= now)
        .max()
}

/// The first slot after `now`.
pub fn next_slot(times: &[String], now: DateTime<Utc>) -> Option<DateTime<Utc>> {
    let today = now.date_naive();
    [today, today + Duration::days(1)]
        .iter()
        .flat_map(|day| {
            times
                .iter()
                .filter_map(|t| parse_time(t))
                .map(move |t| Utc.from_utc_datetime(&day.and_time(t)))
        })
        .filter(|slot| *slot > now)
        .min()
}

/// The slot to run now: the latest one after `last_slot`. Missed slots collapse into one
/// catch-up run.
pub fn due_slot(
    times: &[String],
    last_slot: Option<i64>,
    now: DateTime<Utc>,
) -> Option<DateTime<Utc>> {
    let slot = latest_slot(times, now)?;
    match last_slot {
        Some(last) if slot.timestamp() <= last => None,
        _ => Some(slot),
    }
}

// ── State and log ───────────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PayoutInFlight {
    pub id: String,
    #[ts(type = "number")]
    pub started_at: i64,
    pub amount: String,
    pub address: String,
    pub trigger: PayoutTrigger,
    /// The wallet it pays from ([`wallet_key`]).
    #[serde(default)]
    #[ts(skip)]
    pub wallet: Option<String>,
}

#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct PayoutState {
    /// The last slot handled (unix seconds), run or not.
    pub last_slot: Option<i64>,
    pub consecutive_failures: u32,
    /// When the next retry of a failed scheduled attempt is due (unix seconds).
    pub retry_at: Option<i64>,
    /// Set when automatic payouts paused (3 failures, cap exceeded); cleared by a manual
    /// payout that succeeds or by `hosting.setPayoutConfig`.
    pub paused_reason: Option<String>,
    /// The pause follows a send with an unknown result: a settings change does not clear it,
    /// only a manual payout that succeeds or turning payouts off and on.
    #[serde(default)]
    pub unknown_send: bool,
    /// The wallet the address was confirmed on ([`wallet_key`]). Another wallet (after a reset
    /// or a network change) needs its own manual payout first.
    #[serde(default)]
    pub confirmed_wallet: Option<String>,
    pub in_flight: Option<PayoutInFlight>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub enum PayoutTrigger {
    Scheduled,
    Manual,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub enum PayoutOutcome {
    /// The transfer proposal was created (`tx`); the recipient settles it.
    Sent,
    /// Nothing to send, or an earlier transfer still settles.
    Skipped,
    Failed,
    /// The executor stopped during the transfer and no proposal was recorded. One may exist, so
    /// automatic payouts pause.
    Interrupted,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PayoutLogEntry {
    pub id: String,
    /// Unix seconds.
    #[ts(type = "number")]
    pub at: i64,
    pub trigger: PayoutTrigger,
    pub outcome: PayoutOutcome,
    /// The amount sent or attempted; `null` when no amount was computed.
    pub amount: Option<String>,
    pub address: Option<String>,
    /// The proposal's action hash for `sent`.
    pub tx: Option<String>,
    /// Why it failed or was skipped.
    pub reason: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub enum PayoutPhase {
    /// Automatic payouts are off.
    Disabled,
    /// On, but no address.
    NoAddress,
    /// The address changed: a manual payout must succeed first.
    AwaitingConfirmation,
    /// Waiting for the next slot.
    Armed,
    /// A payout is running.
    Running,
    /// Paused after failures or a cap; see `pausedReason`.
    Failed,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PayoutStatus {
    pub phase: PayoutPhase,
    /// Unix seconds of the next automatic attempt; `null` when none is planned.
    #[ts(type = "number | null")]
    pub next_run_at: Option<i64>,
    pub consecutive_failures: u32,
    pub paused_reason: Option<String>,
    pub last_run: Option<PayoutLogEntry>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PayoutLogParams {
    /// Entries skipped from the newest; default 0.
    #[ts(optional)]
    pub offset: Option<u32>,
    /// Default 20, max 200.
    #[ts(optional)]
    pub limit: Option<u32>,
}

// ── Ports ───────────────────────────────────────────────────────────────────

/// Key-value storage (the `settings` table in the executor).
pub trait Store: Send + Sync {
    /// `Ok(None)` for a key that was never written. A read error stays one: a default in its
    /// place would be written back over the address, a pause or an in-flight marker.
    fn get(&self, key: &str) -> Result<Option<String>, String>;
    fn set(&self, key: &str, value: &str) -> Result<(), String>;
}

/// The Unyt cell a balance was read from; `None` in tests.
pub type Network = Option<holochain::prelude::CellId>;

fn wallet_key(network: &Network) -> Option<String> {
    network.as_ref().map(crate::unyt_service::cell_id_key)
}

/// A transfer that did not go out as planned.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SendError {
    pub reason: String,
    /// Whether it is certain that no proposal was written. When it is not, one may hold the
    /// money, so nothing sends it again by itself.
    pub nothing_sent: bool,
}

/// The node's wallet.
#[async_trait::async_trait]
pub trait Wallet: Send + Sync {
    /// The spendable amount, and the network it was read on.
    async fn spendable(&self) -> Result<(Hf, Network), String>;
    /// Creates the transfer on `network` and refuses when the wallet changed networks since;
    /// returns the proposal hash.
    async fn send(
        &self,
        network: Network,
        address: &str,
        amount: &str,
        note: &str,
    ) -> Result<String, SendError>;
    /// Transfers that wait for settlement: `(recipient, amount, proposal hash)`.
    fn pending_sends(&self) -> Result<Vec<(String, String, String)>, String>;
    /// Transfers recorded at or after `since` (unix seconds), settled ones too.
    fn sends_since(&self, since: i64) -> Result<Vec<(String, String, String)>, String>;
}

pub struct DbStore;

impl Store for DbStore {
    fn get(&self, key: &str) -> Result<Option<String>, String> {
        crate::db_backend::db_backend()
            .get_setting(key)
            .map_err(|e| format!("reading {key} failed: {e}"))
    }
    fn set(&self, key: &str, value: &str) -> Result<(), String> {
        crate::db_backend::db_backend()
            .set_setting(key, value)
            .map_err(|e| e.to_string())
    }
}

pub struct UnytWallet;

#[async_trait::async_trait]
impl Wallet for UnytWallet {
    async fn spendable(&self) -> Result<(Hf, Network), String> {
        // One cell for the balance, the unit and the transfer: a network change in between must
        // not send one network's balance on another.
        let unreadable = |e| format!("reading the wallet failed: {e}");
        crate::unyt_service::ensure_installed()
            .await
            .map_err(unreadable)?;
        let cell = crate::unyt_service::live_alliance_cell()
            .await
            .map_err(unreadable)?;
        let ledger = crate::unyt_service::get_ledger_for_cell(cell.clone())
            .await
            .map_err(unreadable)?;
        let index = crate::unyt_service::hf_unit_index_of(&cell)
            .await
            .map_err(|e| format!("reading the HoloFuel unit failed: {e}"))?;
        // The ledger itself stays out of the message: it goes into the log a remote operator reads.
        let spendable = spendable_from_ledger(&ledger, &index)
            .ok_or_else(|| "the wallet answer has no readable HoloFuel balance".to_string())?;
        Ok((spendable, Some(cell)))
    }
    async fn send(
        &self,
        network: Network,
        address: &str,
        amount: &str,
        note: &str,
    ) -> Result<String, SendError> {
        crate::unyt_service::send_hot_on(network, address, amount, Some(note))
            .await
            .map_err(|e| SendError {
                nothing_sent: crate::unyt_service::proposal_definitely_rejected(&e),
                reason: e.to_string(),
            })
    }
    fn pending_sends(&self) -> Result<Vec<(String, String, String)>, String> {
        crate::db_backend::db_backend()
            .get_pending_sends()
            .map_err(|e| e.to_string())
    }
    fn sends_since(&self, since: i64) -> Result<Vec<(String, String, String)>, String> {
        crate::db_backend::db_backend()
            .get_sends_since(since)
            .map_err(|e| e.to_string())
    }
}

fn load<T: Default + serde::de::DeserializeOwned>(
    store: &dyn Store,
    key: &str,
) -> Result<T, String> {
    match store.get(key)? {
        None => Ok(T::default()),
        Some(json) => serde_json::from_str(&json).map_err(|e| format!("{key} is unreadable: {e}")),
    }
}

pub fn load_config(store: &dyn Store) -> Result<PayoutConfig, String> {
    load(store, CONFIG_KEY)
}

pub fn load_state(store: &dyn Store) -> Result<PayoutState, String> {
    load(store, STATE_KEY)
}

pub fn load_log(store: &dyn Store) -> Result<Vec<PayoutLogEntry>, String> {
    load(store, LOG_KEY)
}

fn save<T: Serialize>(store: &dyn Store, key: &str, value: &T) -> Result<(), String> {
    let json = serde_json::to_string(value).map_err(|e| e.to_string())?;
    store.set(key, &json)
}

/// Adds `entry` to `log`, which the caller read before it sent or wrote anything: a log that
/// cannot be read stops a payout, not only its entry. It is written before the in-flight marker
/// is cleared; when that clearing fails, `recover` replaces the entry with the same id.
fn append_log(
    store: &dyn Store,
    mut log: Vec<PayoutLogEntry>,
    entry: &PayoutLogEntry,
) -> Result<(), String> {
    log.retain(|e| e.id != entry.id);
    log.insert(0, entry.clone());
    log.truncate(LOG_CAP);
    save(store, LOG_KEY, &log)
}

// ── Operations ──────────────────────────────────────────────────────────────

/// [`set_config`], refused while a payout runs. A marker left by a stopped payout is resolved
/// first, so that payout confirms only the settings it ran with.
pub fn change_config(
    store: &dyn Store,
    wallet: &dyn Wallet,
    params: SetPayoutConfigParams,
    valid_address: impl Fn(&str) -> bool,
    now: DateTime<Utc>,
) -> Result<PayoutConfig, String> {
    let _guard = PAYOUT_LOCK
        .try_lock()
        .map_err(|_| "A payout is running. Try again when it is done.".to_string())?;
    recover(store, wallet, now)?;
    set_config(store, params, valid_address, now)
}

/// Writes a new config. The caller holds [`PAYOUT_LOCK`]. A change clears a pause, but the pause
/// after an unknown send only when it turns payouts on. Turning payouts on starts from the
/// current slot, so a stale slot never runs as a catch-up.
pub fn set_config(
    store: &dyn Store,
    params: SetPayoutConfigParams,
    valid_address: impl Fn(&str) -> bool,
    now: DateTime<Utc>,
) -> Result<PayoutConfig, String> {
    let current = load_config(store)?;
    let (next, _) = apply_config(&current, params, valid_address)?;
    let mut state = load_state(store)?;
    // Slot, config, pause: a write that fails in between leaves fewer payouts due, never more.
    if next.enabled && (!current.enabled || next.times_utc != current.times_utc) {
        state.last_slot = latest_slot(&next.times_utc, now).map(|s| s.timestamp());
        state.retry_at = None;
        save(store, STATE_KEY, &state)?;
    }
    save(store, CONFIG_KEY, &next)?;
    if !state.unknown_send || (next.enabled && !current.enabled) {
        state.paused_reason = None;
        state.unknown_send = false;
    }
    state.consecutive_failures = 0;
    state.retry_at = None;
    save(store, STATE_KEY, &state)?;
    Ok(next)
}

pub fn status(store: &dyn Store, now: DateTime<Utc>) -> Result<PayoutStatus, String> {
    let config = load_config(store)?;
    let state = load_state(store)?;
    let phase = if state.in_flight.is_some() {
        PayoutPhase::Running
    } else if !config.enabled {
        PayoutPhase::Disabled
    } else if config.address.is_none() {
        PayoutPhase::NoAddress
    } else if !config.address_confirmed {
        PayoutPhase::AwaitingConfirmation
    } else if state.paused_reason.is_some() {
        PayoutPhase::Failed
    } else {
        PayoutPhase::Armed
    };
    let next_run_at = match phase {
        PayoutPhase::Armed => {
            let slot = next_slot(&config.times_utc, now).map(|s| s.timestamp());
            match (state.retry_at, slot) {
                (Some(r), Some(s)) => Some(r.min(s)),
                (r, s) => r.or(s),
            }
        }
        _ => None,
    };
    Ok(PayoutStatus {
        phase,
        next_run_at,
        consecutive_failures: state.consecutive_failures,
        paused_reason: state.paused_reason,
        last_run: load_log(store)?.into_iter().next(),
    })
}

/// Resolves an in-flight marker left by a stopped executor: a proposal recorded since then to the
/// address with that amount counts as sent, settled or not; else the attempt is `interrupted`
/// and automatic payouts pause, as after any send with an unknown result. When the transfers
/// cannot be read, the marker stays for the next step. The caller holds [`PAYOUT_LOCK`], and
/// every holder that sends or changes the config calls this first: no other transfer can match.
pub fn recover(
    store: &dyn Store,
    wallet: &dyn Wallet,
    now: DateTime<Utc>,
) -> Result<Option<PayoutLogEntry>, String> {
    let mut state = load_state(store)?;
    let Some(flight) = state.in_flight.take() else {
        return Ok(None);
    };
    let log = load_log(store)?;
    let found = wallet
        .sends_since(flight.started_at)?
        .into_iter()
        .find(|(to, amount, _)| *to == flight.address && *amount == flight.amount);
    let entry = PayoutLogEntry {
        id: flight.id.clone(),
        at: now.timestamp(),
        trigger: flight.trigger,
        outcome: if found.is_some() {
            PayoutOutcome::Sent
        } else {
            PayoutOutcome::Interrupted
        },
        amount: Some(flight.amount.clone()),
        address: Some(flight.address.clone()),
        tx: found.map(|(_, _, hash)| hash),
        reason: None,
    };
    let entry = if entry.outcome == PayoutOutcome::Interrupted {
        PayoutLogEntry {
            reason: Some(unknown_result("the executor stopped during the payout")),
            ..entry
        }
    } else {
        entry
    };
    if entry.outcome == PayoutOutcome::Sent && entry.trigger == PayoutTrigger::Manual {
        let mut config = load_config(store)?;
        // As in a run that ended.
        if config.address.as_deref() == Some(flight.address.as_str()) {
            state.confirmed_wallet = flight.wallet.clone();
            config.address_confirmed = true;
            save(store, CONFIG_KEY, &config)?;
        }
    }
    if entry.outcome == PayoutOutcome::Interrupted {
        // No row is no proof that nothing was proposed: the stop can fall between the two.
        state.retry_at = None;
        state.paused_reason = entry.reason.clone();
        state.unknown_send = true;
    } else {
        record(&mut state, &entry, now);
    }
    append_log(store, log, &entry)?;
    save(store, STATE_KEY, &state)?;
    Ok(Some(entry))
}

/// What the owner reads when a transfer may or may not have been proposed.
fn unknown_result(why: &str) -> String {
    format!(
        "the wallet did not confirm the transfer, so it may still hold the money; check the \
         wallet before you pay out again ({why})"
    )
}

/// Why a payout waits for the one before it.
const UNSETTLED: &str = "an earlier payout to this address still waits for settlement";

/// Updates failure counters for a finished attempt.
fn record(state: &mut PayoutState, entry: &PayoutLogEntry, now: DateTime<Utc>) {
    if entry.outcome == PayoutOutcome::Skipped && entry.reason.as_deref() == Some(UNSETTLED) {
        // The next slot looks again; an owner whose wallet never settles gets a pause.
        state.retry_at = None;
        if entry.trigger == PayoutTrigger::Scheduled {
            state.consecutive_failures += 1;
            if state.consecutive_failures >= MAX_FAILURES {
                state.paused_reason = Some(UNSETTLED.to_string());
            }
        }
        return;
    }
    match (entry.trigger, entry.outcome) {
        (_, PayoutOutcome::Sent) | (_, PayoutOutcome::Skipped) => {
            state.consecutive_failures = 0;
            state.retry_at = None;
            if entry.trigger == PayoutTrigger::Manual && entry.outcome == PayoutOutcome::Sent {
                state.paused_reason = None;
                state.unknown_send = false;
            }
        }
        (PayoutTrigger::Manual, _) => {}
        (PayoutTrigger::Scheduled, _) => {
            state.consecutive_failures += 1;
            if state.consecutive_failures >= MAX_FAILURES {
                state.retry_at = None;
                state.paused_reason = Some(format!(
                    "{MAX_FAILURES} payouts failed in a row: {}",
                    entry.reason.clone().unwrap_or_default()
                ));
            } else {
                let delay = RETRY_BASE_SECS * 3i64.pow(state.consecutive_failures - 1);
                state.retry_at = Some(now.timestamp() + delay);
            }
        }
    }
}

/// Runs one manual payout under [`PAYOUT_LOCK`]. `asked` is the config the owner asked with: a
/// change of the address or the reserve while this waited for the lock refuses the payout.
pub async fn run_manual_payout(
    store: &dyn Store,
    wallet: &dyn Wallet,
    asked: &PayoutConfig,
    now: DateTime<Utc>,
) -> Result<PayoutLogEntry, String> {
    let _guard = PAYOUT_LOCK.lock().await;
    recover(store, wallet, now)?;
    let config = load_config(store)?;
    if config.address != asked.address || config.keep_balance != asked.keep_balance {
        return Err("The payout settings changed. Check them and pay out again.".into());
    }
    run_payout_locked(store, wallet, PayoutTrigger::Manual, None, now).await
}

/// `hosting.payoutNow`: one manual payout. It runs in its own task, so it holds the lock to its
/// end when the caller goes away.
pub async fn pay_now(asked: PayoutConfig) -> Result<PayoutLogEntry, String> {
    tokio::spawn(async move { run_manual_payout(&DbStore, &UnytWallet, &asked, Utc::now()).await })
        .await
        .map_err(|e| format!("the payout task ended: {e}"))?
}

/// `runtime.unytSendHot`: a transfer the operator asks for, one at a time with the payouts. Its
/// own task, as [`pay_now`]. It sends from the wallet that runs when it is asked, not from one
/// that replaced it while this waited. A payout marker is resolved first, so this transfer is
/// never taken for that payout.
pub async fn send_one(
    recipient: String,
    amount: String,
) -> Result<String, deno_core::anyhow::Error> {
    crate::unyt_service::ensure_installed().await?;
    let cell = crate::unyt_service::live_alliance_cell().await?;
    tokio::spawn(async move {
        let _guard = PAYOUT_LOCK.lock().await;
        recover(&DbStore, &UnytWallet, Utc::now()).map_err(deno_core::anyhow::Error::msg)?;
        crate::unyt_service::send_hot_on(Some(cell), &recipient, &amount, None).await
    })
    .await?
}

/// Runs one payout. The caller holds [`PAYOUT_LOCK`]. A manual payout ignores `minAmount` and
/// `maxAmount` (the owner asked for it) and confirms a new address when it succeeds. `slot`: the
/// slot this run handles; it is saved with the in-flight marker or the result, so a stop before
/// either leaves the slot due.
async fn run_payout_locked(
    store: &dyn Store,
    wallet: &dyn Wallet,
    trigger: PayoutTrigger,
    slot: Option<i64>,
    now: DateTime<Utc>,
) -> Result<PayoutLogEntry, String> {
    let mut config = load_config(store)?;
    let mut state = load_state(store)?;
    let log = load_log(store)?;
    if slot.is_some() {
        // A new slot replaces an outstanding retry.
        state.last_slot = slot;
        state.retry_at = None;
    }
    let id = uuid::Uuid::new_v4().to_string();
    let mut entry = PayoutLogEntry {
        id: id.clone(),
        at: now.timestamp(),
        trigger,
        outcome: PayoutOutcome::Skipped,
        amount: None,
        address: config.address.clone(),
        tx: None,
        reason: None,
    };

    let mut paused = false;
    let outcome = attempt(&config, &mut state, wallet, trigger, &id, now, store).await;
    match outcome {
        Ok(Attempt::Sent { amount, tx, wallet }) => {
            entry.outcome = PayoutOutcome::Sent;
            entry.amount = Some(amount);
            entry.tx = Some(tx);
            if trigger == PayoutTrigger::Manual {
                state.confirmed_wallet = wallet;
                if !config.address_confirmed {
                    config.address_confirmed = true;
                    save(store, CONFIG_KEY, &config)?;
                }
            }
        }
        Ok(Attempt::OtherWallet) => {
            entry.reason = Some(
                "the wallet changed since the address was confirmed; pay out manually once".into(),
            );
            config.address_confirmed = false;
            save(store, CONFIG_KEY, &config)?;
        }
        Ok(Attempt::Skipped { amount, reason }) => {
            entry.amount = amount;
            entry.reason = Some(reason);
        }
        Ok(Attempt::OverCap { amount }) => {
            paused = true;
            entry.outcome = PayoutOutcome::Failed;
            entry.reason = Some(format!(
                "{amount} HF is above the {} HF limit for automatic payouts; send it manually",
                config.max_amount
            ));
            entry.amount = Some(amount);
            state.paused_reason = entry.reason.clone();
        }
        Ok(Attempt::Unknown { amount, reason }) => {
            paused = true;
            entry.outcome = PayoutOutcome::Failed;
            entry.amount = Some(amount);
            entry.reason = Some(unknown_result(&reason));
            state.paused_reason = entry.reason.clone();
            state.unknown_send = true;
        }
        Err((amount, reason)) => {
            entry.outcome = PayoutOutcome::Failed;
            entry.amount = amount;
            entry.reason = Some(reason);
        }
    }
    state.in_flight = None;
    if paused {
        state.retry_at = None;
    } else {
        record(&mut state, &entry, now);
    }
    append_log(store, log, &entry)?;
    save(store, STATE_KEY, &state)?;
    Ok(entry)
}

enum Attempt {
    Sent {
        amount: String,
        tx: String,
        wallet: Option<String>,
    },
    /// The address was confirmed on another wallet.
    OtherWallet,
    Skipped {
        amount: Option<String>,
        reason: String,
    },
    OverCap {
        amount: String,
    },
    /// The send failed and may have written a proposal.
    Unknown {
        amount: String,
        reason: String,
    },
}

async fn attempt(
    config: &PayoutConfig,
    state: &mut PayoutState,
    wallet: &dyn Wallet,
    trigger: PayoutTrigger,
    id: &str,
    now: DateTime<Utc>,
    store: &dyn Store,
) -> Result<Attempt, (Option<String>, String)> {
    let address = config
        .address
        .clone()
        .ok_or((None, "no payout address is set".to_string()))?;
    let pending = wallet.pending_sends().map_err(|e| (None, e))?;
    if pending.iter().any(|(to, _, _)| *to == address) {
        return Ok(Attempt::Skipped {
            amount: None,
            reason: UNSETTLED.into(),
        });
    }
    // What open transfers to other addresses reserve is off already.
    let (spendable, network) = wallet.spendable().await.map_err(|e| (None, e))?;
    let wallet_now = wallet_key(&network);
    if trigger == PayoutTrigger::Scheduled && wallet_now != state.confirmed_wallet {
        return Ok(Attempt::OtherWallet);
    }
    let keep = Hf::parse(&config.keep_balance).unwrap_or(Hf::ZERO);
    let amount = spendable.saturating_sub(keep);
    let amount_str = amount.to_string();
    let min = Hf::parse(&config.min_amount).unwrap_or(Hf::ZERO);
    if amount.is_zero() || (trigger == PayoutTrigger::Scheduled && amount < min) {
        return Ok(Attempt::Skipped {
            amount: Some(amount_str),
            reason: format!("{spendable} HF on the node is below the payout threshold"),
        });
    }
    if trigger == PayoutTrigger::Scheduled {
        if let Some(max) = Hf::parse(&config.max_amount) {
            if amount > max {
                return Ok(Attempt::OverCap { amount: amount_str });
            }
        }
    }
    state.in_flight = Some(PayoutInFlight {
        id: id.to_string(),
        started_at: now.timestamp(),
        amount: amount_str.clone(),
        address: address.clone(),
        trigger,
        wallet: wallet_now.clone(),
    });
    save(store, STATE_KEY, state).map_err(|e| (Some(amount_str.clone()), e))?;
    let note = format!("AD4M host payout {id}");
    match wallet.send(network, &address, &amount_str, &note).await {
        Ok(tx) => Ok(Attempt::Sent {
            amount: amount_str,
            tx,
            wallet: wallet_now,
        }),
        Err(e) if e.nothing_sent => Err((Some(amount_str), e.reason)),
        Err(e) => Ok(Attempt::Unknown {
            amount: amount_str,
            reason: e.reason,
        }),
    }
}

/// One scheduler step under [`PAYOUT_LOCK`]: resolves a marker a stopped payout left, then
/// runs a payout when a slot or a retry is due.
pub async fn tick(
    store: &dyn Store,
    wallet: &dyn Wallet,
    now: DateTime<Utc>,
) -> Result<Option<PayoutLogEntry>, String> {
    let _guard = PAYOUT_LOCK.lock().await;
    // No payout runs while the lock is held here, so a marker is always a leftover.
    if let Some(entry) = recover(store, wallet, now)? {
        log::warn!("Recovered an interrupted host payout: {entry:?}");
    }
    let config = load_config(store)?;
    let mut state = load_state(store)?;
    let armed = config.enabled
        && config.address.is_some()
        && config.address_confirmed
        && state.paused_reason.is_none();
    let due = due_slot(&config.times_utc, state.last_slot, now);
    if !armed {
        // Slots pass unrun while disarmed, so arming later does not replay them.
        if let Some(slot) = due {
            state.last_slot = Some(slot.timestamp());
            save(store, STATE_KEY, &state)?;
        }
        return Ok(None);
    }
    let retry_due = state.retry_at.is_some_and(|r| r <= now.timestamp());
    if due.is_none() && !retry_due {
        return Ok(None);
    }
    let slot = due.map(|slot| slot.timestamp());
    run_payout_locked(store, wallet, PayoutTrigger::Scheduled, slot, now)
        .await
        .map(Some)
}

/// Starts the scheduler task. Call once, after the Unyt service started.
pub fn spawn_scheduler() {
    tokio::spawn(async {
        {
            let _guard = PAYOUT_LOCK.lock().await;
            if let Err(e) = recover(&DbStore, &UnytWallet, Utc::now()) {
                log::error!("Host payout: a payout that was cut off is not resolved yet: {e}");
            }
        }
        // A locked agent has no conductor yet. Slots stay due until the wallet first answers, so
        // the wait does not count as three failures.
        while crate::unyt_service::live_alliance_cell().await.is_err() {
            tokio::time::sleep(std::time::Duration::from_secs(TICK_SECS)).await;
        }
        loop {
            match tick(&DbStore, &UnytWallet, Utc::now()).await {
                Ok(Some(entry)) => log::info!("Host payout: {:?}", entry),
                Ok(None) => {}
                Err(e) => log::error!("Host payout scheduler: {e}"),
            }
            tokio::time::sleep(std::time::Duration::from_secs(TICK_SECS)).await;
        }
    });
}

#[cfg(test)]
mod tests;
