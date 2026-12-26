pub(crate) mod amount;

use crate::pubsub::mark_credits_dirty;

#[derive(Debug, thiserror::Error)]
pub enum BillingError {
    #[error("Insufficient compute credits")]
    InsufficientCredits,
    #[error("User not found: {0}")]
    UserNotFound(String),
    #[error("{0}")]
    Other(#[from] anyhow::Error),
}

// ---------------------------------------------------------------------------
// Test-only observability: per-thread call counter + optional forced result.
//
// Purpose: give behavioural tests a way to assert "handler X billed exactly
// once with operation Y and amount Z" without a full DB fixture, and to
// inject BillingError variants so ?-propagation can be exercised.
//
// Design: thread_local! so tests running on the same test binary but
// different threads do not clobber each other's counters. Cargo test runs
// tests on separate threads by default; the AI service also spawns runtime
// threads, so we only record calls that happen on the test's own thread
// (which is the correct scope for handler-level billing).
//
// Production path: zero cost. All the recording lives behind
// #[cfg(test)] and does not compile into release binaries.
// ---------------------------------------------------------------------------
#[cfg(test)]
pub mod test_seam {
    use super::BillingError;
    use std::cell::RefCell;

    #[derive(Debug, Clone, PartialEq)]
    pub struct BillCall {
        pub agent_did: String,
        pub amount: f64,
        pub operation: String,
        pub summary: Option<String>,
    }

    thread_local! {
        pub(super) static CALLS: RefCell<Vec<BillCall>> = const { RefCell::new(Vec::new()) };
        pub(super) static FORCED_RESULT: RefCell<Option<ForcedResult>> = const { RefCell::new(None) };
    }

    #[derive(Clone, Copy)]
    pub enum ForcedResult {
        InsufficientCredits,
        UserNotFound,
        OtherError,
        Success, // still short-circuits the DB path (useful when no DB is initialised)
    }

    /// Reset the counter and clear any forced result. Call at the start of each test.
    pub fn reset() {
        CALLS.with(|c| c.borrow_mut().clear());
        FORCED_RESULT.with(|f| *f.borrow_mut() = None);
    }

    /// Snapshot the recorded calls on the current thread.
    pub fn calls() -> Vec<BillCall> {
        CALLS.with(|c| c.borrow().clone())
    }

    /// Count how many `bill_compute` calls have been recorded on the current thread.
    pub fn call_count() -> usize {
        CALLS.with(|c| c.borrow().len())
    }

    /// Force the next (and subsequent) `bill_compute` calls to short-circuit
    /// with the given result instead of hitting the DB. Cleared by `reset()`.
    pub fn force_result(r: ForcedResult) {
        FORCED_RESULT.with(|f| *f.borrow_mut() = Some(r));
    }

    pub(super) fn record(agent_did: &str, amount: f64, operation: &str, summary: Option<&str>) {
        CALLS.with(|c| {
            c.borrow_mut().push(BillCall {
                agent_did: agent_did.to_string(),
                amount,
                operation: operation.to_string(),
                summary: summary.map(|s| s.to_string()),
            });
        });
    }

    pub(super) fn take_forced_result() -> Option<Result<(), BillingError>> {
        FORCED_RESULT.with(|f| {
            f.borrow().map(|r| match r {
                ForcedResult::InsufficientCredits => Err(BillingError::InsufficientCredits),
                ForcedResult::UserNotFound => Err(BillingError::UserNotFound("test".into())),
                ForcedResult::OtherError => Err(BillingError::Other(anyhow::anyhow!("forced"))),
                ForcedResult::Success => Ok(()),
            })
        })
    }
}

const DEFAULT_LINK_WRITE_RATE: f64 = 0.25; // credits per link write

/// Look up the link write rate from the host_rates DB table, falling back to the default.
pub fn get_link_write_rate() -> f64 {
    crate::db_backend::db_backend()
        .get_host_rate("link write")
        .ok()
        .flatten()
        .unwrap_or(DEFAULT_LINK_WRITE_RATE)
}

/// Bill a single AI compute operation using the shared `host_rates` table.
///
/// This is the ONE call site every AI billing path (WS-RPC prompt/embed,
/// /v1 chat/embeddings, transcription) should go through.
/// It matches the pre-existing transcription-worker pattern:
///
///   1. Look up the model's `name` (falling back to `model_id` when the
///      model row isn't in the DB, matching the transcription worker's
///      behaviour under uninitialised state).
///   2. Look up `host_rates.price_in_hot` keyed by that name;
///      absent → rate = 0.0 (billing effectively no-ops for models
///      the operator hasn't priced yet).
///   3. cost = unit_count × rate.
///   4. Call `bill_compute(email, cost, operation, Some(summary))`.
///   5. `InsufficientCredits` is logged as `warn!` and returned as an
///      error so the caller can decide whether to still deliver the
///      compute; other errors are logged and swallowed (do not fail the
///      user's request on a bookkeeping hiccup).
///
/// Transcription bills through here too (`ai_service::transcription::
/// bill_transcription`). Do not inline a
/// different formula per surface — route through this helper.
pub fn bill_ai_operation(
    agent_did: &str,
    model_id: &str,
    operation: &str,
    unit_count: usize,
    unit_label: &str,
) -> Result<(), BillingError> {
    if unit_count == 0 {
        return Ok(());
    }

    let AiRate {
        rate_key,
        endpoint_id,
        rate,
        ..
    } = AiRate::of(model_id)?;

    let cost = unit_count as f64 * rate;
    if cost <= 0.0 {
        // Rate = 0 (operator hasn't priced this model) or arithmetic
        // underflow. Log at debug and skip — no reason to hit the
        // DB transaction for a zero-cost debit.
        log::debug!(
            "bill_ai_operation: skipping zero-cost debit for op={} model={} units={} rate={}",
            operation,
            rate_key,
            unit_count,
            rate
        );
        return Ok(());
    }

    let summary = match endpoint_id {
        Some(endpoint_id) => {
            format!("{unit_count} {unit_label} (model: {rate_key}, endpoint: {endpoint_id})")
        }
        None => format!("{unit_count} {unit_label} (model: {rate_key})"),
    };

    match bill_compute(agent_did, cost, operation, Some(&summary)) {
        Ok(()) => Ok(()),
        Err(BillingError::InsufficientCredits) => {
            log::warn!(
                "{}: insufficient credits for agent {} — delivering already-computed result",
                operation,
                agent_did
            );
            Err(BillingError::InsufficientCredits)
        }
        Err(e) => {
            log::warn!("{} billing failed: {:?}", operation, e);
            Err(e)
        }
    }
}

/// What a unit of an AI model costs: `host_rates` keyed by the model's name (by `model_id`
/// when the model has no row). `priced` is false when there is no row: `rate` is then 0.
struct AiRate {
    rate_key: String,
    endpoint_id: Option<String>,
    rate: f64,
    priced: bool,
}

impl AiRate {
    /// A read error is an error, not a zero rate: a zero rate makes the operation free.
    fn of(model_id: &str) -> Result<AiRate, anyhow::Error> {
        let db = crate::db_backend::db_backend();
        let model = db.get_model(model_id.to_string())?;
        let (rate_key, endpoint_id) = match model {
            Some(model) => (model.name, Some(model.endpoint_id)),
            None => (model_id.to_string(), None),
        };
        let row = db.get_host_rate(&rate_key)?;
        Ok(AiRate {
            rate_key,
            endpoint_id,
            rate: row.unwrap_or(0.0),
            priced: row.is_some(),
        })
    }
}

/// An AI model with no `host_rates` row, refused by [`ensure_ai_priced`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnpricedModel(pub String);

impl std::fmt::Display for UnpricedModel {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "model {} has no price on this host", self.0)
    }
}

impl std::error::Error for UnpricedModel {}

/// The one rule for a model with no price: on a hosted executor
/// ([`crate::usage::UsageSettings::hosted`]) it is refused, so the operator never computes what
/// [`bill_ai_operation`] would bill at 0. A self-hosted executor leaves it free. Call it before
/// any compute of a billed AI call; the error is an [`UnpricedModel`]. A rate of 0 is a price:
/// that model is free on purpose.
pub fn ensure_ai_priced(model_id: &str) -> Result<(), anyhow::Error> {
    if !crate::usage::UsageSettings::hosted() {
        return Ok(());
    }
    let AiRate {
        rate_key, priced, ..
    } = AiRate::of(model_id)?;
    if priced {
        Ok(())
    } else {
        Err(UnpricedModel(rate_key).into())
    }
}

/// How many units of `model_id` the agent `agent_did` can pay for at the rate
/// [`bill_ai_operation`] bills: its credits divided by the model's rate. `None` when it
/// pays nothing: free hosting, free access, or a model without a price.
pub fn affordable_ai_units(
    agent_did: &str,
    model_id: &str,
) -> Result<Option<usize>, anyhow::Error> {
    let db = crate::db_backend::db_backend();
    if db.get_free_hosting_enabled()? || db.get_agent_free_access(agent_did)? {
        return Ok(None);
    }
    let rate = AiRate::of(model_id)?.rate;
    if rate <= 0.0 {
        return Ok(None);
    }
    let credits = db.get_agent_credits(agent_did)?.max(0.0);
    // `as` saturates: a balance beyond usize::MAX units is usize::MAX.
    Ok(Some((credits / rate).floor() as usize))
}

/// Read-only credit check for the account that owns the agent `agent_did`. Returns Ok(()) if
/// it can afford compute. Used as a pre-check before link operations; the actual deduction
/// happens after the operation via bill_compute with the exact cost.
/// No-ops (allows) if free hosting is enabled or user has free access.
pub fn check_compute_credits(agent_did: &str) -> Result<(), anyhow::Error> {
    check_credits_cover(agent_did, 0.0)
}

/// [`check_compute_credits`] for an operation whose least cost is known: the balance must be
/// above 0 and at least `amount`, the credits [`bill_compute`] will deduct.
pub fn check_credits_cover(agent_did: &str, amount: f64) -> Result<(), anyhow::Error> {
    let global_free = crate::db_backend::db_backend().get_free_hosting_enabled()?;
    if global_free {
        return Ok(());
    }
    let free = crate::db_backend::db_backend().get_agent_free_access(agent_did)?;
    if free {
        return Ok(());
    }
    let credits = crate::db_backend::db_backend().get_agent_credits(agent_did)?;
    if credits <= 0.0 || credits < amount {
        return Err(anyhow::anyhow!("Insufficient compute credits"));
    }
    Ok(())
}

/// Deduct credits from the account that owns the agent `agent_did` and log a compute event
/// for the agent. No-ops if free hosting is enabled globally or the user has free access.
///
/// This is the shared billing function callable from anywhere in the executor
/// (e.g. AI service async tasks, perspective instance methods) without needing
/// a REST RequestContext or auth token.
pub fn bill_compute(
    agent_did: &str,
    amount: f64,
    operation: &str,
    summary: Option<&str>,
) -> Result<(), BillingError> {
    // Test observability: record every call BEFORE any early return (free-hosting,
    // free-access, DB error), so tests can assert on call count regardless of
    // whether the underlying DB is initialised.
    #[cfg(test)]
    {
        test_seam::record(agent_did, amount, operation, summary);
        if let Some(forced) = test_seam::take_forced_result() {
            return forced;
        }
    }

    let global_free = crate::db_backend::db_backend().get_free_hosting_enabled()?;
    if global_free {
        return Ok(());
    }
    let free = crate::db_backend::db_backend().get_agent_free_access(agent_did)?;
    if free {
        return Ok(());
    }
    let result = crate::db_backend::db_backend()
        .deduct_credits_and_log(agent_did, amount, operation, summary);

    match result {
        Ok(_) => {
            mark_credits_dirty(agent_did);
            Ok(())
        }
        Err(e) => {
            let msg = e.to_string();
            if msg.contains("Insufficient compute credits") {
                Err(BillingError::InsufficientCredits)
            } else if msg.starts_with("User not found") {
                Err(BillingError::UserNotFound(agent_did.to_string()))
            } else {
                Err(BillingError::Other(e))
            }
        }
    }
}

#[cfg(test)]
mod closed_db_tests {
    // On dev a closed database panicked the check, so the metered operation did not run.
    // The read error must not count as free hosting: `bill_compute` fails on the same read,
    // so the operation would run unbilled.
    #[test]
    fn a_closed_database_is_not_free_hosting() {
        let _closed = crate::test_utils::DbClosed::now();
        assert!(super::check_compute_credits("did:key:z6MkClosedDbCompute").is_err());
    }

    // A read error of the model or its rate made the rate 0, so the operation was not billed.
    #[test]
    fn a_rate_that_cannot_be_read_is_not_a_zero_rate() {
        let _closed = crate::test_utils::DbClosed::now();
        let billed =
            super::bill_ai_operation("did:key:z6MkClosedDbRate", "model", "chat", 10, "tokens");
        assert!(billed.is_err());
    }
}

#[cfg(test)]
mod unpriced_model_tests {
    use crate::billing::test_seam;
    use crate::test_utils::HostedConfig;

    const DID: &str = "did:key:z6MkUnpriced";

    fn rates(rates: &[(&str, f64)]) {
        crate::test_utils::ensure_test_db();
        let rows: Vec<(String, f64)> = rates.iter().map(|(n, r)| (n.to_string(), *r)).collect();
        crate::db_backend::db_backend()
            .set_host_rates(&rows)
            .unwrap();
    }

    #[test]
    fn a_hosted_executor_refuses_a_model_with_no_price() {
        let _config = HostedConfig::set(true);
        rates(&[("other-model", 0.5)]);
        let refused = super::ensure_ai_priced("unpriced-model").unwrap_err();
        assert_eq!(
            refused.to_string(),
            "model unpriced-model has no price on this host"
        );
    }

    #[test]
    fn a_hosted_executor_bills_a_priced_model_at_its_rate() {
        let _config = HostedConfig::set(true);
        rates(&[("priced-model", 0.5)]);
        test_seam::reset();
        test_seam::force_result(test_seam::ForcedResult::Success);

        super::ensure_ai_priced("priced-model").unwrap();
        super::bill_ai_operation(DID, "priced-model", "ai_prompt", 10, "tokens").unwrap();

        let calls = test_seam::calls();
        assert_eq!(calls.len(), 1);
        assert!((calls[0].amount - 5.0).abs() < f64::EPSILON);
        test_seam::reset();
    }

    #[test]
    fn a_self_hosted_executor_leaves_a_model_with_no_price_free() {
        let _config = HostedConfig::set(false);
        rates(&[]);
        super::ensure_ai_priced("unpriced-model").unwrap();
        assert_eq!(
            super::affordable_ai_units(DID, "unpriced-model").unwrap(),
            None
        );
    }

    #[test]
    fn a_hosted_model_priced_at_zero_stays_free() {
        let _config = HostedConfig::set(true);
        rates(&[("free-model", 0.0)]);
        super::ensure_ai_priced("free-model").unwrap();
    }
}
