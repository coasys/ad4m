//! The guardian, recovery and credential paths of the custody service.
//!
//! Four steps run in the identity window (`choose-guardians`, `approve-recovery`,
//! `recover-with-guardians`, `cancel-pending`) and three calls run beside it, with no window
//! (`credentials`, `keepCredential`, `acceptShare`: [`RecordCall`]). Every secret stays here: the
//! 12 words are typed into the window and wiped, the guardians' shares and the share key of a
//! recovery live in this thread's memory.
//!
//! What the store decides is read from the store, never fixed here: [`StoreTerms`] is its
//! `GET /v1/health` (the change delay, and the range a `recover` may wait).

use std::time::Duration;

use ad4m_identity_client::flows::approve::approve;
use ad4m_identity_client::flows::cancel::cancel;
use ad4m_identity_client::flows::guardians::{accept_share, GuardiansFlow};
use ad4m_identity_client::flows::recover::{
    ask_of, recover, recover_record, RecoveryAsk, ShareKey,
};
use ad4m_identity_client::flows::vouch;
use ad4m_identity_client::flows::FlowCtx;
use ad4m_identity_client::record::guardians_of;
use ad4m_identity_client::Random;
use ad4m_identity_core::guardian_shares::SealedShare;
use ad4m_identity_core::{Approval, GuardianPolicy};
use ad4m_identity_steps::words_make_current_master;

use super::*;

/// `delayS` of a `guard` the person did not choose: the store's own default for a change.
const SEVEN_DAYS_S: u64 = 7 * 24 * 3600;
const DAY_MS: u64 = 24 * 3600 * 1000;

/// What the store says about its delays (`GET /v1/health`).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct StoreTerms {
    /// How long a `guard` waits, and how old a guardian's credential must be.
    pub change_delay_s: u64,
    pub min_recover_delay_s: u64,
    pub max_recover_delay_s: u64,
}

/// The store's terms, read from the store this executor uses. An old store that does not name
/// them is an error: no delay is guessed.
pub(super) async fn store_terms<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
) -> Result<StoreTerms, String> {
    let status = executor.status().await.map_err(|e| e.to_string())?;
    let url = status
        .store
        .map(|store| store.url)
        .ok_or_else(|| "This universe has no identity store.".to_string())?;
    terms_at(&url).await
}

/// [`store_terms`] for the store at `url`.
async fn terms_at(url: &str) -> Result<StoreTerms, String> {
    let health = format!("{}/v1/health", url.trim_end_matches('/'));
    let asked = async {
        reqwest::Client::new()
            .get(health)
            .timeout(Duration::from_secs(10))
            .send()
            .await?
            .error_for_status()?
            .json::<Value>()
            .await
    };
    let body = asked
        .await
        .map_err(|_| "The identity store did not say how long a change waits.".to_string())?;
    serde_json::from_value(body).map_err(|_| {
        "This identity store is too old to say how long a change waits: ask its operator to update it."
            .to_string()
    })
}

/// One person the identity holds a relationship credential with, and whether they may be a
/// guardian yet.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct Person {
    pub did: String,
    /// What the credential says the relationship is.
    pub context: String,
    pub made_at_ms: u64,
    /// The credential is at least the store's change delay old.
    pub eligible: bool,
    /// Whole days until it is, when it is not yet.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub days_left: Option<u64>,
}

/// One ask of a recovery: the text one guardian reads (the window draws it as a QR code).
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct AskCode {
    pub code: String,
    pub qr_svg: String,
    /// The guardian whose approval answered this ask.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub approved_by: Option<String>,
}

/// What an owner hands one guardian: the sealed shares for that guardian's devices.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ShareHandover {
    pub guardian: String,
    /// Text for the guardian's `acceptShare`.
    pub code: String,
}

/// The text a guardian's `acceptShare` takes.
#[derive(Serialize, Deserialize)]
struct ShareCode {
    owner: String,
    shares: Vec<SealedShare>,
}

/// The text a guardian gives back to the person recovering.
#[derive(Serialize, Deserialize)]
struct ApprovalCode {
    approval: Approval,
    share: Option<SealedShare>,
}

/// A call that runs while no step is open.
#[derive(Debug)]
pub(super) enum RecordCall {
    Credentials,
    KeepCredential { sealed: String },
    AcceptShare { code: String },
}

/// Where a [`RecordCall`] is answered.
type RecordReply = oneshot::Sender<Result<Value, CustodyError>>;

/// A request the idle service answers: it changes nothing a step holds, and a step open refuses
/// it as busy.
pub(super) enum Idle {
    Forget(ForgetReply),
    Record(RecordCall, RecordReply),
}

impl Idle {
    /// Refuses the request: a step is open.
    pub(super) fn busy(self) {
        match self {
            Idle::Forget(reply) => {
                let _ = reply.send(Err(CustodyError::Busy));
            }
            Idle::Record(_, reply) => {
                let _ = reply.send(Err(CustodyError::Busy));
            }
        }
    }
}

/// [`RecordCall`] with the executor answering, beside the state reads and a step refused meanwhile.
pub(super) async fn run_record(
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    call: RecordCall,
    reply: RecordReply,
) {
    let (vault, address) = (reads.vault, reads.address);
    let (to_flow, mut flow_rx) = mpsc::unbounded_channel();
    let record = async {
        let done = match reach(address).await {
            Ok((rpc, _)) => record_on(&ViaExecutor::new(rpc), vault, &CLOCK, call).await,
            Err(message) => Err(message),
        };
        let _ = reply.send(done.map_err(CustodyError::Failed));
    };
    beside(reads, rx, to_flow, record).await;
    refuse_late(reads, &mut flow_rx);
}

/// The credentials in the record, one kept, or a share kept, for this executor's identity.
pub(super) async fn record_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    clock: &dyn Clock,
    call: RecordCall,
) -> Result<Value, String> {
    let did = executor
        .status()
        .await
        .map_err(|e| e.to_string())?
        .did
        .ok_or_else(|| "Make your identity first.".to_string())?;
    let unlocking = vault.unlocking(None);
    let ctx = FlowCtx {
        executor,
        vault: &unlocking,
        clock,
        random: &RANDOM,
    };
    match call {
        RecordCall::Credentials => {
            let held = vouch::credentials(executor, &unlocking, &did)
                .await
                .map_err(|e| e.to_string())?;
            let held: Vec<Value> = held
                .into_iter()
                .filter_map(|vrc| {
                    Some(json!({
                        "did": vrc.partner_of(&did)?,
                        "context": vrc.context,
                        "madeAtMs": vrc.issued_ms,
                        "credential": vrc,
                    }))
                })
                .collect();
            Ok(Value::Array(held))
        }
        RecordCall::KeepCredential { sealed } => {
            trusted_store(executor).await.map_err(message_of)?;
            let received = vouch::receive(executor, &unlocking, clock, &RANDOM, &did, &sealed)
                .await
                .map_err(|e| e.to_string())?;
            // The reply is the sealed accept a proposal's receiver carries back to the proposer:
            // the executor opened the message once, so only this answer holds it.
            Ok(json!({ "vrc": received.vrc, "reply": received.reply }))
        }
        RecordCall::AcceptShare { code } => {
            trusted_store(executor).await.map_err(message_of)?;
            let code: ShareCode =
                serde_json::from_str(&code).map_err(|_| "That is not a share.".to_string())?;
            // The share was sealed to each device of this identity: the one this executor holds
            // the key of opens.
            let mut last = None;
            for sealed in &code.shares {
                match accept_share(&ctx, &code.owner, sealed).await {
                    Ok(()) => return Ok(Value::Null),
                    Err(e) => last = Some(e),
                }
            }
            Err(last.map_or_else(|| "That is not a share.".to_string(), |e| e.to_string()))
        }
    }
}

fn message_of(screen: Screen) -> String {
    match screen {
        Screen::Failed { message } => message,
        _ => "The identity store is not usable.".into(),
    }
}

/// Whole days until `issued_ms` is `delay_s` old at `now_ms`; `None` once it is.
fn days_left(issued_ms: u64, now_ms: u64, delay_s: u64) -> Option<u64> {
    let due = issued_ms.saturating_add(delay_s.saturating_mul(1000));
    (due > now_ms).then(|| (due - now_ms).div_ceil(DAY_MS))
}

/// The people `did` holds a credential with that still checks, the oldest credential of each.
async fn people_of<R: ExecutorRpc>(
    ctx: &FlowCtx<'_, R>,
    did: &str,
    terms: StoreTerms,
) -> Result<Vec<Person>, ClientError> {
    let mut held = vouch::credentials(ctx.executor, ctx.vault, did).await?;
    held.sort_by_key(|vrc| vrc.issued_ms);
    let now_ms = ctx.clock.now().saturating_mul(1000);
    let mut people: Vec<Person> = Vec::new();
    for vrc in held {
        let Some(other) = vrc.partner_of(did).map(str::to_string) else {
            continue;
        };
        if people.iter().any(|p| p.did == other)
            || vouch::check(ctx.executor, ctx.clock, &vrc).await.is_err()
        {
            continue;
        }
        let left = days_left(vrc.issued_ms, now_ms, terms.change_delay_s);
        people.push(Person {
            did: other,
            context: vrc.context.clone(),
            made_at_ms: vrc.issued_ms,
            eligible: left.is_none(),
            days_left: left,
        });
    }
    Ok(people)
}

/// "Choose guardians" ([`run_choose_guardians`] once the executor answers).
pub(super) async fn choose_guardians_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    clock: &dyn Clock,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    terms: StoreTerms,
) {
    let (did, _) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let scid = ad4m_identity_core::scid_of(&did);
    if !scid.is_some_and(|scid| matches!(vault.holds(scid), Ok(true))) {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "Only a device with the master key can choose guardians.".into(),
            }),
        );
    }
    let unlocking = vault.unlocking(None);
    let ctx = FlowCtx {
        executor,
        vault: &unlocking,
        clock,
        random: &RANDOM,
    };
    let people = match people_of(&ctx, &did, terms).await {
        Ok(people) => people,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let shown = |error: Option<String>| Screen::ChooseGuardians {
        did: did.clone(),
        people: people.clone(),
        change_delay_s: terms.change_delay_s,
        min_delay_s: terms.min_recover_delay_s,
        max_delay_s: terms.max_recover_delay_s,
        default_delay_s: SEVEN_DAYS_S.clamp(terms.min_recover_delay_s, terms.max_recover_delay_s),
        error,
    };
    answer(reply, Ok(shown(None)));
    let (guardians, threshold, delay_s) = loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Guardians {
            guardians,
            threshold,
            delay_s,
        } = input
        else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let delay_s = delay_s
            .unwrap_or(SEVEN_DAYS_S)
            .clamp(terms.min_recover_delay_s, terms.max_recover_delay_s);
        let refusal = if guardians.is_empty() {
            Some("Choose at least one guardian.".to_string())
        } else if let Some(not) = guardians
            .iter()
            .find(|g| !people.iter().any(|p| p.eligible && &p.did == *g))
        {
            Some(format!("{not} cannot be a guardian yet."))
        } else if threshold == 0 || threshold as usize > guardians.len() {
            Some("The number who must approve is between one and the number of guardians.".into())
        } else {
            None
        };
        match refusal {
            Some(message) => answer(reply, Ok(shown(Some(message)))),
            None => break (guardians, threshold, delay_s),
        }
    };
    let Some(words) = ask_master_words(executor, vault, address, rx, reply, &did, "guard").await
    else {
        return;
    };
    let draft = match GuardiansFlow::start(&ctx, &did, &words, &guardians, threshold, delay_s).await
    {
        Ok(draft) => draft,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let pending = match GuardiansFlow::finish(&ctx, &did, &words, &draft).await {
        Ok(pending) => pending,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let handovers = draft
        .shares
        .iter()
        .filter_map(|(guardian, shares)| {
            let code = serde_json::to_string(&ShareCode {
                owner: did.clone(),
                shares: shares.clone(),
            })
            .ok()?;
            Some(ShareHandover {
                guardian: guardian.clone(),
                code,
            })
        })
        .collect();
    let card = serde_json::to_string(&draft.policy).unwrap_or_default();
    answer(
        reply,
        Ok(Screen::GuardiansQueued {
            id: pending.id,
            due_at_ms: pending.due_at_ms,
            guardians: draft.policy.guardians.clone(),
            threshold,
            delay_s,
            handovers,
            card,
        }),
    );
}

/// Asks for the 12 words until they make the current master of `did`.
async fn ask_master_words<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    did: &str,
    purpose: &'static str,
) -> Option<Words> {
    let mut error = None;
    loop {
        let (_typed, words) = ask_words(vault, address, rx, reply, purpose, error).await?;
        match words_make_current_master(executor, did, &words).await {
            Ok(()) => return Some(words),
            Err(ClientError::NotTheseWords(_)) => error = Some((NOT_THESE_WORDS.into(), None)),
            Err(e) => {
                answer(reply, Ok(failed(&e)));
                return None;
            }
        }
    }
}

pub(super) async fn run_choose_guardians(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    let terms = match store_terms(&executor).await {
        Ok(terms) => terms,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    choose_guardians_on(&executor, vault, &CLOCK, address, rx, reply, terms).await
}

pub(super) async fn run_approve_recovery(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    approve_recovery_on(&executor, vault, &CLOCK, address, rx, reply).await
}

/// "Approve a recovery", on a guardian's device: reads the ask the recovering device shows, says
/// whose recovery it is, and on confirm signs the approval with this person's credential.
pub(super) async fn approve_recovery_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    clock: &dyn Clock,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let (did, _) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let unlocking = vault.unlocking(None);
    let ctx = FlowCtx {
        executor,
        vault: &unlocking,
        clock,
        random: &RANDOM,
    };
    let mut error = None;
    let (ask, context) = loop {
        answer(
            reply,
            Ok(Screen::EnterAsk {
                error: error.take(),
            }),
        );
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Ask { code } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let Ok(ask) = serde_json::from_str::<RecoveryAsk>(code.trim()) else {
            error = Some("That is not a recovery code.".to_string());
            continue;
        };
        match ad4m_identity_client::flows::approve::credential_with(&ctx, &did, &ask.owner).await {
            Ok(vrc) => break (ask, vrc.context),
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    };
    answer(
        reply,
        Ok(Screen::ApproveRecovery {
            owner: ask.owner.clone(),
            context,
            error: None,
        }),
    );
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        if !matches!(input, StepInput::Confirm { .. }) {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        }
        let approved = match approve(&ctx, &did, &ask).await {
            Ok(approved) => approved,
            Err(e) => return answer(reply, Ok(failed(&e))),
        };
        let code = serde_json::to_string(&ApprovalCode {
            approval: approved.approval,
            share: approved.share,
        })
        .unwrap_or_default();
        return answer(
            reply,
            Ok(Screen::RecoveryApproved {
                owner: ask.owner,
                qr_svg: qr_svg(&code),
                code,
            }),
        );
    }
}

/// "Cancel a pending change": `id` is the pending event, and the master key signs the cancel.
pub(super) async fn cancel_pending_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    clock: &dyn Clock,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    id: String,
) {
    let (did, _) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let scid = ad4m_identity_core::scid_of(&did);
    if !scid.is_some_and(|scid| matches!(vault.holds(scid), Ok(true))) {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "Only a device with the master key can cancel a pending change.".into(),
            }),
        );
    }
    let Some(words) = ask_master_words(executor, vault, address, rx, reply, &did, "cancel").await
    else {
        return;
    };
    let unlocking = vault.unlocking(None);
    let ctx = FlowCtx {
        executor,
        vault: &unlocking,
        clock,
        random: &RANDOM,
    };
    match cancel(&ctx, &did, &words, &id).await {
        Ok(change) => answer(
            reply,
            Ok(Screen::PendingCancelled {
                id: change.id,
                kind: change.kind,
                state: change.state,
            }),
        ),
        Err(e) => answer(reply, Ok(failed(&e))),
    }
}

pub(super) async fn run_cancel_pending(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    id: String,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    cancel_pending_on(&executor, vault, &CLOCK, address, rx, reply, id).await
}

pub(super) async fn run_recover_with_guardians(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    recover_with_guardians_on(&executor, vault, &CLOCK, address, rx, reply).await
}

/// "Recover with guardians", on a computer of no identity: the 12 words that will be the new
/// master key are made and written down first (the asks name the new master), then one ask for
/// each guardian, the approvals they give back, the `recover` posted, the store's wait, and the
/// private record restored from the guardians' shares before this computer joins the identity.
pub(super) async fn recover_with_guardians_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    clock: &dyn Clock,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    if let Err(refused) = trusted_store(executor).await {
        return answer(reply, Ok(refused));
    }
    match executor.status().await {
        Ok(IdentityStatus { did: Some(did), .. }) => {
            return answer(reply, Ok(failed(&ClientError::HasIdentity(did))))
        }
        Ok(_) => {}
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    }
    // Which identity.
    let mut error = None;
    let did = loop {
        answer(
            reply,
            Ok(Screen::EnterIdentity {
                error: error.take(),
            }),
        );
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Identity { did } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let did = did.trim().to_string();
        if ad4m_identity_core::scid_of(&did).is_none() {
            error = Some("That is not an identity.".to_string());
            continue;
        }
        break did;
    };
    let unlocking = vault.unlocking(None);
    let ctx = FlowCtx {
        executor,
        vault: &unlocking,
        clock,
        random: &RANDOM,
    };
    // The guardians: this computer cannot open the record that names them, so the card the owner
    // saved when they chose them is the fallback.
    let mut policy = GuardiansFlow::policy_of(&ctx, &did).await.ok().flatten();
    let mut error = None;
    while policy.is_none() {
        answer(
            reply,
            Ok(Screen::EnterPolicy {
                error: error.take(),
            }),
        );
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Policy { card } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        match serde_json::from_str::<GuardianPolicy>(card.trim()) {
            Ok(card) if card.check(&did).is_ok() => policy = Some(card),
            _ => error = Some("That is not the recovery card of this identity.".to_string()),
        }
    }
    let Some(policy) = policy else { return };
    let (new_words, flow_words) = {
        let mut entropy = Zeroizing::new([0u8; 16]);
        RANDOM.fill(&mut entropy[..]);
        (
            words::from_entropy(&entropy),
            MakeWords::from_words(words::from_entropy(&entropy)),
        )
    };
    let mut flow_words = flow_words;
    if !show_new_words(vault, address, rx, reply, &mut flow_words).await {
        return;
    }
    // One ask for each guardian, one nonce each, one share key for all.
    let share_key = ShareKey::new(&RANDOM);
    let mut asks = Vec::with_capacity(policy.guardians.len());
    for _ in &policy.guardians {
        match ask_of(&ctx, &did, &new_words, &share_key).await {
            Ok(ask) => asks.push(ask),
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    }
    let issued: Vec<String> = asks.iter().map(|a| a.nonce.clone()).collect();
    let mut approvals: Vec<Approval> = Vec::new();
    let mut shares: Vec<SealedShare> = Vec::new();
    let mut error = None;
    let asks_screen = |approvals: &[Approval], error: Option<String>| Screen::RecoveryAsks {
        did: did.clone(),
        threshold: policy.threshold,
        approved: approvals.len() as u32,
        asks: asks
            .iter()
            .map(|ask| {
                let code = serde_json::to_string(ask).unwrap_or_default();
                AskCode {
                    qr_svg: qr_svg(&code),
                    code,
                    approved_by: approvals
                        .iter()
                        .find(|a| a.nonce == ask.nonce)
                        .map(|a| a.guardian.clone()),
                }
            })
            .collect(),
        error,
    };
    loop {
        answer(reply, Ok(asks_screen(&approvals, error.take())));
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        match input {
            StepInput::Approval { code } => {
                let Ok(given) = serde_json::from_str::<ApprovalCode>(code.trim()) else {
                    error = Some("That is not an approval.".to_string());
                    continue;
                };
                if !issued.contains(&given.approval.nonce)
                    || approvals.iter().any(|a| a.nonce == given.approval.nonce)
                    || approvals
                        .iter()
                        .any(|a| a.guardian == given.approval.guardian)
                {
                    error =
                        Some("That approval is not for one of these asks, or came twice.".into());
                    continue;
                }
                approvals.push(given.approval);
                shares.extend(given.share);
            }
            StepInput::Confirm { .. } if approvals.len() as u32 >= policy.threshold => break,
            StepInput::Confirm { .. } => {
                error = Some(format!(
                    "{} approvals are needed, {} given.",
                    policy.threshold,
                    approvals.len()
                ));
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
    let pending = match recover(&ctx, &did, &issued, approvals, &policy, &new_words).await {
        Ok(pending) => pending,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    // The store holds the `recover` for the policy's delay. An old device with the master key
    // can cancel it meanwhile; the person comes back with "check again".
    loop {
        answer(
            reply,
            Ok(Screen::RecoveryWaiting {
                did: did.clone(),
                id: pending.id.clone(),
                due_at_ms: pending.due_at_ms,
            }),
        );
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        if !matches!(input, StepInput::Check) {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        }
        match words_make_current_master(executor, &did, &new_words).await {
            Ok(()) => break,
            Err(ClientError::NotTheseWords(_)) => {}
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    }
    // The record comes back before this computer enrols: the enrolment writes over it.
    if let Err(e) = recover_record(&ctx, &did, &new_words, &share_key, &shares, &policy).await {
        return answer(reply, Ok(failed(&e)));
    }
    let Some(Ok(chosen)) = unlocking_to_keep(vault, &did, address, rx, reply).await else {
        return;
    };
    unlocking.adopt(chosen);
    let words_text = Zeroizing::new(new_words.phrase().to_string());
    let mut flow = match RestoreFlow::start_of(
        executor,
        &unlocking,
        &did,
        &words_text,
        clock,
        &RANDOM,
    )
    .await
    {
        Ok(flow) => flow,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let entry = this_computer(None, true, None);
    let name = entry.name.clone();
    let restored =
        match finish_restore(&mut flow, executor, &**vault, &new_words, &[], None, entry).await {
            Ok(restored) => restored,
            Err(e) => return answer(reply, Ok(failed(&e))),
        };
    let enrolled = match restored.enrolled {
        Ok(enrolled) => enrolled,
        Err(e) => {
            return answer(
                reply,
                Ok(Screen::RestoreNotLinked {
                    did,
                    revoked: Vec::new(),
                    reason: after_publish(&e),
                }),
            )
        }
    };
    finish_owed(executor, vault, &unlocking, &did).await;
    let (people, guardians) = match record::read(executor, &unlocking, &did).await {
        Ok(Some(opened)) => {
            let mut others: Vec<&str> = opened
                .record
                .credentials
                .iter()
                .filter_map(|v| v.partner_of(&did))
                .collect();
            others.sort_unstable();
            others.dedup();
            (
                others.len(),
                guardians_of(&opened.record).map_or(0, |p| p.guardians.len()),
            )
        }
        _ => (0, 0),
    };
    answer(
        reply,
        Ok(Screen::GuardianRecovered {
            did: restored.did,
            name,
            key_id: enrolled.key_id.as_str().to_string(),
            people,
            guardians,
        }),
    );
}

/// Shows the new words and waits until the person confirms two of them: the master key of the
/// recovered identity is theirs to lose again. `false` when the step ended meanwhile.
async fn show_new_words(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    flow: &mut MakeWords,
) -> bool {
    let Some(shown) = flow.words() else {
        answer(
            reply,
            Ok(Screen::Failed {
                message: "The words were not made.".into(),
            }),
        );
        return false;
    };
    answer(
        reply,
        Ok(Screen::ShowWords {
            words: shown.expose().clone(),
        }),
    );
    drop(shown);
    let mut positions = [0usize; 2];
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return false;
        };
        match input {
            StepInput::WordsWritten if positions == [0, 0] => match flow.words_written(&RANDOM) {
                Ok(p) => {
                    positions = p;
                    answer(
                        reply,
                        Ok(Screen::ConfirmWords {
                            positions,
                            error: None,
                        }),
                    );
                }
                Err(e) => {
                    answer(reply, Ok(failed(&e)));
                    return false;
                }
            },
            StepInput::Words { answers } if positions != [0, 0] => {
                let [first, second] = answers;
                match flow.confirm([first.expose(), second.expose()]) {
                    Ok(()) => return true,
                    Err(ClientError::WrongWords) => answer(
                        reply,
                        Ok(Screen::ConfirmWords {
                            positions,
                            error: Some(WRONG_CONFIRM.into()),
                        }),
                    ),
                    Err(e) => {
                        answer(reply, Ok(failed(&e)));
                        return false;
                    }
                }
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

#[cfg(test)]
mod flows;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_credential_younger_than_the_delay_says_the_days_left() {
        let issued = 1_000_000;
        // Two and a half days old of a seven-day delay: five days left, rounded up.
        let now = issued + 2 * DAY_MS + DAY_MS / 2;
        assert_eq!(days_left(issued, now, 7 * 24 * 3600), Some(5));
        // Exactly the delay old: eligible.
        assert_eq!(days_left(issued, issued + 7 * DAY_MS, 7 * 24 * 3600), None);
        // One second short: one day left.
        assert_eq!(
            days_left(issued, issued + 7 * DAY_MS - 1000, 7 * 24 * 3600),
            Some(1)
        );
    }

    #[test]
    fn the_store_terms_read_the_health_answer() {
        let terms: StoreTerms = serde_json::from_value(json!({
            "ok": true,
            "version": "1",
            "protocol": 3,
            "changeDelayS": 120,
            "minRecoverDelayS": 60,
            "maxRecoverDelayS": 3600,
        }))
        .unwrap();
        assert_eq!(
            terms,
            StoreTerms {
                change_delay_s: 120,
                min_recover_delay_s: 60,
                max_recover_delay_s: 3600
            }
        );
        // A store that names none is refused, not guessed.
        assert!(serde_json::from_value::<StoreTerms>(json!({"ok": true})).is_err());
    }
}
