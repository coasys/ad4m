//! The custody service: runs one identity step at a time for the identity window.
//!
//! The window sends a step and then inputs, and gets back [`Screen`]s; the service holds every
//! secret of the flow — the words until two of them come back, the seed, the unlocked master key,
//! the offer secret — and the window holds only what a screen showed it. The main window gets none
//! of it: only how the step ended, and [`CustodyPublic`].
//!
//! The flows are the identity client's (`create`, `link`, `master`, `requests`, `unlink`, `revoke`, and the
//! private record); the executor is reached over its WebSocket RPC with the custody credential
//! ([`ExecutorAddress`]), never in process, so moving the executor into a child process later
//! changes nothing here.
//!
//! The client's futures are not `Send` (their RPC trait is `?Send`), so the service runs on a
//! thread of its own with a current-thread runtime; [`CustodyHandle`] is the `Send` way in.
//!
//! A state read asks the vault's plain reads on a separate thread ([`keychain_call`]), one call at a
//! time, so an unlock prompt does not stop the custody task: a flow still answers Cancel and the
//! claim's deadline while the read waits. A flow's own unlock still calls the vault on the custody
//! task: the identity client's vault is synchronous and its futures are not `Send`. Those calls
//! happen between screens, not while a claim is awaited.
//!
//! A state read publishes and pushes nothing, and takes no master key that waits: publishing a
//! pending identity, sending a master key again and taking a waiting one are steps the person
//! starts ([`IdentityStep`]). Its one change to the keys is after a rotation, bringing the kept
//! master key up to the log ([`refresh_stale`]). The one change the main window asks for outside a
//! step is [`CustodyHandle::forget_unlinked`].

use std::sync::Arc;
use std::time::Duration;

use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_identity_client::executor::IdentityStatus;
use ad4m_identity_client::flows::create::Created;
use ad4m_identity_client::flows::link::{Claimed, LinkFlow};
use ad4m_identity_client::flows::master::{
    complete_pending_mark, complete_taken, hold_mark, refresh_master, remove_master, retry_pushes,
    take_master, unlist_lost_master, Refreshed, Taken,
};
use ad4m_identity_client::flows::requests::{self, Answered};
use ad4m_identity_client::flows::restore::RestoreFlow;
use ad4m_identity_client::flows::revoke::{
    finish_revoke, revoke, revoke_and_rotate, PendingRevoke, Revoked,
};
use ad4m_identity_client::flows::rotate::Rotated;
use ad4m_identity_client::flows::unlink::unlink_key;
use ad4m_identity_client::record::{self, Change};
use ad4m_identity_client::vault::{MasterUse, Stored, Vault};
use ad4m_identity_client::{
    ClientError, Clock, ExecutorRpc, OsRandom, Secret, Standing, SystemClock, VaultError, VaultId,
    ViaExecutor, WithEncKey,
};
use ad4m_identity_core::link::{DeviceString, OfferKind, ShownBy, CONFIRM_GRACE_S, OFFER_TTL_S};
use ad4m_identity_core::record::{
    claims_master, DeviceEntry, DeviceKind, HoldsMaster as Holds, Place,
};
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{Event, Op};
use ad4m_ldk::identity::{DeviceRequest, DeviceRequestBody};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use tokio::sync::{broadcast, mpsc, oneshot};
use zeroize::Zeroizing;

use crate::enc::CustodyEncKey;
use crate::pending::Leaving;
use crate::seal::{self, PassphraseProblem};
use crate::vault::{DesktopVault, Unlocking};
// The steps the phone runs too (`ad4m-identity-steps`): make, restore, rotate with the words.
pub use ad4m_identity_steps::RestoreDevice;
use ad4m_identity_steps::{
    enrol_again, finish_restore, joined, linked_entry, listed, lock_out_of, record_note,
    revoke_again, rotate_with_words as rotate_words, without_denial, words_refused, MakeWords,
    NewDevice, PublishError, Refused, NOT_THESE_WORDS, WRONG_CONFIRM,
};

static CLOCK: SystemClock = SystemClock;
static RANDOM: OsRandom = OsRandom;

/// Runs `job` on the process's one keychain thread and completes when the job does.
///
/// The OS keychain and the Secret Service answer on the thread that calls them, and that call can
/// sit inside an unlock prompt. The custody task never makes the call. It waits on this thread,
/// and while it waits it can still select on Cancel and the claim deadline. The thread runs one
/// job at a time, so a second read stays queued behind the prompt instead of opening another.
/// The job is sent when this is called, which is when the future is first polled, not when the
/// future is built: a read kept queued behind another has not entered the keychain yet.
fn keychain_call<T: Send + 'static>(
    job: impl FnOnce() -> T + Send + 'static,
) -> impl std::future::Future<Output = T> {
    let (tx, rx) = oneshot::channel();
    keychain_sender()
        .send(Box::new(move || {
            let _ = tx.send(job());
        }))
        .expect("custody keychain thread");
    async move { rx.await.expect("custody keychain thread ended") }
}

fn keychain_sender() -> &'static std::sync::mpsc::Sender<Box<dyn FnOnce() + Send>> {
    static SENDER: std::sync::OnceLock<std::sync::mpsc::Sender<Box<dyn FnOnce() + Send>>> =
        std::sync::OnceLock::new();
    SENDER.get_or_init(|| {
        let (tx, rx) = std::sync::mpsc::channel::<Box<dyn FnOnce() + Send>>();
        std::thread::Builder::new()
            .name("custody-keychain".into())
            .spawn(move || {
                while let Ok(job) = rx.recv() {
                    job();
                }
            })
            .expect("custody keychain thread");
        tx
    })
}

/// How often a device that showed its code asks whether the holder confirmed, and how often the
/// flow asks a host whether its join is active.
const JOIN_POLL: Duration = Duration::from_secs(2);

/// A change the main window may ask for.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
pub enum IdentityStep {
    Create,
    /// The holder adds a server by an offer link it gives.
    AddDevice,
    /// The holder adds a host (the host Coasys runs, or any other by its address) as a device: the host's
    /// managed agent claims an offer, the person confirms the match code, and the key log lists the
    /// host's key (AR-05 4.5). Asks for an invite where the host wants one; the host's sign-up
    /// policy alone decides who joins. `invite`: the invite link the person pasted, or its secret
    /// (`hosted::invite_secret_for` reads it, and refuses a link for another host); its secret goes with the join only when
    /// the host wants an invite, so the invite screen shows only when the host refuses it.
    AddHostedDevice {
        host: crate::hosted::HostChoice,
        #[serde(default)]
        invite: Option<String>,
    },
    /// The holder adds a device by the code that device shows ("Enter code").
    ScanDevice,
    /// This computer, a device of no identity yet, shows its code for a holder to scan.
    ShowCode,
    /// Takes the master key waiting in this device's inbox.
    TakeMaster,
    /// Send again the master key whose delivery to another device did not go through.
    RetrySend,
    /// Asks a device that holds the master key to send it here (a `send-master` request).
    AskMaster,
    /// The holder answers a waiting request of another device.
    AnswerRequest {
        id: String,
    },
    /// Names a device in the private record.
    Rename {
        #[serde(rename = "keyId")]
        key_id: String,
    },
    /// Retires a device: its history stays valid.
    Unlink {
        #[serde(rename = "keyId")]
        key_id: String,
    },
    /// Revokes a device that was lost or stolen.
    Revoke {
        #[serde(rename = "keyId")]
        key_id: String,
    },
    /// Rotates the master key to the next one the 12 words make; this computer keeps it, and
    /// every other app that kept the old one is sent the new one.
    RotateMaster,
    /// On a computer of no identity: the 12 words give the identity back here, and lock out the
    /// devices the person ticks ("Restore with recovery phrase").
    Restore,
    /// Forgets this computer's copy of the master key ("Remove master key from this computer?",
    /// on sign out). Refused while it is the only copy.
    RemoveMaster,
    /// The holder adds a bot: [`IdentityStep::AddDevice`] with a bot offer, which the bot's
    /// executor claims. Its key joins the log with the bot mark.
    AddBot,
}

/// A key a `confirm-revoke` request asks to revoke, as the key log lists it: the key id and its
/// signing key's fingerprint ([`crate::keylog::fingerprint`]) say which key goes, and whether it
/// may still hold a valid master key is the log's ([`crate::keylog::device`]). `record_name`, what
/// the private record calls it, is secondary: any linked device can write it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct RevokeTarget {
    pub key_id: String,
    pub fingerprint: String,
    pub record_name: Option<String>,
    pub may_hold_master: bool,
}

/// What the identity window draws next. Only public data, except the words on `ShowWords`, which
/// is the one screen whose purpose is to show a secret — to the person, in this window.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "screen", rename_all = "kebab-case")]
pub enum Screen {
    /// The 12 words, to write on paper.
    ShowWords { words: Vec<String> },
    /// Ask for the words at these positions (from 1).
    ConfirmWords {
        positions: [usize; 2],
        error: Option<String>,
    },
    /// Choose the passphrase this computer keeps the master key behind (Linux).
    SetPassphrase { error: Option<String> },
    /// The passphrase, to unlock the master key for this step (Linux).
    EnterPassphrase { error: Option<String> },
    /// The identity exists, and this computer is its first device. `note`: the device list could
    /// not be written, and the mark is owed ([`MAKE_NOT_LISTED`]).
    IdentityReady {
        did: String,
        #[serde(rename = "keyId")]
        key_id: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        note: Option<String>,
    },
    /// The host asks for an invite. `error`: why the last one did not work. On this screen and
    /// the two after it, `host` is the name the host gives itself and `address` the URL the
    /// person opened: the name is the host's claim, the address is what they chose.
    HostInvite {
        host: String,
        address: String,
        error: Option<String>,
    },
    /// Nothing to ask: the window sends `WaitClaim`, and the host is asked to claim the offer.
    HostJoining { host: String, address: String },
    /// The host claimed the offer. Both show this code; the person confirms when they match.
    HostMatch {
        code: String,
        host: String,
        address: String,
    },
    /// The key log lists the host's key. `active`: the host serves the person now; false while it
    /// is still setting up, which the Devices page shows too. `note`: the device list could not
    /// be written, so the host is in the key log but not yet in the list.
    HostedAdded {
        host: String,
        active: bool,
        #[serde(skip_serializing_if = "Option::is_none")]
        note: Option<String>,
    },
    /// The offer link to give the new device, and its QR code as SVG. `bot`, here and on the two
    /// screens after it: the offer adds a bot.
    Offer {
        link: String,
        #[serde(rename = "qrSvg")]
        qr_svg: String,
        expires: u64,
        bot: bool,
    },
    /// Both devices show this code; the person confirms here when they match, naming the new
    /// device. `can_keep`: it may keep the master key, so the choice is offered. `own_name`: the
    /// private record does not name this computer yet, so its name is asked too.
    Match {
        code: String,
        hint: Option<String>,
        #[serde(rename = "canKeep")]
        can_keep: bool,
        #[serde(rename = "ownName")]
        own_name: bool,
        bot: bool,
        /// The new device's string says it is a browser: it is listed as one, and never
        /// keeps the master key.
        browser: bool,
    },
    /// The device was added (`add` published). `master_sent`: the master key is in its inbox.
    /// `note`: what did not happen yet (the master key, the device's name), in words.
    Linked {
        seq: u64,
        #[serde(rename = "masterSent")]
        master_sent: bool,
        note: Option<String>,
        bot: bool,
    },
    /// The holder: paste (or type) the code the new device shows.
    EnterCode { error: Option<String> },
    /// The offer went to the new device's inbox; waiting for it to claim it.
    CodeSent { expires: u64 },
    /// The new device: its code (`coasys:device:1:…`) and the code as a QR code, SVG.
    DeviceCode {
        code: String,
        #[serde(rename = "qrSvg")]
        qr_svg: String,
        expires: u64,
    },
    /// The new device claimed the holder's offer: the code the holder shows too, and the identity.
    /// `needs_accept`: the executor records the identity as its operator only once the person
    /// accepts it here too ([`StepInput::Accept`]), as on a first run. `accepted`: they did;
    /// `confirmed`: the other device confirmed, and this one waits only for the accept.
    DeviceMatch {
        code: String,
        did: String,
        #[serde(rename = "needsAccept")]
        needs_accept: bool,
        accepted: bool,
        confirmed: bool,
    },
    /// The holder confirmed: this computer is a device of `did`.
    Joined {
        did: String,
        #[serde(rename = "keyId")]
        key_id: String,
    },
    /// This computer keeps the master key of `did` now.
    MasterTaken { did: String, note: Option<String> },
    /// A request of another device, before the person answers it. Who asks comes from the key
    /// log, not the record any device can write: `key_id`, the poster's key; `fingerprint`, its
    /// signing key as the log lists it ([`crate::keylog::fingerprint`]); `code`, the request's
    /// code (the match code of the request id and that key), which the asking device shows too.
    /// `device`: the name the record gives it, secondary; `targets`: for `confirm-revoke`, the
    /// keys it asks to revoke, each as the log lists it ([`RevokeTarget`]).
    Request {
        id: String,
        kind: &'static str,
        #[serde(rename = "keyId")]
        key_id: String,
        fingerprint: String,
        code: String,
        device: String,
        targets: Vec<RevokeTarget>,
        passphrase: bool,
        error: Option<String>,
    },
    /// The request was answered: the master key sent, or the keys revoked.
    RequestAnswered {
        kind: &'static str,
        device: String,
        note: Option<String>,
    },
    /// The request for the master key is posted: this device's key, its fingerprint and the
    /// request's code, as the device that answers shows them.
    Asked {
        #[serde(rename = "keyId")]
        key_id: String,
        fingerprint: String,
        code: String,
    },
    /// Name a device.
    Rename {
        #[serde(rename = "keyId")]
        key_id: String,
        name: String,
        error: Option<String>,
    },
    Renamed {
        #[serde(rename = "keyId")]
        key_id: String,
        name: String,
    },
    /// What unlinking will do, before it is done.
    UnlinkConfirm {
        #[serde(rename = "keyId")]
        key_id: String,
        passphrase: bool,
        error: Option<String>,
    },
    /// The key was unlinked (`unlink` published).
    Unlinked {
        #[serde(rename = "keyId")]
        key_id: String,
        seq: u64,
    },
    /// What revoking will do, before it is done.
    RevokeConfirm {
        #[serde(rename = "keyId")]
        key_id: String,
        /// The record's name of the device, when it names it: the window shows it before the key id.
        name: Option<String>,
        /// The device may still hold a valid master key: the key log let it keep one
        /// ([`may_hold_master`]), and a revoke leaves such a copy valid until the master key is
        /// rotated.
        #[serde(rename = "mayHoldMaster")]
        may_hold_master: bool,
        /// Whether "Also replace master key" starts ticked: when the device may hold a copy.
        rotate: bool,
        passphrase: bool,
        error: Option<String>,
    },
    /// Type the 12 words, for `purpose`: `rotate`, `restore`, `revoke` (a revoke that also
    /// rotates the master key) or `answer` (a request that asks for that). `error`: why the
    /// words typed last were refused; `position`: the word it names, from 1. The words typed are
    /// never sent back, on this screen or any later one.
    EnterWords {
        purpose: &'static str,
        error: Option<String>,
        position: Option<usize>,
    },
    /// The devices of the identity the words restore, to pick the ones to lock out (`lockOut`
    /// ticked by default for apps). `note`: why they show by key id only, when they do.
    RestoreDevices {
        did: String,
        devices: Vec<RestoreDevice>,
        note: Option<String>,
    },
    /// The master key was rotated (`rotate` published): `index` is the new master's,
    /// `revoked` the keys the same event revoked. `note`: what did not happen yet.
    MasterRotated {
        index: u32,
        revoked: Vec<String>,
        note: Option<String>,
    },
    /// The master key WAS rotated (`rotate` published: master `index` is current, and every
    /// copy of the one before it stopped working), but this computer could not keep the new one
    /// (`reason`). Not a last screen: [`StepInput::TryAgain`] asks for the 12 words again and
    /// rotates the master key once more, with a key this computer keeps. `note`: what else did
    /// not happen yet.
    MasterNotKept {
        index: u32,
        revoked: Vec<String>,
        reason: String,
        note: Option<String>,
    },
    /// The master key WAS rotated (master `index` is current) but the revoke that follows the
    /// rotation was not published: the devices `key_ids` are not revoked yet. `reason`: why, in
    /// words (the store's refusal of the time, when that was it). Not a last screen:
    /// [`StepInput::RetryRevoke`] publishes only the revoke, from a `since` the person may correct.
    /// `needs_words`: the 12 words are asked again first (a restore holds them still).
    RotatedNotRevoked {
        index: u32,
        #[serde(rename = "keyIds")]
        key_ids: Vec<String>,
        /// The record's name of each of `key_ids`, in the same order: `None` where it names none.
        names: Vec<Option<String>>,
        reason: String,
        #[serde(rename = "needsWords")]
        needs_words: bool,
    },
    /// A restore's rotation is published (the identity `did` is restored and `revoked` are locked
    /// out), but this computer is not linked to it yet (`reason`). Not a last screen:
    /// [`StepInput::TryAgain`] links it again, without the words.
    RestoreNotLinked {
        did: String,
        revoked: Vec<String>,
        reason: String,
    },
    /// The identity is back on this computer, which signs as `key_id` and keeps the new master.
    Restored {
        did: String,
        name: String,
        #[serde(rename = "keyId")]
        key_id: String,
        revoked: Vec<String>,
        note: Option<String>,
    },
    /// What removing the master key from this computer does, before it is done.
    RemoveMaster { error: Option<String> },
    /// This computer no longer keeps the master key.
    MasterRemoved,
    /// The key was revoked (`revoke` published).
    Revoked {
        #[serde(rename = "keyId")]
        key_id: String,
        seq: u64,
    },
    /// The master key left on the retry list was sent.
    MasterSent,
    /// An identity made here earlier that the store refused for good: why, and the way out —
    /// discard it ([`StepInput::Discard`]) or cancel.
    PendingRefused { did: String, message: String },
    /// The step stopped. Nothing was published unless the message says so.
    Failed { message: String },
    /// The email check before a new identity runs on the identity services' page, in the system
    /// browser. `urlOpened`: the browser was asked to open it (when not, the window says so, and
    /// [`StepInput::OpenEmailPage`] asks again). `note`: why the check starts again. The window
    /// sends [`StepInput::WaitEmailCheck`] and draws the screen until it is answered; Cancel
    /// ends the step. `discard`: the check is of an identity already made here and kept (the
    /// store wants a token for it), and [`StepInput::Discard`] is accepted: it asks to forget
    /// that identity (the same confirmation as for one the store refused for good).
    CheckEmailInBrowser {
        #[serde(rename = "urlOpened")]
        url_opened: bool,
        note: Option<String>,
        discard: bool,
    },
    /// The email page was not answered in time. [`StepInput::OpenEmailPage`] starts the check
    /// again, with a new page and the same DID.
    EmailCheckTimedOut,
}

impl Screen {
    /// How the step ended, once the screen is a last one.
    pub fn outcome(&self) -> Option<StepOutcome> {
        match self {
            Screen::IdentityReady { .. }
            | Screen::Linked { .. }
            | Screen::Unlinked { .. }
            | Screen::Revoked { .. }
            | Screen::Joined { .. }
            | Screen::MasterTaken { .. }
            | Screen::MasterSent
            | Screen::RequestAnswered { .. }
            | Screen::Asked { .. }
            | Screen::Renamed { .. }
            | Screen::MasterRotated { .. }
            | Screen::Restored { .. }
            | Screen::MasterRemoved
            | Screen::HostedAdded { .. } => Some(StepOutcome::Done),
            Screen::Failed { .. } => Some(StepOutcome::Failed),
            _ => None,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub enum StepOutcome {
    Done,
    Cancelled,
    Failed,
}

/// A secret the identity window typed (a word, the 12 words, a passphrase), as a [`StepInput`]
/// carries it: wiped when it is dropped, so an input that is refused, cancelled or never read is
/// wiped too. [`TypedSecret::take`] moves the text into the `Secret` a flow holds, without a copy.
pub struct TypedSecret(Zeroizing<String>);

impl TypedSecret {
    /// The text, moved out: the caller wipes it (a `Secret` does).
    pub fn take(mut self) -> String {
        std::mem::take(&mut *self.0)
    }

    pub fn expose(&self) -> &str {
        &self.0
    }

    /// Moved into the `Secret` a flow takes.
    pub fn into_secret(self) -> Secret<String> {
        Secret::new(self.take())
    }
}

impl From<String> for TypedSecret {
    fn from(text: String) -> Self {
        TypedSecret(Zeroizing::new(text))
    }
}

impl From<&str> for TypedSecret {
    fn from(text: &str) -> Self {
        TypedSecret::from(text.to_string())
    }
}

impl<'de> Deserialize<'de> for TypedSecret {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        String::deserialize(deserializer).map(TypedSecret::from)
    }
}

/// One input from the identity window.
///
/// Words and passphrases arrive as [`TypedSecret`]s, wiped when dropped, whether the step reads them,
/// refuses them or is cancelled first. The copies before them are not this crate's to wipe: the
/// window's fields, the host's IPC message, the JSON line (which the sidecar reads into a buffer it
/// wipes, `sidecar::serve`), and what serde buffers to find `kind` and to unescape a string that
/// has escapes (the 12 words never do). See `ad4m-custody/AGENTS.md`.
#[derive(Deserialize)]
#[serde(tag = "kind", rename_all = "kebab-case")]
pub enum StepInput {
    WordsWritten,
    Words {
        answers: [TypedSecret; 2],
    },
    Passphrase {
        passphrase: TypedSecret,
        confirm: Option<TypedSecret>,
    },
    /// Wait for the new device to claim the offer (resolves with `Match`).
    WaitClaim,
    /// The codes match: sign the `add`, with the new device's name, whether it keeps the master
    /// key too (offered only on a `Match` with `canKeep`), and this computer's own name when
    /// the `Match` asked for it. Each may be left out.
    #[serde(rename_all = "camelCase")]
    Confirm {
        #[serde(default)]
        name: Option<String>,
        #[serde(default)]
        keep_master: bool,
        #[serde(default)]
        this_name: Option<String>,
    },
    /// On `HostInvite`: the invite link, or its secret alone.
    Invite {
        code: String,
    },
    /// The code the new device shows, pasted.
    Code {
        code: String,
    },
    /// The new device: wait for a holder's offer (resolves with `DeviceMatch`).
    WaitLink,
    /// The new device: wait for the holder to confirm (resolves with `Joined`, or with
    /// `DeviceMatch` once the holder confirmed a claim that still waits for [`StepInput::Accept`]).
    WaitJoin,
    /// The new device, on a `DeviceMatch` with `needsAccept`: the person accepts the identity, and
    /// the executor may record it as its operator (`identity.acceptJoin`). Sent while a `WaitJoin`
    /// waits: that one resolves with the accepted `DeviceMatch`, and this one follows the join to
    /// its end (resolves with `Joined`).
    Accept,
    /// Yes to the request, with the passphrase where the computer needs one.
    Answer {
        passphrase: Option<TypedSecret>,
    },
    /// The device's new name.
    Name {
        name: String,
    },
    /// Unlink, with the passphrase where the computer needs one.
    Unlink {
        passphrase: Option<TypedSecret>,
    },
    /// Revoke, with the passphrase where the computer needs one, and the time (ms since the epoch)
    /// from which the key is no longer trusted; none is the revoke's own time. `rotate`: also
    /// rotate the master key, which asks for the 12 words next; the rotation comes first and the
    /// revoke follows as its own event, which carries the same `since`.
    Revoke {
        passphrase: Option<TypedSecret>,
        #[serde(default)]
        rotate: bool,
        since: Option<u64>,
    },
    /// The 12 words, as typed: one string, the words separated by spaces.
    TwelveWords {
        words: TypedSecret,
    },
    /// The devices to lock out of a restore (key ids of `RestoreDevices`), and this computer's
    /// name.
    #[serde(rename_all = "camelCase")]
    LockOut {
        key_ids: Vec<String>,
        #[serde(default)]
        name: Option<String>,
        /// The time (ms since the epoch) from which the locked-out devices are no longer trusted;
        /// none is the revoke's own time.
        #[serde(default)]
        since: Option<u64>,
    },
    /// On `RotatedNotRevoked`: publish the revoke the rotation left, from `since` (the person may
    /// have corrected it; none is the revoke's own time).
    RetryRevoke {
        #[serde(default)]
        since: Option<u64>,
    },
    /// Yes on `RemoveMaster`.
    Remove,
    /// Forget the identity on `PendingRefused`, which can never be published. On
    /// `CheckEmailInBrowser` with `discard` set: ask to forget the pending identity (answered
    /// with `PendingRefused`, whose `Discard` does it).
    Discard,
    /// On `MasterNotKept` (type the 12 words again) or `RestoreNotLinked` (link this computer
    /// again).
    TryAgain,
    /// On `CheckEmailInBrowser`: wait for the page's answer. Answered with the screen of the
    /// step after the check (the window sends it once, right after it draws the waiting screen).
    WaitEmailCheck,
    /// On `CheckEmailInBrowser`: open the same page again, in the browser (answered with the
    /// same screen, `urlOpened` set). On `EmailCheckTimedOut`: start the check again.
    OpenEmailPage,
}

impl std::fmt::Debug for StepInput {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Never prints a word or a passphrase.
        let name = match self {
            StepInput::WordsWritten => "words-written",
            StepInput::Words { .. } => "words",
            StepInput::Passphrase { .. } => "passphrase",
            StepInput::WaitClaim => "wait-claim",
            StepInput::Confirm { .. } => "confirm",
            StepInput::Invite { .. } => "invite",
            StepInput::Code { .. } => "code",
            StepInput::WaitLink => "wait-link",
            StepInput::WaitJoin => "wait-join",
            StepInput::Accept => "accept",
            StepInput::Answer { .. } => "answer",
            StepInput::Name { .. } => "name",
            StepInput::Unlink { .. } => "unlink",
            StepInput::Revoke { .. } => "revoke",
            StepInput::TwelveWords { .. } => "twelve-words",
            StepInput::LockOut { .. } => "lock-out",
            StepInput::RetryRevoke { .. } => "retry-revoke",
            StepInput::Remove => "remove",
            StepInput::Discard => "discard",
            StepInput::TryAgain => "try-again",
            StepInput::WaitEmailCheck => "wait-email-check",
            StepInput::OpenEmailPage => "open-email-page",
        };
        f.write_str(name)
    }
}

/// What the main window may know: public facts about the identity, never a secret.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct CustodyPublic {
    pub did: Option<String>,
    pub holds_master: Option<HoldsMaster>,
    pub unlock: &'static str,
    /// Why no identity step can run on this computer, in words a person reads; `None` when they
    /// can. Set when the executor answers `identity.status` with no identity store, or with one it
    /// trusts no key for, so nothing it publishes could take ([`NO_STORE`]); and when the executor
    /// answers but this computer's store cannot read the key that opens what is sent to it
    /// ([`enc_key_unkept`]). `None` while the executor does not answer, since nothing is known
    /// then (a step asks again).
    pub blocked: Option<String>,
    /// The devices the private record names, by key id. Empty before the first record write, or
    /// when the record cannot be read now.
    pub devices: Vec<DeviceName>,
    /// The revoked or unlinked keys that may still hold a valid master key, from the key log
    /// ([`crate::keylog::ended_holders`]): the record drops a key's entry when it ends, and neither
    /// a revoke nor an unlink rotates the master key. Empty when the log cannot be read now.
    pub ended_holders: Vec<String>,
    /// The requests of other devices waiting in the identity's box.
    pub requests: Vec<RequestView>,
    /// A master key waits in this computer's inbox ("Accept master key"). Never set by an owed
    /// record mark ([`CustodyPublic::record_owed`]): nothing was sent to this computer then.
    pub master_waiting: bool,
    /// This computer keeps the master key but the private record does not say so yet: the mark
    /// is owed ([`receipt_owed`]), as when a make's record write failed. [`IdentityStep::TakeMaster`]
    /// makes it ([`repair_mark_on`]).
    pub record_owed: bool,
    /// Another device provably holds the current master key ([`crate::keylog::another_copy`]):
    /// its record entry, its own holder fact and the key log all say so. What the unlink confirm
    /// warns by: the record's `holdsMaster` alone is any linked device's to write. False when the
    /// record or the log cannot be read now.
    pub another_copy: bool,
    /// The address of the host Coasys runs ([`crate::hosted::coasys_url`]), for the window's tenant view of it.
    pub coasys_host_url: String,
    /// The key log lets this computer keep the master key but lists an enc key for it that is not
    /// the one kept here ([`CustodyEncKey`]): lost or replaced. Nothing sealed to this computer
    /// opens any more — no master key it is sent, no device list — and that key cannot be made
    /// again, so the person revokes this computer from a device that holds the master key and
    /// links it again ([`ENC_MISMATCH`]).
    pub enc_mismatch: bool,
    /// The DID of an identity made on this computer whose publish is not confirmed: its master key
    /// and incept are kept here. A state read does not publish it: [`IdentityStep::Create`] does.
    /// `None` once it is published, when there is none, and while the executor does not answer
    /// (whose it is cannot be told then).
    pub pending: Option<String>,
    /// This computer holds the master key and its retry list still has a device to send it to
    /// ([`IdentityStep::RetrySend`]).
    pub unsent: bool,
    /// This computer still holds the master key of an identity it unlinked itself from: deleting
    /// it failed or has not run ([`CustodyHandle::forget_unlinked`]).
    pub master_left: bool,
}

/// What the person reads when [`CustodyPublic::enc_mismatch`] is set.
pub const ENC_MISMATCH: &str =
    "This computer has lost the key that opens your master key and your device list, so it can \
     no longer receive either. On a device that holds your master key, lock out this computer, then \
     link it again.";

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct HoldsMaster {
    /// The index the kept item carries (`Vault::master_index`); `None` when it does not say
    /// (an item kept before the index was kept with it).
    pub index: Option<u32>,
}

/// One device of the private record: its name and whether it holds the master key (`false`,
/// `"offered"`: waiting in its inbox, `true`).
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct DeviceName {
    pub key_id: String,
    pub name: String,
    pub kind: DeviceKind,
    pub holds_master: Holds,
}

/// One waiting request, as the main window lists it: never its signed parts.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct RequestView {
    pub id: String,
    /// `send-master` or `confirm-revoke`.
    pub kind: String,
    /// The key id of the device that posted it.
    pub by: String,
    /// For `confirm-revoke`: the keys it asks to revoke.
    pub key_ids: Vec<String>,
    pub expires: u64,
}

/// Where the executor's RPC is, and the custody credential for it. Nothing else of the executor: the
/// identity store it uses, and whether it trusts it, are asked of it (`identity.status`).
#[derive(Clone)]
pub struct ExecutorAddress {
    /// `http://127.0.0.1:<port>`
    pub url: String,
    /// The credential custody calls the executor with: the custody credential the executor's custody
    /// channel admits (the sidecar's on Electron, `with_custody_channel`'s on Tauri), never the admin
    /// credential the main window holds.
    pub credential: Arc<str>,
}

impl std::fmt::Debug for ExecutorAddress {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ExecutorAddress")
            .field("url", &self.url)
            .finish_non_exhaustive()
    }
}

/// Why the handle could not answer.
#[derive(Debug, thiserror::Error, PartialEq, Eq)]
pub enum CustodyError {
    #[error("a step is already open")]
    Busy,
    #[error("no step is open")]
    NoStep,
    #[error("that input does not belong to this screen")]
    WrongInput,
    #[error("the custody service stopped")]
    Stopped,
    /// A command that opens no window could not do what it was asked.
    #[error("{0}")]
    Failed(String),
}

/// Where a cancel is answered: `None` once the step ended, else the screen to show instead
/// ([`CustodyHandle::cancel`]).
type CancelReply = oneshot::Sender<Option<Screen>>;

/// Where the main window's state request is answered ([`CustodyHandle::public_state`]).
type PublicReply = oneshot::Sender<CustodyPublic>;

enum Request {
    Start(IdentityStep, oneshot::Sender<Result<Screen, CustodyError>>),
    Step(StepInput, oneshot::Sender<Result<Screen, CustodyError>>),
    Cancel(CancelReply),
    Public(PublicReply),
    Forget(ForgetReply),
}

/// Where [`CustodyHandle::forget_unlinked`] is answered.
type ForgetReply = oneshot::Sender<Result<(), CustodyError>>;

/// The `Send` handle to the custody thread.
#[derive(Clone)]
pub struct CustodyHandle {
    tx: mpsc::UnboundedSender<Request>,
}

impl CustodyHandle {
    async fn ask<T>(
        &self,
        make: impl FnOnce(oneshot::Sender<T>) -> Request,
    ) -> Result<T, CustodyError> {
        let (tx, rx) = oneshot::channel();
        self.tx.send(make(tx)).map_err(|_| CustodyError::Stopped)?;
        rx.await.map_err(|_| CustodyError::Stopped)
    }

    pub async fn start(&self, step: IdentityStep) -> Result<Screen, CustodyError> {
        self.ask(|tx| Request::Start(step, tx)).await?
    }

    pub async fn step(&self, input: StepInput) -> Result<Screen, CustodyError> {
        self.ask(|tx| Request::Step(input, tx)).await?
    }

    /// Ends the open step, wiping what it held. Harmless with none open, and a stopped service
    /// holds none. `None` once the step ended; a step that could not be ended answers the screen to
    /// show instead, and the window stays: a new device whose claim had already joined shows
    /// `Joined`, and one whose cancel the executor did not confirm says so ([`cancel_join`]). A
    /// cancel sent while another is still waiting on the executor gets that one's answer
    /// ([`cancel_claim`]).
    pub async fn cancel(&self) -> Option<Screen> {
        self.ask(Request::Cancel).await.unwrap_or(None)
    }

    /// What the main window may know. It publishes and pushes nothing, and takes no master key that
    /// waits; after a rotation it brings the kept master key up to the log ([`refresh_stale`]).
    pub async fn public_state(&self) -> Result<CustodyPublic, CustodyError> {
        self.ask(Request::Public).await
    }

    /// Deletes the master key of an identity this computer has unlinked itself from, and what
    /// goes with it. The main window calls it before a self-unlink, which notes the key that is
    /// leaving while the executor still says whose it is; after it, which deletes; and again for
    /// a delete that failed ([`forget_unlinked_on`]). Opens no window; refused with a step open.
    pub async fn forget_unlinked(&self) -> Result<(), CustodyError> {
        self.ask(Request::Forget).await?
    }
}

/// Starts the custody thread.
pub fn spawn(vault: impl Into<Arc<DesktopVault>>, executor: ExecutorAddress) -> CustodyHandle {
    let vault = vault.into();
    let (tx, rx) = mpsc::unbounded_channel();
    std::thread::Builder::new()
        .name("custody".into())
        .spawn(move || {
            let runtime = tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()
                .expect("custody runtime");
            runtime.block_on(serve(vault, executor, rx));
        })
        .expect("custody thread");
    CustodyHandle { tx }
}

type Rx = mpsc::UnboundedReceiver<Request>;

/// The executor, with every call that needs this computer's enc key answered here
/// ([`WithEncKey`] over [`CustodyEncKey`]): the master key waiting, the inbox's kinds, the record
/// key, and the `enc` a claim, a device or an incept names. The executor's device key, which the
/// key is kept for, is asked first.
async fn connect(
    address: &ExecutorAddress,
    vault: &Arc<DesktopVault>,
) -> Result<ViaExecutor<WithEncKey<WsRpcClient>>, String> {
    let (rpc, device_key) = reach(address).await?;
    with_enc_key(rpc, &device_key, vault).await
}

/// What a step says while the executor does not answer.
const STARTING: &str =
    "The identity service on this computer is still starting. Try again in a moment.";

/// The executor's RPC and the device key it reports; [`STARTING`] while it does not answer.
async fn reach(address: &ExecutorAddress) -> Result<(WsRpcClient, String), String> {
    let rpc = WsRpcClient::connect(&address.url, &address.credential)
        .await
        .map_err(|_| STARTING.to_string())?;
    let status: Value = ExecutorRpc::call(&rpc, "identity.status", json!({}))
        .await
        .map_err(|_| STARTING.to_string())?;
    let device_key = status["deviceKey"]
        .as_str()
        .ok_or_else(|| STARTING.to_string())?
        .to_string();
    Ok((rpc, device_key))
}

/// `rpc` behind this computer's enc key for `device_key`, kept in the vault's store and made when
/// none is; the words of [`enc_key_unkept`] when the store cannot keep or read it. For a step the
/// person started: a state read makes none ([`public_state_reached`]). The key is claimed off the
/// custody task ([`keychain_call`]): the claim can sit inside the keychain's unlock prompt, and the
/// task must stay free to answer Cancel and the claim deadline meanwhile.
async fn with_enc_key<R: ExecutorRpc>(
    rpc: R,
    device_key: &str,
    vault: &Arc<DesktopVault>,
) -> Result<ViaExecutor<WithEncKey<R>>, String> {
    let (store, device_key) = (vault.shared_store(), device_key.to_string());
    let enc = keychain_call(move || CustodyEncKey::for_device(store, &device_key))
        .await
        .map_err(|e| enc_key_unkept(&e))?;
    Ok(behind(rpc, enc))
}

/// `rpc` with the calls that need an enc key answered with `enc`.
fn behind<R: ExecutorRpc>(rpc: R, enc: CustodyEncKey) -> ViaExecutor<WithEncKey<R>> {
    ViaExecutor::new(WithEncKey::new(rpc, Box::new(enc), Box::new(SystemClock)))
}

/// What the person reads when this computer's store cannot keep or read its enc key: every step
/// stops there, and the main window says so rather than calling the executor offline.
fn enc_key_unkept(e: &VaultError) -> String {
    format!("This computer couldn't keep the key that opens your master key: {e}")
}

/// What a step says when the store serves an older interface than this build needs
/// (`StoreInfo::outdated`), before the step starts.
pub const OUTDATED_STORE: &str =
    "The identity service is out of date, so this computer can't make \
     or change an identity yet. Ask whoever runs it to update it, then try again. Nothing was \
     changed.";

/// Why no step can run with the store `status` reports: it is out of date, or the executor trusts
/// no key for it ([`NO_STORE`]); `None` when it is usable. Out of date comes first: its answers
/// would be refused mid-way.
fn store_block(status: &IdentityStatus) -> Option<&'static str> {
    match &status.store {
        Some(store) if store.outdated => Some(OUTDATED_STORE),
        Some(store) if store.trusted => None,
        _ => Some(NO_STORE),
    }
}

/// What a step says when the executor has no identity store it can use — its universe names none,
/// or it was given a store URL without that store's key — before the step starts and whenever the
/// executor refuses for that reason (`no-store-keys`).
pub const NO_STORE: &str =
    "This universe has no identity store, or a store URL without its key, so this computer can't \
     make or change an identity. Nothing was changed.";

/// The store a step publishes through, which an offer names: the one `identity.status` reports the
/// executor uses (its config's, else its universe seed's), when it trusts a key for it. Else the
/// step's refusal, before words are made, an offer is opened or a key is unlocked: without a
/// trusted key the executor accepts no head from the store, and every publish is refused.
async fn trusted_store<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Result<String, Screen> {
    match executor.status().await {
        Ok(status) => match store_block(&status) {
            Some(message) => Err(Screen::Failed {
                message: message.into(),
            }),
            None => Ok(status.store.map(|store| store.url).unwrap_or_default()),
        },
        Err(e) => Err(failed(&ClientError::from(e))),
    }
}

/// The executor refused because it trusts no identity store key (`identity.storeKeys`).
fn names_no_store(e: &ClientError) -> bool {
    matches!(e, ClientError::Rpc(e) if e.code == 503 && e.message.starts_with("no-store-keys"))
}

/// A step stopped because this computer lost its count of the changes to the master key it keeps
/// (`custody-epochs.json`, or an identity's entry in it, gone from the custody folder). The way
/// back is the words-gated recovery (`ad4m_identity_steps::recover_lost_epoch`): in "Replace master key"
/// ([`rotate_with_words`]) on a linked computer, in "Restore with recovery phrase"
/// ([`restore_on`]) on one not linked yet.
const LOST_EPOCH: &str = "This computer lost track of changes to its master key, so it won't \
     change or remove the key. Your master key is still here. To fix this, go to Settings > \
     Devices and choose Replace master key, or Restore with recovery phrase if this computer \
     isn't linked.";

/// A step stopped because the keyring this computer keeps keys in is locked
/// ([`crate::store::is_keyring_locked`]): it asked to be unlocked and nobody answered in time, or
/// the person dismissed the prompt. The store stops waiting, so custody is never held by a prompt.
const KEYRING_LOCKED_WORDS: &str = "Your keyring is locked. Unlock it when your desktop asks \
     for its password, or in Passwords and Keys, then try again. Nothing was changed.";

/// Why a master key is not removed from this computer.
const ONLY_COPY: &str = "This computer has the only copy of your master key. Send it to another \
     device before you remove it here. Nothing was removed.";

/// Why a key an earlier version kept, with nothing to say which master it is, is neither
/// removed nor rotated.
const UNKNOWN_KEY: &str = "The master key saved on this computer doesn't say which key it \
     is, so it can't be replaced or removed here. Nothing changed. Delete it by hand from your \
     keychain or this app's custody folder.";

/// Said on the remove screen when a removal stopped at a call that was not answered.
const REMOVE_UNFINISHED: &str = "Your master key is still on this computer: removing it didn't \
     finish. Try again.";

/// Why \"Remove from this computer\" did not end with the key gone.
const STILL_KEPT: &str = "Your master key is still on this computer: it changed while it was \
     being removed. Check Devices and try again.";

const STAGED_NEWER: &str =
    "Another app on this computer is replacing your master key. Try again in a moment.";

const CUSTODY_MOVED: &str =
    "What this computer keeps of your master key changed meanwhile. Try again.";

/// Words a person reads, for each way a flow stops.
fn failed(e: &ClientError) -> Screen {
    let message = match e {
        e if names_no_store(e) => NO_STORE.into(),
        ClientError::Vault(VaultError::Cancelled) => {
            "The unlock was cancelled. Nothing changed.".into()
        }
        ClientError::Vault(VaultError::NotFound) => {
            "This computer doesn't keep your master key.".into()
        }
        ClientError::Vault(e) if crate::pending::is_lost_epoch(e) => LOST_EPOCH.into(),
        ClientError::Vault(e) if crate::store::is_keyring_locked(e) => KEYRING_LOCKED_WORDS.into(),
        ClientError::Vault(VaultError::Unavailable(why)) => {
            format!("This computer couldn't keep your master key: {why}")
        }
        // Another app's rotation staged a later key: nothing of this one was written over it.
        ClientError::Vault(VaultError::StagedNewer { .. }) => STAGED_NEWER.into(),
        // Another step or app changed what this computer keeps while this one ran.
        ClientError::CustodyMoved | ClientError::HolderFactSuperseded => CUSTODY_MOVED.into(),
        ClientError::HasIdentity(did) => format!("This computer already speaks for {did}."),
        ClientError::CreatePending(did) => format!(
            "{did} was made on this computer and is still being finished. Open this step again \
             to finish it; no other identity can be made here until it is."
        ),
        ClientError::OfferEnded(state) => {
            format!("The link ended ({state}) before it was confirmed. Nothing was added.")
        }
        ClientError::NotAKeeper(_) => "That device can't have the master key. Only the app on \
                                       a computer or phone can. Nothing was sent."
            .into(),
        ClientError::Poster(why) => {
            log::warn!("custody: the request does not check out: {why}");
            "This request couldn't be verified. Nothing changed.".into()
        }
        ClientError::NeedsWords => {
            "This also replaces your master key, which needs your recovery phrase.".into()
        }
        // Never the word itself, nor the list word nearest it: either may be one of the 12.
        ClientError::Words(e) => words_refused(e).0,
        ClientError::NotTheseWords(_) => NOT_THESE_WORDS.into(),
        ClientError::LogBusy => "Another device kept changing your identity. Nothing \
                                 changed. Try again in a moment."
            .into(),
        ClientError::OnlyCopy => ONLY_COPY.into(),
        // Both are refused before the master key signs anything.
        ClientError::ServedLog { .. } | ClientError::LogBehind { .. } => {
            log::warn!("custody: the key log served is behind: {e}");
            "This computer got an old copy of your identity. Nothing was signed. Try again in a \
             moment."
                .into()
        }
        ClientError::ForkedLog { .. } => {
            log::warn!("custody: the key log served is another branch: {e}");
            "Your identity doesn't match the one this computer saw before. Nothing was signed."
                .into()
        }
        // The store may hold the write: its answer did not prove it.
        ClientError::WriteReceipt(why) => {
            log::warn!("custody: the record write was not confirmed: {why}");
            "Saved, but this device couldn't confirm it. Try again.".into()
        }
        ClientError::Record(ad4m_identity_core::record::RecordError::StaleHolderFact {
            ..
        }) => {
            log::warn!("custody: the device list served is behind: {e}");
            "This computer got an old copy of your device list. Try again in a moment.".into()
        }
        // Nothing was signed after the read that refused, but an earlier step of this flow
        // (a rotation whose reply was lost) may stand: do not say that nothing changed.
        ClientError::NewerFormat { .. } => ad4m_identity_steps::NEWER_FORMAT.to_string(),
        ClientError::RotatedNotRevoked { pending, cause } => {
            let rotated = format!(
                "Your master key was replaced (master #{}), but the devices aren't locked out yet.",
                pending.index
            );
            match **cause {
                ClientError::NewerFormat { .. } => {
                    format!("{rotated} {}", ad4m_identity_steps::NEWER_FORMAT)
                }
                _ => rotated,
            }
        }
        ClientError::RecordBusy => {
            "Another device is changing your device list. Try again in a moment.".into()
        }
        ClientError::SignedMeanwhile { .. } => {
            "Another change to your identity finished first. Nothing was sent. Try again.".into()
        }
        ClientError::Rpc(e) => ad4m_identity_steps::rpc_sentence(e),
        other => other.to_string(),
    };
    Screen::Failed {
        message: a_sentence(message),
    }
}

/// `message`, ending as a sentence: the executor's and the vault's own answers are quoted as they
/// come, without a stop, and another sentence may follow (`unfinished`).
fn a_sentence(mut message: String) -> String {
    let trimmed = message.trim_end().len();
    message.truncate(trimmed);
    if !message.ends_with(['.', '!', '?']) {
        message.push('.');
    }
    message
}

/// The custody thread: one step at a time, and the main window's state read beside whatever runs
/// ([`StateReads`]). The reads outlive the flow that took them: one still under way when a step
/// ends is kept here and polled beside the next request, so a stalled read holds no later request,
/// and every state request is answered once its read ends.
async fn serve(vault: Arc<DesktopVault>, address: ExecutorAddress, mut rx: Rx) {
    let mut reads = StateReads::new(&vault, &address);
    while let Some(next) = idle(&mut reads, &mut rx).await {
        match next {
            Next::Step(step, reply) => run_step(step, &mut reads, &mut rx, &mut Some(reply)).await,
            Next::Forget(reply) => run_forget(&mut reads, &mut rx, reply).await,
        }
    }
    reads.finish().await;
}

/// What the idle service does next.
enum Next {
    Step(IdentityStep, oneshot::Sender<Result<Screen, CustodyError>>),
    Forget(ForgetReply),
}

/// [`CustodyHandle::forget_unlinked`], with the state read going on beside it and, as with a step
/// open, no step started meanwhile.
async fn run_forget(reads: &mut StateReads<'_>, rx: &mut Rx, reply: ForgetReply) {
    let (vault, address) = (reads.vault, reads.address);
    let (to_flow, mut flow_rx) = mpsc::unbounded_channel();
    let forget = async {
        let done = match reach(address).await {
            Ok((rpc, _)) => forget_unlinked_on(&ViaExecutor::new(rpc), vault).await,
            Err(message) => Err(message),
        };
        if let Err(message) = &done {
            log::warn!("custody: the master key is not deleted yet: {message}");
        }
        let _ = reply.send(done.map_err(CustodyError::Failed));
    };
    beside(reads, rx, to_flow, forget).await;
    refuse_late(reads, &mut flow_rx);
}

/// While the executor speaks for an identity, notes this computer's key as one that may be leaving
/// it ([`Leaving`]); deletes nothing of that identity. For each key noted before whose identity the
/// executor no longer speaks for, and which that identity's log shows unlinked or revoked: deletes
/// its master key from this computer ([`DesktopVault::delete_left`]). Asks no unlock.
///
/// A delete that fails is answered as the error where the executor speaks for no identity. Where it
/// speaks for one, the call may be the note before an unlink, which an older identity's key must
/// not hold up: it is logged, and [`CustodyPublic::master_left`] still says the key is here.
async fn forget_unlinked_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
) -> Result<(), String> {
    let status = executor.status().await.map_err(|e| e.to_string())?;
    let spoken = status.did.as_deref().and_then(ad4m_identity_core::scid_of);
    if let Some(scid) = spoken {
        let leaving = Leaving {
            scid: scid.to_string(),
            device_key: status.device_key.clone(),
            master: vault.master_id(scid).map_err(|e| e.to_string())?,
        };
        vault.note_leaving(&leaving).map_err(|e| e.to_string())?;
    }
    let mut failed = None;
    for left in vault.leaving().map_err(|e| e.to_string())? {
        if spoken == Some(left.scid.as_str()) {
            continue;
        }
        if let Err(e) = delete_if_ended(executor, vault, left).await {
            log::warn!("custody: the master key of a left identity is not deleted: {e}");
            failed = Some(e);
        }
    }
    match failed {
        Some(e) if spoken.is_none() => Err(e),
        _ => Ok(()),
    }
}

/// Deletes what is held for `left` ([`DesktopVault::delete_left`]) once its identity's log shows
/// the key unlinked or revoked; nothing while the log lists it as standing.
async fn delete_if_ended<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    left: Leaving,
) -> Result<(), String> {
    let events = executor
        .events(&ad4m_identity_core::did_of(&left.scid))
        .await
        .map_err(|e| e.to_string())?;
    if !crate::keylog::key_ended(&events, &left.device_key) {
        return Ok(());
    }
    let vault = vault.clone();
    // A keychain or Secret Service delete can wait on its own prompt.
    keychain_call(move || vault.delete_left(&left))
        .await
        .map_err(|e| e.to_string())
}

/// [`CustodyPublic::master_left`]: a master key still held here for a noted key that left its
/// identity, and that its note covers ([`DesktopVault::covers`]). Only reads. A store that cannot
/// say whether it holds the key counts as holding it, so that deleting stays offered.
async fn master_left<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    spoken: Option<&str>,
) -> bool {
    let noted = match vault.leaving() {
        Ok(noted) => noted,
        Err(e) => {
            log::warn!("custody: cannot tell whether a master key is left to delete: {e}");
            return false;
        }
    };
    for left in noted {
        if spoken == Some(left.scid.as_str()) || matches!(vault.covers(&left), Ok(false)) {
            continue;
        }
        if matches!(held_sealed_off(vault, &left.scid).await, Ok(None)) {
            continue;
        }
        match executor
            .events(&ad4m_identity_core::did_of(&left.scid))
            .await
        {
            Ok(events) if crate::keylog::key_ended(&events, &left.device_key) => return true,
            Ok(_) => {}
            Err(e) => log::warn!("custody: the key log cannot be read now: {e}"),
        }
    }
    false
}

/// Runs `step` to its end. The show-code flow takes its state requests into `reads`; every other
/// flow answers its own, and a read a step before it left under way goes on beside it ([`beside`]).
async fn run_step(step: IdentityStep, reads: &mut StateReads<'_>, rx: &mut Rx, reply: &mut Reply) {
    let (vault, address) = (reads.vault, reads.address);
    // What `beside` forwards to a flow: everything but the state requests, which `reads` keeps.
    let (to_flow, mut flow_rx) = mpsc::unbounded_channel();
    match step {
        IdentityStep::ShowCode => run_show_code(reads, rx, reply).await,
        IdentityStep::Create => {
            let flow = run_create(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::AddDevice => {
            let flow = run_link(vault, address, &mut flow_rx, reply, OfferKind::Node);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::AddHostedDevice { host, invite } => {
            let flow = run_host_link(vault, address, &mut flow_rx, reply, &host, invite);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::ScanDevice => {
            let flow = run_scan(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::TakeMaster => {
            let flow = run_take_master(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::RetrySend => {
            let flow = run_retry_send(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::AskMaster => {
            beside(reads, rx, to_flow, run_ask_master(vault, address, reply)).await
        }
        IdentityStep::AnswerRequest { id } => {
            let flow = run_answer(vault, address, &mut flow_rx, reply, id);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::Rename { key_id } => {
            let flow = run_rename(vault, address, &mut flow_rx, reply, key_id);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::Unlink { key_id } => {
            let flow = run_unlink(vault, address, &mut flow_rx, reply, key_id);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::Revoke { key_id } => {
            let flow = run_revoke(vault, address, &mut flow_rx, reply, key_id);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::RotateMaster => {
            let flow = run_rotate_master(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::Restore => {
            let flow = run_restore(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::RemoveMaster => {
            let flow = run_remove_master(vault, address, &mut flow_rx, reply);
            beside(reads, rx, to_flow, flow).await
        }
        IdentityStep::AddBot => {
            let flow = run_link(vault, address, &mut flow_rx, reply, OfferKind::Bot);
            beside(reads, rx, to_flow, flow).await
        }
    }
    refuse_late(reads, &mut flow_rx);
}

/// Answers what reached a flow's channel as it ended the way the next request would have been: a
/// step input has no step, a second start finds one open, a cancel finds nothing to cancel.
fn refuse_late(reads: &mut StateReads<'_>, flow_rx: &mut Rx) {
    while let Ok(request) = flow_rx.try_recv() {
        match request {
            Request::Step(_, r) => {
                let _ = r.send(Err(CustodyError::NoStep));
            }
            Request::Start(_, r) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Request::Cancel(r) => {
                let _ = r.send(None);
            }
            Request::Public(r) => reads.ask(r),
            Request::Forget(r) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
        }
    }
}

/// Runs `flow` with the window's requests going to it through `to_flow`, and the state requests
/// taken into `reads` on the way ([`StateReads::recv`]). The reads, the ones a step before left
/// under way too, are answered as each ends rather than after the flow, and a read waiting in the
/// keychain ([`keychain_call`]) holds neither the flow's Cancel nor its claim deadline: the flow
/// never sees a state request.
async fn beside(
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    to_flow: mpsc::UnboundedSender<Request>,
    flow: impl std::future::Future<Output = ()>,
) {
    let mut to_flow = Some(to_flow);
    tokio::pin!(flow);
    loop {
        tokio::select! {
            () = &mut flow => return,
            request = reads.recv(rx) => match request {
                Some(request) => {
                    if let Some(to_flow) = &to_flow {
                        let _ = to_flow.send(request);
                    }
                }
                // The app is gone: the flow sees its channel end, as it would the window's.
                None => {
                    drop(to_flow.take());
                    return flow.await;
                }
            },
        }
    }
}

/// The custody thread between steps: what to do next ([`Next`]), the state read beside the wait
/// ([`StateReads`]); `None` once the app is gone. A step input or a cancel with no step open is
/// answered at once, never held by a read under way.
async fn idle(reads: &mut StateReads<'_>, rx: &mut Rx) -> Option<Next> {
    loop {
        match reads.recv(rx).await? {
            Request::Start(step, reply) => return Some(Next::Step(step, reply)),
            Request::Forget(reply) => return Some(Next::Forget(reply)),
            Request::Step(_, reply) => {
                let _ = reply.send(Err(CustodyError::NoStep));
            }
            Request::Cancel(reply) => {
                let _ = reply.send(None);
            }
            Request::Public(reply) => reads.ask(reply),
        }
    }
}

/// Finishes an identity whose `create` kept its incept here and did not see the publish answered
/// (the app stopped, or the publish failed): publishes that incept again, which needs no unlock.
/// `None` when nothing is pending for this executor. Asks the executor nothing when nothing is kept.
///
/// Only the incept listing this executor's device key is touched (the identity client's `resume`
/// picks it): the custody folder is shared by every account on the computer, and another
/// account's incept is that account's to finish. An incept this executor can never publish,
/// because it already speaks for another identity, is forgotten.
async fn finish_pending<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    vouch_token: Option<&str>,
) -> Result<Option<Created>, PublishError> {
    // One publish of the incept at a time, and none again once the store has refused it for good:
    // both are the shared publish driver's, held by the vault.
    vault
        .publishing()
        .finish(executor, &vault.unlocking(None), vouch_token)
        .await
}

/// The kept incept that lists `device_key` — this executor's, when it is the executor's own key.
fn own_pending(vault: &Arc<DesktopVault>, device_key: &str) -> Result<Option<Event>, VaultError> {
    Ok(vault.pending_incepts()?.into_iter().find(|incept| {
        matches!(&incept.op, Op::Incept { add, .. } if add.iter().any(|d| d.sign == device_key))
    }))
}

/// The DID of the incept kept for this executor's device key.
async fn pending_did<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
) -> Option<String> {
    let status = executor.status().await.ok()?;
    let incept = own_pending(vault, &status.device_key).ok().flatten()?;
    Some(ad4m_identity_core::did_of(&incept.scid))
}

/// [`finish_pending`] for a step that is about something else: a failure is logged, and the step
/// goes on with what the executor says.
async fn finish_pending_quietly<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
) {
    if let Err(e) = finish_pending(executor, vault, None).await {
        log::warn!("custody: the pending identity is not finished yet: {e}");
    }
}

async fn public_state(vault: &Arc<DesktopVault>, address: &ExecutorAddress) -> CustodyPublic {
    match reach(address).await {
        Ok((rpc, device_key)) => public_state_reached(rpc, &device_key, vault).await,
        // Not answering: nothing is known, and a step asks again.
        Err(_) => public_state_on::<WithEncKey<WsRpcClient>>(None, vault).await,
    }
}

/// [`public_state`] once the executor answers. This computer's enc key is looked up, never made
/// (a step makes it). With none kept, what needs it is not known: no master key is said to wait,
/// and no device list opens unless the executor's own key opens it. A store that cannot read the
/// key is not an executor offline: every step would stop on it, so the person is told why
/// ([`CustodyPublic::blocked`]) in the words a step would show.
async fn public_state_reached<R: ExecutorRpc>(
    rpc: R,
    device_key: &str,
    vault: &Arc<DesktopVault>,
) -> CustodyPublic {
    let (store, device_key) = (vault.shared_store(), device_key.to_string());
    // Off the custody task ([`keychain_call`]): the read can sit inside an unlock prompt.
    match keychain_call(move || CustodyEncKey::kept(store, &device_key)).await {
        Ok(Some(enc)) => public_state_on(Some(&behind(rpc, enc)), vault).await,
        Ok(None) => CustodyPublic {
            master_waiting: false,
            record_owed: false,
            ..public_state_on(Some(&ViaExecutor::new(rpc)), vault).await
        },
        Err(e) => {
            let message = enc_key_unkept(&e);
            log::warn!("custody: {message}");
            CustodyPublic {
                blocked: Some(message),
                ..public_state_on::<WithEncKey<R>>(None, vault).await
            }
        }
    }
}

/// [`public_state`] with the executor, when it answers.
async fn public_state_on<R: ExecutorRpc>(
    executor: Option<&ViaExecutor<R>>,
    vault: &Arc<DesktopVault>,
) -> CustodyPublic {
    let status = match executor {
        Some(executor) => executor.status().await.ok(),
        None => None,
    };
    let did = status.as_ref().and_then(|s| s.did.clone());
    let own_key = status.as_ref().and_then(|s| s.key_id.clone());
    let blocked = status.as_ref().and_then(store_block).map(str::to_string);
    let mut master_waiting = false;
    let mut record_owed = false;
    let mut another_copy = false;
    let mut devices = Vec::new();
    let mut requests = Vec::new();
    let mut ended_holders = Vec::new();
    let mut enc_mismatch = false;
    if let (Some(executor), Some(did)) = (executor, did.as_deref()) {
        // Only looked at: the person takes it in the identity window ([`IdentityStep::TakeMaster`]),
        // also where the operating system would unlock without asking.
        let waits = master_waits(executor).await;
        master_waiting = waits == Some(true);
        // A master key a rotation here staged, or one a rotation elsewhere rotated out, is brought
        // forward. A master key that waits in the inbox is not taken here, whatever the store:
        // the person accepts it. An inbox that cannot be read may hold one, so it counts as
        // waiting: only a staged key is promoted, and nothing is taken or forgotten.
        // Not against a store that is out of date: the refresh writes to it.
        if blocked.is_none() {
            refresh_stale(
                executor,
                vault,
                did,
                own_key.as_deref(),
                waits != Some(false),
            )
            .await;
        }
        // A mark still owed after that refresh (a sealed item, whose passphrase only the person
        // gives; or a record write that failed again) is offered on its own, apart from a master
        // key sent by another device: the person makes it ([`repair_mark_on`]).
        if let Some(scid) = ad4m_identity_core::scid_of(did) {
            record_owed = receipt_owed_off(vault, scid, own_key.as_deref()).await;
        }
        let record = match record::read(executor, &vault.unlocking(None), did).await {
            Ok(opened) => opened.map(|o| o.record),
            Err(e) => {
                log::warn!("custody: the device list cannot be read now: {e}");
                None
            }
        };
        devices = record.as_ref().map(device_names).unwrap_or_default();
        match executor.events(did).await {
            Ok(events) => {
                ended_holders = crate::keylog::ended_holders(&events);
                let own = status.as_ref().and_then(|s| s.key_id.as_deref());
                another_copy = record.as_ref().is_some_and(|record| {
                    crate::keylog::another_copy(record, &events, own.unwrap_or_default())
                });
                enc_mismatch = status
                    .as_ref()
                    .is_some_and(|status| enc_lost(&events, status));
            }
            Err(e) => log::warn!("custody: the key log cannot be read now: {e}"),
        }
        requests = waiting_requests(executor).await;
    }
    // Whether this identity's key is held here and, if so, whether it is sealed.
    let sealed = match did.as_deref().and_then(ad4m_identity_core::scid_of) {
        Some(scid) => match held_sealed_off(vault, scid).await {
            Ok(sealed) => sealed,
            // The store could not be asked (no Secret Service, a keychain error, a copy on both
            // sides): reported as not known to hold one, and logged so the cause is not lost.
            Err(e) => {
                log::warn!("custody: cannot tell whether the master key is held here: {e}");
                None
            }
        },
        None => None,
    };
    // The index of the key held, from the item itself (no unlock), asked off the custody task;
    // unknown for an item that does not carry it.
    let holds_master = match (sealed, did.as_deref().and_then(ad4m_identity_core::scid_of)) {
        (Some(_), Some(scid)) => Some(HoldsMaster {
            index: master_index_off(vault, scid).await,
        }),
        (Some(_), None) => Some(HoldsMaster { index: None }),
        (None, _) => None,
    };
    // The unlock of the key reported as held; with none held, the unlock a new one would get.
    let needs_new = match sealed {
        Some(_) => false,
        None => needs_passphrase_off(vault).await,
    };
    let unlock = if sealed.unwrap_or(needs_new) {
        "passphrase"
    } else {
        // The operating system's own prompt: Touch ID or the login password on macOS, the Secret
        // Service's unlock on Linux. One word for every platform, so no caller names one.
        "os"
    };
    let pending = status
        .as_ref()
        .filter(|status| status.did.is_none())
        .and_then(|status| match own_pending(vault, &status.device_key) {
            Ok(incept) => incept.map(|incept| ad4m_identity_core::did_of(&incept.scid)),
            Err(e) => {
                log::warn!("custody: cannot tell whether an identity is waiting: {e}");
                None
            }
        });
    // Only a computer that holds the key can send it.
    let unsent = holds_master.is_some()
        && did
            .as_deref()
            .and_then(ad4m_identity_core::scid_of)
            .is_some_and(|scid| waiting_pushes(vault, scid));
    let master_left = match executor {
        Some(executor) => {
            let spoken = did.as_deref().and_then(ad4m_identity_core::scid_of);
            master_left(executor, vault, spoken).await
        }
        None => false,
    };
    CustodyPublic {
        master_left,
        pending,
        unsent,
        did,
        holds_master,
        unlock,
        blocked,
        devices,
        ended_holders,
        requests,
        master_waiting,
        record_owed,
        another_copy,
        enc_mismatch,
        coasys_host_url: crate::hosted::coasys_url().unwrap_or_default(),
    }
}

/// [`CustodyPublic::enc_mismatch`] for this computer's device key, from the identity's log.
/// `status` is the executor's answer through the adapter, whose `deviceEnc` is the custody enc key.
fn enc_lost(events: &[Event], status: &IdentityStatus) -> bool {
    crate::keylog::enc_mismatch(events, status.key_id.as_deref(), &status.device_enc)
}

/// Whether the retry list keeps a push of `scid`'s master key.
fn waiting_pushes(vault: &Arc<DesktopVault>, scid: &str) -> bool {
    match vault.unlocking(None).pending_pushes() {
        Ok(pushes) => pushes.iter().any(|p| p.scid == scid),
        Err(e) => {
            log::warn!("custody: the retry list cannot be read: {e}");
            false
        }
    }
}

/// Whether the log lists another enc key for this computer than the one kept here; false when it
/// cannot be asked.
async fn enc_lost_now<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> bool {
    let Ok(status) = executor.status().await else {
        return false;
    };
    let Some(did) = status.did.as_deref() else {
        return false;
    };
    match executor.events(did).await {
        Ok(events) => enc_lost(&events, &status),
        Err(_) => false,
    }
}

/// Whether a master key waits in this computer's inbox. `identity.inbox` reads the store first,
/// so a key put there since the executor's last read is seen. `None` when it cannot be asked: a
/// caller that would take a key unless one waits must not read that as "none waits".
async fn master_waits<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Option<bool> {
    match executor.rpc().call("identity.inbox", json!({})).await {
        Ok(Value::Array(messages)) => Some(messages.iter().any(|m| m["kind"] == "master")),
        Ok(_) => Some(false),
        Err(e) => {
            log::warn!(
                "custody: this computer's inbox cannot be read: {}",
                e.message
            );
            None
        }
    }
}

/// Where this computer keeps a master key of `did` that a rotation on another device rotated out:
/// takes the current one from the inbox, or forgets the rotated-out one and asks a holder for the
/// current one ([`refresh_master`]). Only when the log, read fresh, lists a master after the one
/// kept here, so a log read behind can never make it forget a current key. `waiting`: a master key
/// waits in the inbox, which only "Take the master key" takes. Then all that is done here is the
/// promote of a staged key that is the log's current one, which [`refresh_master`] makes before it
/// looks at the inbox. With none waiting it also runs whenever this computer's custody note
/// (`own_key`'s) owes the record its mark, so the mark a take or promote left owed is made from
/// the note.
///
/// A vault that keeps no key ([`Vault::keeps_master`]) while the record claims one for this
/// computer ([`claims_master`]) lost it: it is only un-listed ([`unlist_lost_master`], which
/// reads no inbox and stores nothing), so it stops counting as a copy, whether or not a master
/// key waits.
async fn refresh_stale<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    did: &str,
    own_key: Option<&str>,
    waiting: bool,
) {
    let Some(scid) = ad4m_identity_core::scid_of(did) else {
        return;
    };
    // A key a rotation staged and did not promote (cut off between its publish and the promote,
    // or with its publish still on its way, here or in another app sharing this folder) is
    // handed to `refresh_master` first, whatever the kept index says: it promotes the key when
    // the log's current index is the staged one, leaves it while the staged index is ahead of
    // the log, and discards it only once the log is past it. Nothing here discards a staged key.
    //
    // And this computer's custody note, when it owes the record something (a take or promote here
    // kept the key and its mark has not landed, or an intent was left open): `refresh_master`
    // marks it or clears it ([`Refreshed::Repaired`]) even while the kept key is current. A
    // release owes nothing, and is never re-marked.
    // All four reads wait for the custody folder's lock and ask the store: off the custody task.
    // Nobody started this read, so none unlocks the store: a locked keyring reads as unknown
    // and nothing is brought forward until a read that can see the items.
    let (staged, kept, owes, empty) = {
        let (vault, scid) = (Arc::clone(vault), scid.to_string());
        let own_key = own_key.map(str::to_string);
        keychain_call(move || {
            let owes = own_key.is_some_and(|key_id| {
                matches!(
                    vault.unprompted().custody_note(&scid, &key_id),
                    Ok(Some(note)) if note.standing() != Standing::Released
                )
            });
            (
                vault.staged_index_unprompted(&scid).ok().flatten(),
                vault.master_index_unprompted(&scid).ok().flatten(),
                owes,
                // A store that cannot look says nothing: only `Ok(false)` is an empty vault.
                matches!(vault.unprompted().keeps_master(&scid), Ok(false)),
            )
        })
        .await
    };
    // A kept key can be lost with no removal (a wiped store, a reinstall), and the record then
    // still counts this computer as a copy. Asked for only while the record claims a key for
    // this computer, the one case it writes: in any other it would only draw a vault id and keep
    // it in the store, which also decides where a later key goes. Never `refresh_master`, which
    // would take a master key that reached the inbox since this read looked.
    if empty && staged.is_none() && claims_master_here(executor, vault, did, own_key).await {
        match unlist_lost_master(executor, &vault.unprompted(), did, &RANDOM).await {
            Ok(true) => log::info!(
                "custody: no master key is kept here, though the record claimed one for this \
                 computer; it is no longer listed as holding one"
            ),
            Ok(false) => {}
            Err(e) => log::warn!("custody: the lost master key was not un-listed: {e}"),
        }
        return;
    }
    // Else nothing to bring forward without a staged key or a kept index that is known: an
    // unknown one is never taken for a rotated-out key.
    if staged.is_none() && (waiting || kept.is_none()) {
        return;
    }
    if staged.is_none() || waiting {
        let current = match executor.events(did).await {
            Ok(events) => match ad4m_identity_core::fold(&events) {
                Ok(chain) => chain.state().masters.len().saturating_sub(1),
                Err(e) => return log::warn!("custody: the key log does not fold: {e}"),
            },
            Err(e) => return log::warn!("custody: the key log cannot be read now: {e}"),
        };
        let nothing = if waiting {
            staged.map(|s| s as usize) != Some(current)
        } else {
            kept.is_some_and(|k| k as usize >= current) && !owes
        };
        if nothing {
            return;
        }
    }
    let kept = kept.map_or_else(|| "unknown".to_string(), |k| format!("#{k}"));
    // Nobody started this, so no key is opened ([`DesktopVault::unprompted`]): after a promote
    // the holder mark stays owed for the next step the person starts ([`write_owed_mark`]).
    match refresh_master(executor, &vault.unprompted(), did, &CLOCK, &RANDOM).await {
        Ok(Refreshed::Current) => {}
        Ok(Refreshed::Promoted { index, record }) => {
            log::info!("custody: kept master #{index}, which a rotation here had staged");
            if let Err(e) = record {
                log::info!("custody: the record does not yet say this computer holds it: {e}");
            }
        }
        Ok(Refreshed::Taken(taken)) => {
            log::info!("custody: took master #{} in place of {kept}", taken.index);
            log_unfinished_take(&taken);
        }
        Ok(Refreshed::Repaired { index, record }) => match record {
            Ok(version) => log::info!(
                "custody: the record now marks this computer holding master #{index} \
                 (version {version}), a mark a take or promote here still owed"
            ),
            Err(e) => log::warn!(
                "custody: the record still does not mark this computer holding master \
                 #{index}; the next refresh tries again: {e}"
            ),
        },
        Ok(Refreshed::Asked(id)) => log::info!(
            "custody: forgot the rotated-out master {kept}, and asked for the current one ({id})"
        ),
        Ok(Refreshed::Ended) => {
            log::info!("custody: the identity ended; the master {kept} kept here is forgotten")
        }
        // The vault cannot tell which master it keeps, or keeps none: nothing forgotten.
        Ok(Refreshed::Unknown) => {
            log::debug!("custody: the kept master's index is unknown; nothing refreshed")
        }
        Err(e) => log::warn!("custody: the master key kept here was not refreshed: {e}"),
    }
}

/// Whether the record still claims a master key for this computer (`own_key`'s), by
/// [`claims_master`]; false when the record or the log cannot be read now.
async fn claims_master_here<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &DesktopVault,
    did: &str,
    own_key: Option<&str>,
) -> bool {
    let Some(own_key) = own_key else {
        return false;
    };
    let entry = match record::read(executor, &vault.unprompted(), did).await {
        Ok(opened) => opened.and_then(|mut opened| opened.record.devices.remove(own_key)),
        Err(e) => {
            log::warn!("custody: the device list cannot be read now: {e}");
            return false;
        }
    };
    let Some(entry) = entry else {
        return false;
    };
    match executor.events(did).await {
        Ok(events) => match ad4m_identity_core::fold(&events) {
            Ok(chain) => claims_master(&chain, own_key, &entry),
            Err(e) => {
                log::warn!("custody: the key log does not fold: {e}");
                false
            }
        },
        Err(e) => {
            log::warn!("custody: the key log cannot be read now: {e}");
            false
        }
    }
}

/// The record's devices, as the main window shows them.
fn device_names(record: &ad4m_identity_core::record::PrivateRecord) -> Vec<DeviceName> {
    record
        .devices
        .iter()
        .map(|(key_id, entry)| DeviceName {
            key_id: key_id.clone(),
            name: entry.name.clone(),
            kind: entry.kind,
            holds_master: entry.holds_master,
        })
        .collect()
}

/// The identity's waiting requests, without their signed parts. Empty when the box cannot be
/// read: the requests are asked for again each time.
async fn waiting_requests<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Vec<RequestView> {
    let listed = match executor
        .rpc()
        .call("identity.requests", json!({ "since": 0 }))
        .await
    {
        Ok(Value::Array(listed)) => listed,
        Ok(_) => return Vec::new(),
        Err(e) => {
            log::warn!("custody: the request box cannot be read now: {}", e.message);
            return Vec::new();
        }
    };
    listed
        .iter()
        .filter_map(|r| {
            let text = |v: &Value| v.as_str().map(str::to_string);
            Some(RequestView {
                id: text(&r["id"])?,
                kind: text(&r["body"]["kind"])?,
                by: text(&r["by"])?,
                key_ids: r["body"]["keyIds"]
                    .as_array()
                    .map(|ids| ids.iter().filter_map(text).collect())
                    .unwrap_or_default(),
                expires: r["expires"].as_u64()?,
            })
        })
        .collect()
}

/// `None` when `scid`'s key is not held here; else whether it is sealed under a passphrase — from
/// where that one item rests, never from where a new one would go.
fn held_sealed(vault: &Arc<DesktopVault>, scid: &str) -> Result<Option<bool>, VaultError> {
    if !vault.holds(scid)? {
        return Ok(None);
    }
    Ok(Some(vault.needs_passphrase_for(scid)?))
}

/// [`held_sealed`] off the custody task ([`keychain_call`]): the read can sit inside an unlock
/// prompt, and the task must stay free to answer Cancel meanwhile.
async fn held_sealed_off(
    vault: &Arc<DesktopVault>,
    scid: &str,
) -> Result<Option<bool>, VaultError> {
    let (vault, scid) = (Arc::clone(vault), scid.to_string());
    keychain_call(move || held_sealed(&vault, &scid)).await
}

/// Whether a new item would be sealed under a passphrase here, asked off the custody task.
async fn needs_passphrase_off(vault: &Arc<DesktopVault>) -> bool {
    let vault = Arc::clone(vault);
    keychain_call(move || vault.needs_passphrase()).await
}

/// [`UNKNOWN_KEY`] when the key kept here for `did` does not say which master it is, so no
/// step may remove it or keep another over it: asked before such a step writes or publishes
/// anything. `None` when it does, or none is kept.
async fn unknown_key(vault: &Arc<DesktopVault>, did: &str) -> Option<Screen> {
    let scid = ad4m_identity_core::scid_of(did)?.to_string();
    let vault = Arc::clone(vault);
    let unknown =
        keychain_call(move || Ok(vault.holds(&scid)? && vault.master_index(&scid)?.is_none()))
            .await;
    match unknown {
        Ok(false) => None,
        Ok(true) => Some(Screen::Failed {
            message: UNKNOWN_KEY.into(),
        }),
        Err(e) => Some(failed(&ClientError::Vault(e))),
    }
}

/// The index the held master key's item carries, asked off the custody task; `None` when it is
/// not known.
async fn master_index_off(vault: &Arc<DesktopVault>, scid: &str) -> Option<u32> {
    let (vault, scid) = (Arc::clone(vault), scid.to_string());
    // A state read: unknown rather than an unlock prompt ([`DesktopVault::master_index_unprompted`]).
    keychain_call(move || vault.master_index_unprompted(&scid).ok().flatten()).await
}

type Reply = Option<oneshot::Sender<Result<Screen, CustodyError>>>;

/// Answers the waiting request with `screen`.
fn answer(reply: &mut Reply, screen: Result<Screen, CustodyError>) {
    if let Some(reply) = reply.take() {
        let _ = reply.send(screen);
    }
}

/// The next request inside a flow: a step input (with its reply slot filled), or the flow's end.
/// A second `Start` while a step is open is refused, and `Public` is answered in passing.
async fn next_input(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Option<StepInput> {
    match next_input_or_cancel(vault, address, rx, reply).await {
        Ok(input) => Some(input),
        Err(cancel) => {
            if let Some(cancel) = cancel {
                let _ = cancel.send(None);
            }
            None
        }
    }
}

/// [`next_input`], for a flow that must end something before the cancel is answered: the flow's
/// end comes with the cancel's reply (`None` when the window went away).
async fn next_input_or_cancel(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Result<StepInput, Option<CancelReply>> {
    loop {
        match rx.recv().await {
            None => return Err(None),
            Some(Request::Step(input, r)) => {
                *reply = Some(r);
                return Ok(input);
            }
            Some(Request::Cancel(r)) => return Err(Some(r)),
            Some(Request::Start(_, r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Forget(r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Public(r)) => {
                let _ = r.send(public_state(vault, address).await);
            }
        }
    }
}

/// A pending identity that could not be finished yet: why, and that trying again finishes it.
fn unfinished(e: &ClientError) -> Screen {
    let Screen::Failed { message } = failed(e) else {
        unreachable!("failed() answers Failed")
    };
    if names_no_store(e) {
        return Screen::Failed { message };
    }
    Screen::Failed {
        message: format!(
            "Your identity was made on this computer but isn't published yet. {message} \
             Trying again finishes the same identity."
        ),
    }
}

fn passphrase_error(problem: PassphraseProblem) -> Option<String> {
    Some(problem.message())
}

// ─── create ─────────────────────────────────────────────────────────────────────

async fn run_create(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    create_on(&executor, vault, address, rx, reply).await
}

/// [`run_create`] once the executor answers.
async fn create_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    // Before anything: words shown for an identity the store could never take would be a lie.
    if let Err(refused) = trusted_store(executor).await {
        return answer(reply, Ok(refused));
    }
    // An identity made here earlier whose publish was not confirmed is finished, never replaced:
    // its master key is already kept, and its words are the ones the person wrote down.
    let mut finished = finish_pending(executor, vault, None).await;
    // The store wants a vouching token for the pending identity (its first send was not
    // committed, or never carried one): the email check is offered again for the same pending
    // DID, and the incept goes out once more with the new token.
    if let Err(PublishError::Failed(e)) = &finished {
        if ad4m_identity_steps::needs_vouch(e) {
            if let Some(did) = pending_did(executor, vault).await {
                // The person may discard the pending identity instead of checking an address.
                match vouch_token(executor, &did, None, true, vault, address, rx, reply).await {
                    EmailCheck::Token(token) => {
                        finished = finish_pending(executor, vault, Some(token.as_str())).await;
                    }
                    EmailCheck::NotAsked => {}
                    EmailCheck::Ended => return,
                    EmailCheck::Discard => {
                        let asked = PublishError::Refused(Refused {
                            message: format!(
                                "{did} was made here, and the identity store wants an email \
                                 check for it before it takes it."
                            ),
                            key_taken: false,
                        });
                        if !offer_discard(executor, vault, address, rx, reply, &asked).await {
                            return;
                        }
                        finished = Ok(None);
                    }
                }
            }
        }
    }
    match finished {
        Ok(Some(created)) => {
            // The resumed publish writes no record: the receipt the create kept says whether the
            // device list is still owed.
            let owed = match ad4m_identity_core::scid_of(&created.did) {
                Some(scid) => {
                    receipt_owed_off(vault, scid, Some(created.device_key_id.as_str())).await
                }
                None => false,
            };
            return answer(
                reply,
                Ok(Screen::IdentityReady {
                    did: created.did,
                    key_id: created.device_key_id,
                    note: owed.then(|| MAKE_NOT_LISTED.to_string()),
                }),
            );
        }
        Ok(None) => {}
        Err(e) => {
            if !offer_discard(executor, vault, address, rx, reply, &e).await {
                return;
            }
        }
    }
    // Refuse before showing words that would make nothing: this device speaks for someone already.
    let status = match executor.status().await {
        Ok(status) if status.did.is_some() => {
            return answer(
                reply,
                Ok(failed(&ClientError::HasIdentity(
                    status.did.unwrap_or_default(),
                ))),
            )
        }
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
        Ok(status) => status,
    };
    let device_key = status.device_key.clone();
    let mut flow = MakeWords::start(&RANDOM);
    let Some(words) = flow.words() else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "The recovery phrase wasn't made.".into(),
            }),
        );
    };
    // The words are handed over as a `Secret`, wiped when `words` drops below; the screen is the
    // one place they leave it, to be drawn in the identity window.
    answer(
        reply,
        Ok(Screen::ShowWords {
            words: words.expose().clone(),
        }),
    );
    drop(words);

    let mut positions = [0usize; 2];
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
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
                Err(e) => return answer(reply, Ok(failed(&e))),
            },
            StepInput::Words { answers } if positions != [0, 0] => {
                // Each answer wipes itself when this step ends, read or refused.
                let [first, second] = answers;
                match flow.confirm([first.expose(), second.expose()]) {
                    Ok(()) => break,
                    Err(ClientError::WrongWords) => answer(
                        reply,
                        Ok(Screen::ConfirmWords {
                            positions,
                            error: Some(WRONG_CONFIRM.into()),
                        }),
                    ),
                    Err(e) => return answer(reply, Ok(failed(&e))),
                }
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }

    // The universe's identity services check an email address before a new identity, on their
    // page: the token the page gives is bound to the DID the words make, and goes to the store
    // with event #0.
    let did = match flow.new_did(&status) {
        Ok(did) => did,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    match vouch_token(executor, &did, None, false, vault, address, rx, reply).await {
        EmailCheck::Token(token) => flow.vouched_by(token.as_str()),
        EmailCheck::NotAsked => {}
        EmailCheck::Ended | EmailCheck::Discard => return,
    }

    // A new identity's item goes where a new item goes. The macOS keychain asks when the item is
    // written. A sealed item: the passphrase comes first.
    let mut passphrase: Option<Secret<String>> = None;
    if vault.needs_passphrase() {
        let Some(p) = new_passphrase(vault, address, rx, reply).await else {
            return;
        };
        passphrase = Some(p);
    }

    // incept, the executor's co-signature, the vault keeps master #0 and the incept, publish.
    let unlocking = vault.unlocking(passphrase);
    // The record lists this computer from the start, as the one that holds master #0.
    // The create flow names the vault beside master #0 (`Vault::vault_id`) once the identity has
    // its scid; nothing is known of it here.
    let this = this_computer(None, true, None);
    // A token the store refuses (it ran out its 30 minutes, or was spent) starts the check again
    // for the same DID; the incept kept here is published with the new token.
    let finished = loop {
        let finished = flow
            .finish(executor, &unlocking, this.clone(), &CLOCK, &RANDOM)
            .await;
        match &finished {
            Err(e) if ad4m_identity_steps::needs_vouch(e) => {
                match vouch_token(
                    executor,
                    &did,
                    Some(TOKEN_REFUSED),
                    false,
                    vault,
                    address,
                    rx,
                    reply,
                )
                .await
                {
                    EmailCheck::Token(token) => flow.vouched_by(token.as_str()),
                    EmailCheck::NotAsked => break finished,
                    EmailCheck::Ended | EmailCheck::Discard => return,
                }
            }
            _ => break finished,
        }
    };
    let screen = match finished {
        Ok(created) => {
            let note = match &created.record {
                Some(Err(e)) => {
                    log::warn!("custody: the record does not list this computer yet: {e}");
                    Some(MAKE_NOT_LISTED.to_string())
                }
                _ => None,
            };
            Screen::IdentityReady {
                did: created.did,
                key_id: created.device_key_id,
                note,
            }
        }
        // Custody came first, so a publish that failed left an identity to finish, not a loss —
        // when the incept kept is this executor's. Another account's is not this step's.
        Err(e) if own_pending(vault, &device_key).ok().flatten().is_some() => unfinished(&e),
        Err(e) => failed(&e),
    };
    answer(reply, Ok(screen));
}

// ─── the email check ─────────────────────────────────────────────────────────────

/// How an email check ended ([`vouch_token`]).
enum EmailCheck {
    /// The page's one-use token, for event #0.
    Token(zeroize::Zeroizing<String>),
    /// The universe has no identity services: no check, no token.
    NotAsked,
    /// The person asked to discard the pending identity (offered only for one kept here). The
    /// request is the reply.
    Discard,
    /// The step ended: cancelled, failed or the app gone, and the screen is answered.
    Ended,
}

/// The vouching token for `did`, from the universe's identity services' email check
/// ([`check_email`]); `note` is what the window is told first, when the check starts again. The
/// one place both creates (a new identity, and the pending one the store wants a token for) start
/// the check. `discardable`: the identity is kept here, so the check offers
/// [`StepInput::Discard`].
#[allow(clippy::too_many_arguments)]
async fn vouch_token<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    note: Option<&str>,
    discardable: bool,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> EmailCheck {
    match executor.identity_services().await {
        Ok(Some(services)) => {
            check_email(&services, did, note, discardable, vault, address, rx, reply).await
        }
        Ok(None) => EmailCheck::NotAsked,
        Err(e) => {
            answer(reply, Ok(failed(&ClientError::Rpc(e))));
            EmailCheck::Ended
        }
    }
}

/// The email check of a new identity `did`, on the identity services' page at `site`: custody
/// listens on the loopback ([`crate::email_page`]), opens the page in the system browser, and
/// takes the one-use token the page sends back, which the caller sends with event #0. The window
/// draws [`Screen::CheckEmailInBrowser`] and sends [`StepInput::WaitEmailCheck`], which this holds
/// until the page answers; [`StepInput::OpenEmailPage`] opens the page again meanwhile. The
/// token, the state and the address are never logged, and the address never comes here. With
/// `discardable`, the screen offers [`StepInput::Discard`]: the step answers the wait it holds
/// with `NoStep`, keeps the request of the discard as the reply, and answers
/// [`EmailCheck::Discard`].
#[allow(clippy::too_many_arguments)]
async fn check_email(
    site: &str,
    did: &str,
    note: Option<&str>,
    discardable: bool,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> EmailCheck {
    use crate::email_page::{open_in_browser, EmailListener, PageAnswer};
    let mut note = note.map(str::to_string);
    'page: loop {
        // The listener is bound before the browser opens, and a new page has its own state.
        let mut listener =
            match EmailListener::bind_for(site, did, crate::email_page::lifetime()).await {
                Ok(listener) => listener,
                Err(e) => {
                    log::warn!("custody: the email page could not be set up: {e}");
                    answer(
                        reply,
                        Ok(Screen::Failed {
                            message: "The email check could not start on this computer.".into(),
                        }),
                    );
                    return EmailCheck::Ended;
                }
            };
        let mut url_opened = open_in_browser(listener.url());
        answer(
            reply,
            Ok(Screen::CheckEmailInBrowser {
                url_opened,
                note: note.take(),
                discard: discardable,
            }),
        );
        let mut waiting = false;
        loop {
            let request = tokio::select! {
                page = listener.answer(), if waiting => {
                    match page {
                        PageAnswer::Token(token) => return EmailCheck::Token(token),
                        PageAnswer::Cancelled => {
                            answer_ended(reply, EMAIL_CANCELLED);
                            return EmailCheck::Ended;
                        }
                        PageAnswer::TimedOut => {
                            answer(reply, Ok(Screen::EmailCheckTimedOut));
                            break;
                        }
                    }
                }
                request = rx.recv() => request,
            };
            match request {
                None => return EmailCheck::Ended,
                Some(Request::Cancel(r)) => {
                    // The wait the window holds is answered, so no call of it is left hanging.
                    answer_ended(reply, EMAIL_CANCELLED);
                    let _ = r.send(None);
                    return EmailCheck::Ended;
                }
                Some(Request::Step(StepInput::WaitEmailCheck, r)) if !waiting => {
                    waiting = true;
                    *reply = Some(r);
                }
                Some(Request::Step(StepInput::OpenEmailPage, r)) => {
                    url_opened = open_in_browser(listener.url());
                    // The screen is the answer to this request; a wait stays held.
                    let _ = r.send(Ok(Screen::CheckEmailInBrowser {
                        url_opened,
                        note: None,
                        discard: discardable,
                    }));
                }
                Some(Request::Step(StepInput::Discard, r)) if discardable => {
                    // A wait the window holds is ended; the discard's own answer is the next
                    // screen.
                    answer(reply, Err(CustodyError::NoStep));
                    *reply = Some(r);
                    return EmailCheck::Discard;
                }
                Some(Request::Step(_, r)) => {
                    let _ = r.send(Err(CustodyError::WrongInput));
                }
                Some(Request::Start(_, r)) => {
                    let _ = r.send(Err(CustodyError::Busy));
                }
                Some(Request::Forget(r)) => {
                    let _ = r.send(Err(CustodyError::Busy));
                }
                Some(Request::Public(r)) => {
                    let _ = r.send(public_state(vault, address).await);
                }
            }
        }
        // Timed out: the person starts the check again, or cancels.
        drop(listener);
        loop {
            match next_input(vault, address, rx, reply).await {
                None => return EmailCheck::Ended,
                Some(StepInput::OpenEmailPage) => continue 'page,
                Some(_) => answer(reply, Err(CustodyError::WrongInput)),
            }
        }
    }
}

/// The step ends with `message` (the person cancelled on the page).
fn answer_ended(reply: &mut Reply, message: &str) {
    answer(
        reply,
        Ok(Screen::Failed {
            message: message.into(),
        }),
    );
}

/// What a cancelled email check says.
// Neutral on purpose: a check for a kept identity, or after a refused token, leaves that identity
// kept, so "nothing was made" would not always be true.
const EMAIL_CANCELLED: &str = "The email check was cancelled.";

/// What the window is told when the store refused the token and the check starts again.
const TOKEN_REFUSED: &str = "The email check ran out of time. Check your email address again.";

/// After `finish_pending` failed in a create: whether the create goes on to new words.
///
/// A failure that trying again may fix ends the step with [`unfinished`]: the same identity is
/// finished on the next attempt. One that never will (the store refused this incept for good)
/// names the cause and offers to discard it; the person's answer decides. Discarding forgets the
/// incept only — the master key stays where it rests, since nothing here can be sure the store
/// holds no log that names it.
async fn offer_discard<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    e: &PublishError,
) -> bool {
    let incept = match executor.status().await {
        Ok(status) => own_pending(vault, &status.device_key).ok().flatten(),
        Err(_) => None,
    };
    // Nothing of this executor's is pending (another account's incept, or no answer): say what
    // failed, and claim no identity made here.
    let Some(incept) = incept else {
        answer(
            reply,
            Ok(match e {
                PublishError::Failed(e) => failed(e),
                PublishError::Refused(refused) => Screen::Failed {
                    message: refused.message.clone(),
                },
            }),
        );
        return false;
    };
    let did = ad4m_identity_core::did_of(&incept.scid);
    let refused = match e {
        PublishError::Refused(refused) => refused,
        PublishError::Failed(e) => {
            answer(reply, Ok(unfinished(e)));
            return false;
        }
    };
    let key_taken = refused.key_taken;
    answer(
        reply,
        Ok(Screen::PendingRefused {
            did: did.clone(),
            message: refused.message.clone(),
        }),
    );
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return false;
        };
        let StepInput::Discard = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        if let Err(e) = vault.forget_pending(&incept.scid) {
            answer(reply, Ok(failed(&ClientError::Vault(e))));
            return false;
        }
        vault.publishing().forget(&incept.scid);
        if key_taken {
            // New words would list the same key, and be refused the same way.
            answer(
                reply,
                Ok(Screen::Failed {
                    message: format!(
                        "{did} is discarded. This computer's key is already used by another identity, so the \
                         identity service would refuse a new identity made with it too."
                    ),
                }),
            );
            return false;
        }
        return true;
    }
}

// ─── link (the holder's side) ───────────────────────────────────────────────────

/// Whether a flow on the key of `did`, an identity already made, asks for a passphrase: decided by
/// where that key rests here, since two identities on one computer can rest in different stores.
fn passphrase_for(vault: &Arc<DesktopVault>, did: &str) -> Result<bool, ClientError> {
    let scid = ad4m_identity_core::scid_of(did).ok_or(VaultError::NotFound)?;
    Ok(vault.needs_passphrase_for(scid)?)
}

async fn run_link(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    kind: OfferKind,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    link_on(&executor, vault, address, rx, reply, &CLOCK, kind).await
}

/// The holder adds a host the person chose as a device: the host's managed agent claims the
/// offer ([`follow_host`]) where [`run_link`] shows it as a link.
async fn run_host_link(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    host: &crate::hosted::HostChoice,
    invite: Option<String>,
) {
    // A secret or link that holds no secret ends the step; the host a link names is checked once
    // the host is reached.
    if invite
        .as_deref()
        .is_some_and(|text| crate::hosted::invite_secret(text).is_none())
    {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "That invite link doesn't work. Ask the host for a new one.".into(),
            }),
        );
    }
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    let target = match reach_host(host, crate::hosted::CONNECT_WAIT, vault, address, rx).await {
        Some(Ok(target)) => {
            // A link names its host: one for another host sends no secret.
            let invite = match invite {
                Some(text) => match crate::hosted::invite_secret_for(&text, &target.url) {
                    Ok(secret) => Some(secret),
                    Err(message) => {
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: message.into(),
                            }),
                        )
                    }
                },
                None => None,
            };
            HostTarget { invite, ..target }
        }
        Some(Err(message)) => return answer(reply, Ok(Screen::Failed { message })),
        None => return answer(reply, Err(CustodyError::NoStep)),
    };
    link_with(
        &executor,
        Some(target),
        vault,
        address,
        rx,
        reply,
        &CLOCK,
        OfferKind::Node,
    )
    .await
}

/// The host a person chose, reached with no credential: `host.info`, `host.join` and
/// `host.joinStatus` are open to anyone and carry their own proof.
struct HostTarget<H> {
    rpc: H,
    url: String,
    coasys: bool,
    /// The secret of a pasted invite link: sent with the join before the host asks for one.
    invite: Option<String>,
}

/// [`connect_host`], ended early by the window's cancel (`None`; the cancel is answered).
async fn reach_host(
    host: &crate::hosted::HostChoice,
    wait: Duration,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
) -> Option<Result<HostTarget<WsRpcClient>, String>> {
    tokio::select! {
        target = connect_host(host, wait) => Some(target),
        () = wait_cancel(vault, address, rx) => None,
    }
}

/// Reaches the host at its address (the host Coasys runs is at
/// [`crate::hosted::DEFAULT_COASYS_HOST_URL`]), or
/// gives up after `wait`: a host that accepts the connection and never finishes the handshake
/// would hold the step open.
async fn connect_host(
    host: &crate::hosted::HostChoice,
    wait: Duration,
) -> Result<HostTarget<WsRpcClient>, String> {
    let url = match host {
        crate::hosted::HostChoice::Coasys => crate::hosted::coasys_url()?,
        address => address.url(None)?,
    };
    let rpc = match tokio::time::timeout(wait, WsRpcClient::connect(&url, "")).await {
        Ok(Ok(rpc)) => rpc,
        Ok(Err(e)) => {
            log::warn!("custody: the host at {url} did not answer: {e}");
            return Err(crate::hosted::UNREACHABLE.to_string());
        }
        Err(_) => {
            log::warn!("custody: the host at {url} did not finish connecting in {wait:?}");
            return Err(crate::hosted::UNREACHABLE.to_string());
        }
    };
    Ok(HostTarget {
        rpc,
        url,
        coasys: matches!(host, crate::hosted::HostChoice::Coasys),
        invite: None,
    })
}

/// [`run_link`] once the executor answers. `clock` is the offer's clock: the claim deadline is the
/// time the offer opened plus its lifetime, checked while [`LinkFlow::wait_for_claim`] is polled.
async fn link_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    clock: &dyn Clock,
    kind: OfferKind,
) {
    link_with::<R, WsRpcClient>(executor, None, vault, address, rx, reply, clock, kind).await
}

/// [`link_on`], or with a `target` host the offer is handed to ([`follow_host`]) instead of
/// being shown as a link.
#[allow(clippy::too_many_arguments)]
async fn link_with<R: ExecutorRpc, H: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    target: Option<HostTarget<H>>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    clock: &dyn Clock,
    kind: OfferKind,
) {
    // The offer names the store the executor uses, and the claiming device publishes through it.
    let store_url = match trusted_store(executor).await {
        Ok(url) => url,
        Err(refused) => return answer(reply, Ok(refused)),
    };
    let (did, own_key) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    // A host is asked before the person unlocks anything: one that is closed or not a host
    // costs no passphrase.
    let joining = match target {
        Some(target) => match host_prelude(target, vault, address, rx, reply).await {
            Some(joining) => Some(joining),
            None => return,
        },
        None => None,
    };

    // The one unlock of the flow — a flow asks the person to unlock once, not per signature: where
    // this identity's key is sealed, after the passphrase. The unlocking outlives the flow, which
    // pushes the master key with it when the person keeps it on the new device.
    let needs = match passphrase_for(vault, &did) {
        Ok(needs) => needs,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let mut unlocking = vault.unlocking(None);
    if needs {
        answer(reply, Ok(Screen::EnterPassphrase { error: None }));
    }
    let flow = loop {
        if needs {
            let Some(input) = next_input(vault, address, rx, reply).await else {
                return;
            };
            let StepInput::Passphrase { passphrase: p, .. } = input else {
                answer(reply, Err(CustodyError::WrongInput));
                continue;
            };
            unlocking = vault.unlocking(Some(p.into_secret()));
        }
        match LinkFlow::open(
            executor, &unlocking, &did, kind, None, &store_url, clock, &RANDOM,
        )
        .await
        {
            Ok(flow) => break flow,
            Err(ClientError::Vault(VaultError::Cancelled)) if needs => {
                answer(reply, Ok(wrong_passphrase()));
            }
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    };
    if let Some(joining) = joining {
        return follow_host(
            &flow, executor, &unlocking, &did, joining, vault, address, rx, reply,
        )
        .await;
    }
    let link = flow.link();
    let bot = kind == OfferKind::Bot;
    answer(
        reply,
        Ok(Screen::Offer {
            qr_svg: qr_svg(&link),
            link,
            expires: offer_expiry(clock),
            bot,
        }),
    );
    follow_link(
        &flow,
        executor,
        &unlocking,
        &did,
        own_key.as_deref(),
        vault,
        address,
        rx,
        reply,
        bot,
        false,
    )
    .await
}

/// The host a person adds, asked what anyone may ask before the flow goes on.
struct HostJoin<H> {
    target: HostTarget<H>,
    name: String,
    needs_invite: bool,
}

/// Reads what the host says of itself (`host.info`). `None` when the host refuses the join (a
/// screen said why) or the window cancelled meanwhile (answered). The host's sign-up policy alone
/// decides who joins: nothing here checks the person's email. Whether it is full is left to
/// `host.join`, which admits the person's own pending join and refuses the rest.
async fn host_prelude<H: ExecutorRpc>(
    target: HostTarget<H>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Option<HostJoin<H>> {
    let asked = tokio::select! {
        info = crate::hosted::info(&target.rpc) => Some(info),
        () = wait_cancel(vault, address, rx) => None,
    };
    let Some(info) = asked else {
        answer(reply, Err(CustodyError::NoStep));
        return None;
    };
    let info = match info {
        Ok(info) => info,
        Err(message) => {
            answer(reply, Ok(Screen::Failed { message }));
            return None;
        }
    };
    if let Some(message) = info.refuses() {
        answer(reply, Ok(Screen::Failed { message }));
        return None;
    }
    Some(HostJoin {
        target,
        name: info.name,
        needs_invite: info.signup == crate::hosted::Signup::ByInvite,
    })
}

/// The link to a host after its offer is open: the invite where it is asked, then `host.join`
/// (the host's managed agent claims the offer), the match code, and the holder's confirm, which
/// publishes the add. A claim by another key than the device key `host.join` answered ends the
/// step with nothing added. Ends when the host serves the person, or says it is still setting up.
#[allow(clippy::too_many_arguments)]
async fn follow_host<R: ExecutorRpc, H: ExecutorRpc>(
    flow: &LinkFlow<'_, R>,
    executor: &ViaExecutor<R>,
    unlocking: &Unlocking<'_>,
    did: &str,
    joining: HostJoin<H>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    use crate::hosted::{self, JoinRefused};
    let host = joining.name.clone();
    // A host that takes anyone gets no secret.
    let mut invite: Option<String> = joining
        .target
        .invite
        .clone()
        .filter(|_| joining.needs_invite);
    // The host may start to ask for an invite after `host.info` said it did not.
    let mut needs_invite = joining.needs_invite;
    let ask_invite = |error: Option<&str>| Screen::HostInvite {
        host: host.clone(),
        address: joining.target.url.clone(),
        error: error.map(str::to_string),
    };
    answer(
        reply,
        Ok(if needs_invite && invite.is_none() {
            ask_invite(None)
        } else {
            Screen::HostJoining {
                host: host.clone(),
                address: joining.target.url.clone(),
            }
        }),
    );
    let mut claimed: Option<(Claimed, String)> = None;
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        match input {
            StepInput::Invite { code } if needs_invite && claimed.is_none() => {
                match hosted::invite_secret_for(&code, &joining.target.url) {
                    Ok(secret) => {
                        invite = Some(secret);
                        answer(
                            reply,
                            Ok(Screen::HostJoining {
                                host: host.clone(),
                                address: joining.target.url.clone(),
                            }),
                        );
                    }
                    Err(message) => answer(reply, Ok(ask_invite(Some(message)))),
                }
            }
            StepInput::WaitClaim if claimed.is_none() && (invite.is_some() || !needs_invite) => {
                // A cancel ends the wait for the host. A join the host completed meanwhile is
                // left as a cancel after the answer leaves it: pending, it expires on its own
                // (the host's pending time), and a retry takes it over at once only with its
                // handle: the host replaces a pending join of a person for the call that holds
                // the handle, and answers "already a tenant" to any other until it expires. So
                // the handle of the first call is kept and sent with the next call to this host.
                let offer = flow.offer_string();
                let earlier = hosted::pending_join(did, &joining.target.url);
                let asked = tokio::select! {
                    joined = hosted::join(
                        &joining.target.rpc,
                        did,
                        &offer,
                        invite.as_deref(),
                        earlier.as_deref(),
                    ) => Some(joined),
                    () = wait_cancel(vault, address, rx) => None,
                };
                let Some(asked) = asked else {
                    return answer(reply, Err(CustodyError::NoStep));
                };
                let joined = match asked {
                    Ok(joined) => joined,
                    Err(e) => match hosted::join_refused(&e) {
                        JoinRefused::Invite => {
                            invite = None;
                            needs_invite = true;
                            answer(
                                reply,
                                Ok(ask_invite(Some(
                                    "That invite doesn't work. Ask for a new one.",
                                ))),
                            );
                            continue;
                        }
                        JoinRefused::Stopped(message) => {
                            return answer(reply, Ok(Screen::Failed { message }))
                        }
                    },
                };
                hosted::keep_join(did, &joining.target.url, &joined.join_handle);
                // A host that kept this person's data serves them again at once and claims no
                // offer: there is no device to confirm.
                // Only a join the host confirms pending waits for the claim: a status that
                // could not be read says nothing of whether this offer is claimed at all.
                let Some(state) =
                    first_status(&joining.target.rpc, &joined.join_handle, vault, address, rx)
                        .await
                else {
                    return answer(reply, Err(CustodyError::NoStep));
                };
                match state {
                    Ok(hosted::JoinState::Pending) => {}
                    Ok(hosted::JoinState::Active) => {
                        hosted::forget_join(did, &joining.target.url);
                        return answer(
                            reply,
                            Ok(Screen::HostedAdded {
                                host,
                                active: true,
                                note: None,
                            }),
                        );
                    }
                    Ok(hosted::JoinState::Ended(why)) => {
                        log::warn!("custody: the host ended the join: {why}");
                        hosted::forget_join(did, &joining.target.url);
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: "The host ended the join before it finished. Try again."
                                    .into(),
                            }),
                        );
                    }
                    Err(e) => {
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: hosted::unreachable_host(&e),
                            }),
                        );
                    }
                }
                let outcome = tokio::select! {
                    claim = flow.wait_for_claim() => Some(claim),
                    () = wait_cancel(vault, address, rx) => None,
                };
                match outcome {
                    // The offer is unbound and the store saw its secret in the host's claim: only
                    // a claim by the key `host.join` named is the host's. Another is refused before
                    // anything is signed; the join's handle stays for a retry, and the offer ends
                    // unspent at its expiry, as an offer of any join that stops here does.
                    Some(Ok(claim)) if !joined.claimed_by_host(&claim.device_key) => {
                        log::warn!(
                            "custody: the claim of the host's offer is by {}, not by the host's {}",
                            claim.device_key,
                            joined.device_did
                        );
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: crate::hosted::NOT_THE_HOSTS_CLAIM.into(),
                            }),
                        );
                    }
                    Some(Ok(claim)) => {
                        let screen = Screen::HostMatch {
                            code: claim.match_code.clone(),
                            host: host.clone(),
                            address: joining.target.url.clone(),
                        };
                        claimed = Some((claim, joined.join_handle));
                        answer(reply, Ok(screen));
                    }
                    Some(Err(e)) => return answer(reply, Ok(failed(&e))),
                    None => return answer(reply, Err(CustodyError::NoStep)),
                }
            }
            StepInput::Confirm { name, .. } if claimed.is_some() => {
                let (claim, handle) = claimed.take().expect("checked above");
                let (kind, place) = if joining.target.coasys {
                    (DeviceKind::CoasysCloud, Place::CoasysCloud)
                } else {
                    (DeviceKind::CommunityHost, Place::CommunityHost)
                };
                let entry = DeviceEntry {
                    name: given_name(name).unwrap_or_else(|| host.clone()),
                    kind,
                    place: Some(place),
                    address: Some(joining.target.url.clone()),
                    runs_executor: true,
                    holds_master: Holds::No,
                    master_index: None,
                    vault: None,
                    operator: None,
                    holder_fact: None,
                };
                // A host never keeps the master key: it serves the person with its own agent.
                let linked = match flow.confirm(&claim, entry, false).await {
                    Ok(linked) => linked,
                    Err(e) => return answer(reply, Ok(failed(&e))),
                };
                let note = host_listed_note(&linked.record);
                // The add stands: the host serves the person once it sees it, and a join of
                // this person later is a new one.
                hosted::forget_join(did, &joining.target.url);
                // The pending pushes run beside the wait for the host, not before it: the
                // window's reply and its cancel do not wait on an unlock or an executor call.
                return finish_hosted_add(
                    &joining.target.rpc,
                    &handle,
                    host,
                    note,
                    retry_quietly(executor, unlocking, did),
                    vault,
                    address,
                    rx,
                    reply,
                )
                .await;
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

/// `host.joinStatus` for `handle`, ended early by the window's cancel (`None`; the cancel is
/// answered): a host that does not answer holds the call until its timeout otherwise.
async fn status_unless_cancelled<H: ExecutorRpc>(
    rpc: &H,
    handle: &str,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
) -> Option<Result<crate::hosted::JoinState, ad4m_identity_client::RpcError>> {
    tokio::select! {
        state = crate::hosted::status(rpc, handle) => Some(state),
        () = wait_cancel(vault, address, rx) => None,
    }
}

/// How often the first look at a join is asked before the host counts as not answering.
const FIRST_STATUS_LOOKS: usize = 3;

/// The state of the join just made, looked at again (every [`JOIN_POLL`]) when the host fails to
/// answer, so a hiccup is not read as "not yet active". `None` when the window cancelled.
async fn first_status<H: ExecutorRpc>(
    rpc: &H,
    handle: &str,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
) -> Option<Result<crate::hosted::JoinState, ad4m_identity_client::RpcError>> {
    let mut state = status_unless_cancelled(rpc, handle, vault, address, rx).await?;
    for _ in 1..FIRST_STATUS_LOOKS {
        if state.is_ok() {
            break;
        }
        tokio::select! {
            () = tokio::time::sleep(JOIN_POLL) => {}
            () = wait_cancel(vault, address, rx) => return None,
        }
        state = status_unless_cancelled(rpc, handle, vault, address, rx).await?;
    }
    Some(state)
}

/// The end of the add, once the holder's confirm published it: follows the host's join until it
/// serves the person. A cancel during the wait is answered with the same `hosted-added` screen as the
/// pending step, with its `note`: the add stands, only whether the host serves yet is left unknown
/// (`active: false`), and a host that closes the window on the cancel's reply must not lose the note.
/// `retry` (the retry of pushes that wait for the network) runs beside the wait, so neither the
/// reply of the add nor a cancel waits for it; what the wait leaves of it runs on after the reply,
/// as a push it delivered is off the retry list and its mark would never be written.
#[allow(clippy::too_many_arguments)]
async fn finish_hosted_add<H: ExecutorRpc>(
    rpc: &H,
    handle: &str,
    host: String,
    note: Option<String>,
    retry: impl std::future::Future<Output = ()>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let follow =
        crate::hosted::until_active(rpc, handle, JOIN_POLL, crate::hosted::ACTIVATION_WAIT);
    tokio::pin!(follow, retry);
    // `retry` (the pushes on the retry list) is best effort: the reply and a cancel never wait
    // for it, and it is never dropped half way (see the end).
    let mut retrying = true;
    let (followed, cancel) = loop {
        tokio::select! {
            followed = &mut follow => break (Some(followed), None),
            cancel = next_cancel(vault, address, rx) => break (None, cancel),
            () = &mut retry, if retrying => retrying = false,
        }
    };
    let active = match followed {
        Some(Ok(active)) => active,
        Some(Err(why)) => {
            log::warn!("custody: the host's join was not followed to its end: {why}");
            false
        }
        None => false,
    };
    let screen = Screen::HostedAdded { host, active, note };
    let mut cancels: Vec<CancelReply> = cancel.into_iter().collect();
    // Cancels queued by now are this cancel's too: a second left to the idle service would be
    // answered with no screen, and the window would close over the note.
    while let Ok(request) = rx.try_recv() {
        match request {
            Request::Cancel(r) => cancels.push(r),
            Request::Public(r) => {
                let _ = r.send(public_state(vault, address).await);
            }
            Request::Forget(r) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Request::Start(_, r) | Request::Step(_, r) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
        }
    }
    for cancel in cancels {
        let _ = cancel.send(Some(screen.clone()));
    }
    answer(reply, Ok(screen));
    // After the reply, so nothing waits for it, but not dropped: a push it delivered is off the
    // retry list, and no later retry writes the mark that says so if this one stops before it.
    // A cancel that comes meanwhile is answered at once (the flow is over, so it finds nothing to
    // cancel: the sidecar's shutdown waits for that answer). A blocking keychain unlock inside
    // the retry still holds this thread until the unlock returns.
    while retrying {
        tokio::select! {
            () = &mut retry => retrying = false,
            cancel = next_cancel(vault, address, rx) => match cancel {
                Some(r) => {
                    let _ = r.send(None);
                }
                None => {
                    retry.as_mut().await;
                    retrying = false;
                }
            },
        }
    }
}

/// The identity this computer speaks for and this computer's key id in its log, finishing a
/// pending identity first. A screen that ends the step when there is none.
async fn holder_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
) -> Result<(String, Option<String>), Screen> {
    // Finishing a pending identity publishes, as every step through here changes the store.
    trusted_store(executor).await?;
    finish_pending_quietly(executor, vault).await;
    match executor.status().await {
        Ok(status) => match status.did {
            Some(did) => Ok((did, status.key_id)),
            None => Err(Screen::Failed {
                message: "Make your identity first.".into(),
            }),
        },
        Err(e) => Err(failed(&ClientError::from(e))),
    }
}

fn wrong_passphrase() -> Screen {
    Screen::EnterPassphrase {
        error: Some("That passphrase doesn't open your master key.".into()),
    }
}

/// The link screen's note for a master key that did not reach `key_id`'s inbox: a push still on
/// the retry list goes again at the next unlock; one the store refused for good is off the list,
/// so the new device asks for the key itself.
fn master_note(vault: &dyn ad4m_identity_client::Vault, key_id: &str) -> &'static str {
    let retried = vault
        .pending_pushes()
        .is_ok_and(|pushes| pushes.iter().any(|p| p.key_id == key_id));
    if retried {
        "The master key wasn't sent yet. Send it again in Settings > Devices."
    } else {
        "The master key couldn't be sent. On that device, use Ask for master key."
    }
}

/// The link after its offer is out (a link shown, or a ticket put for a scanned code): waits for
/// the claim, shows the match code with the choices the device allows, and confirms.
///
/// The device is listed by the name the person gives (else the name it suggested). The first
/// link also lists this computer, which made the identity before any record existed, under the
/// name the person gives it then: the Devices page shows every device by name from then on.
///
/// Its kind is partly a guess: ad4m's claim carries a name hint and whether the device may keep the
/// master key, never what the device is. A device whose string says `browser` (`browser`) is
/// written as a browser, which runs no executor and never keeps the master key. Of the others, one
/// that may keep it is written as a computer, any other as a server; a phone writes its own entry as a phone app once it reads its devices
/// (`ad4m-phone-custody`, `PhoneIdentity::devices`).
#[allow(clippy::too_many_arguments)]
async fn follow_link<R: ExecutorRpc>(
    flow: &LinkFlow<'_, R>,
    executor: &ViaExecutor<R>,
    unlocking: &Unlocking<'_>,
    did: &str,
    own_key: Option<&str>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    bot: bool,
    browser: bool,
) {
    let own_listed = match (own_key, record::read(executor, unlocking, did).await) {
        (Some(key), Ok(opened)) => opened.is_some_and(|o| o.record.devices.contains_key(key)),
        // Unknown: not asked, rather than a second entry over one the record may hold.
        (_, Err(_)) | (None, _) => true,
    };
    let mut claimed: Option<Claimed> = None;
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        match input {
            StepInput::WaitClaim if claimed.is_none() => {
                // Waits for the claim, or for the window to cancel meanwhile.
                let outcome = tokio::select! {
                    claim = flow.wait_for_claim() => Some(claim),
                    () = wait_cancel(vault, address, rx) => None,
                };
                match outcome {
                    Some(Ok(claim)) => {
                        let screen = Screen::Match {
                            code: claim.match_code.clone(),
                            hint: claim.hint.clone(),
                            can_keep: flow.may_keep(&claim) && !browser,
                            own_name: !own_listed,
                            bot,
                            browser,
                        };
                        claimed = Some(claim);
                        answer(reply, Ok(screen));
                    }
                    Some(Err(e)) => return answer(reply, Ok(failed(&e))),
                    None => return answer(reply, Err(CustodyError::NoStep)),
                }
            }
            StepInput::Confirm {
                name,
                keep_master,
                this_name,
            } if claimed.is_some() => {
                let claim = claimed.take().expect("checked above");
                let app = flow.may_keep(&claim) && !browser;
                let device = match (bot, browser) {
                    (true, _) => NewDevice::Bot,
                    (false, true) => NewDevice::Browser,
                    (false, false) => NewDevice::Other,
                };
                let entry = linked_entry(given_name(name), claim.hint.clone(), device, app);
                let linked = match flow.confirm(&claim, entry, keep_master && app).await {
                    Ok(linked) => linked,
                    Err(e) => return answer(reply, Ok(failed(&e))),
                };
                let mut notes = Vec::new();
                if let (false, Some(own)) = (own_listed, own_key) {
                    let changes = list_own(
                        own.to_string(),
                        given_name(this_name),
                        true,
                        kept_index(vault, did),
                    );
                    match record::write(executor, unlocking, did, &changes, &RANDOM).await {
                        Ok(_) => owe_unproven(vault, did).await,
                        Err(e) => {
                            log::warn!("custody: this computer was not listed in the record: {e}");
                            notes.push(
                                "This computer's name wasn't saved. Rename it in Settings > \
                                 Devices.",
                            );
                        }
                    }
                }
                if let Err(e) = &linked.record {
                    log::warn!("custody: the linked device was not listed in the record: {e}");
                    notes.push("Its name wasn't saved. Rename it in Settings > Devices.");
                }
                if let Some(Err(e)) = &linked.master {
                    log::warn!("custody: the master key was not put in its inbox: {e}");
                    notes.push(master_note(unlocking, &linked.key_id));
                }
                finish_owed(executor, vault, unlocking, did).await;
                return answer(
                    reply,
                    Ok(Screen::Linked {
                        seq: linked.head.seq,
                        master_sent: matches!(linked.master, Some(Ok(_))),
                        note: (!notes.is_empty()).then(|| notes.join(" ")),
                        bot,
                    }),
                );
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

/// A name the person typed, trimmed; `None` when blank.
fn given_name(name: Option<String>) -> Option<String> {
    name.map(|n| n.trim().to_string()).filter(|n| !n.is_empty())
}

/// This computer's entry in the record: the desktop app, holding the master key or not, with the
/// index of the one it keeps and the id of the vault it keeps it in when both are known (`None`:
/// unknown, or none held — a `true` without them proves no copy). Unnamed, it is
/// [`computer_name`]: the record is read by every device, and "This computer" is only true on this
/// one, whose own Settings say so beside its row.
fn this_computer(name: Option<String>, holds: bool, kept: Option<(u32, VaultId)>) -> DeviceEntry {
    DeviceEntry {
        name: name.unwrap_or_else(|| computer_name(std::env::consts::OS).into()),
        kind: DeviceKind::DesktopApp,
        place: Some(Place::Computer),
        address: None,
        runs_executor: true,
        holds_master: if holds { Holds::Yes } else { Holds::No },
        master_index: kept.filter(|_| holds).map(|(index, _)| index),
        vault: kept.filter(|_| holds).map(|(_, vault)| vault),
        operator: None,
        holder_fact: None,
    }
}

/// The name a computer the person did not name goes by on every device: what it is, by the system
/// it runs (`std::env::consts::OS`). Not its host name, which can carry a person's name to devices
/// and screens it was never chosen for.
fn computer_name(os: &str) -> &'static str {
    match os {
        "macos" => "Mac",
        "windows" => "Windows PC",
        "linux" => "Linux computer",
        _ => "Computer",
    }
}

/// The changes that list this computer ([`this_computer`]) under its key id `own`: its entry and,
/// when its vault says which master it keeps, the holder fact its vault proved of that
/// ([`DesktopVault::holder_fact`]; none proven, none written, see [`owe_unproven`]). Only that
/// fact, never the entry, gets it a new master key after a rotation and counts it as another copy.
fn list_own(
    own: String,
    name: Option<String>,
    holds: bool,
    kept: Option<(u32, VaultId)>,
) -> Vec<Change> {
    let mut changes = vec![Change::Device {
        key_id: own,
        entry: this_computer(name, holds, kept),
    }];
    if let (true, Some((index, _))) = (holds, kept) {
        changes.push(Change::HolderFact { kept: Some(index) });
    }
    changes
}

/// The index the vault's master item for `did` carries, with this vault's id for `did`, when it
/// carries one and the id reads: the pair a holding names in the record ([`DeviceEntry::vault`]).
/// Either unknown is `None`, never a fresh guess.
fn kept_index(vault: &DesktopVault, did: &str) -> Option<(u32, VaultId)> {
    let scid = ad4m_identity_core::scid_of(did)?;
    let index = vault.master_index(scid).ok().flatten()?;
    let id = vault.vault_id(scid).ok()?;
    Some((index, id))
}

/// After this computer was listed: where its vault keeps a master key with no proven holder fact
/// beside it (kept by an earlier build, or its proof failed), the mark is owed, so the next step
/// that opens the key proves it ([`write_owed_mark`]).
async fn owe_unproven(vault: &Arc<DesktopVault>, did: &str) {
    let Some(scid) = ad4m_identity_core::scid_of(did) else {
        return;
    };
    let (vault, scid) = (Arc::clone(vault), scid.to_string());
    let owed = keychain_call(move || -> Result<(), VaultError> {
        if vault.master_index(&scid)?.is_some() && vault.holder_fact(&scid)?.is_none() {
            vault.owe_mark(&scid)?;
        }
        Ok(())
    })
    .await;
    if let Err(e) = owed {
        log::warn!("custody: the holder mark could not be noted as owed: {e}");
    }
}

/// What a step that holds the passphrase finishes before its last screen: the pushes on the retry
/// list, and a holder mark owed ([`write_owed_mark`]), which a sealed key may be waiting for.
async fn finish_owed<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    unlocking: &Unlocking<'_>,
    did: &str,
) {
    retry_quietly(executor, unlocking, did).await;
    write_owed_mark(executor, vault, unlocking, did).await;
}

/// Pushes again what the retry list keeps for `did`, with `unlocking`. Failures stay on the list
/// for the next unlock and are only logged: the step that called this succeeded either way.
async fn retry_quietly<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    unlocking: &Unlocking<'_>,
    did: &str,
) {
    match retry_pushes(executor, unlocking, did, &CLOCK, &RANDOM).await {
        Ok(retried) => {
            for (key_id, pushed) in &retried.pushes {
                match pushed {
                    Ok(_) => log::info!("custody: the master key reached {key_id}"),
                    Err(e) => log::warn!("custody: the master key did not reach {key_id} yet: {e}"),
                }
            }
            if let Some(Err(e)) = retried.record {
                log::warn!("custody: the record was not marked after the pushes: {e}");
            }
        }
        Err(e) => log::warn!("custody: the master-key pushes were not tried again: {e}"),
    }
}

// ─── link by scan (the holder's side) ───────────────────────────────────────────

/// The holder takes the new device's code (scanned or pasted), opens an offer bound to its key and
/// puts the ticket where the device reads it; then the link goes on as one the device claimed.
async fn run_scan(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    let store_url = match trusted_store(&executor).await {
        Ok(url) => url,
        Err(refused) => return answer(reply, Ok(refused)),
    };
    let (did, own_key) = match holder_of(&executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let needs = match passphrase_for(vault, &did) {
        Ok(needs) => needs,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };

    // The code first: one that cannot link is said before any passphrase is asked for.
    answer(reply, Ok(Screen::EnterCode { error: None }));
    let device = loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Code { code } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        match check_code(&code, &store_url, CLOCK.now()) {
            Ok(checked) => break checked,
            Err(error) => answer(reply, Ok(Screen::EnterCode { error: Some(error) })),
        }
    };

    let mut unlocking = vault.unlocking(None);
    if needs {
        answer(reply, Ok(Screen::EnterPassphrase { error: None }));
    }
    let flow = loop {
        if needs {
            let Some(input) = next_input(vault, address, rx, reply).await else {
                return;
            };
            let StepInput::Passphrase { passphrase: p, .. } = input else {
                answer(reply, Err(CustodyError::WrongInput));
                continue;
            };
            unlocking = vault.unlocking(Some(p.into_secret()));
        }
        match LinkFlow::scan(
            &executor,
            &unlocking,
            &did,
            // A page's string says so, and its key goes into the log marked as a sign-in key.
            device.kind.offer_kind(),
            &device,
            &store_url,
            &CLOCK,
            &RANDOM,
        )
        .await
        {
            Ok(flow) => break flow,
            Err(ClientError::Vault(VaultError::Cancelled)) if needs => {
                answer(reply, Ok(wrong_passphrase()));
            }
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    };
    answer(
        reply,
        Ok(Screen::CodeSent {
            expires: offer_expiry(&CLOCK),
        }),
    );
    follow_link(
        &flow,
        &executor,
        &unlocking,
        &did,
        own_key.as_deref(),
        vault,
        address,
        rx,
        reply,
        false,
        device.kind == ShownBy::SignIn,
    )
    .await
}

/// The device string in `code`, when it can be linked now through `store_url`; else what to tell
/// the person. `code` is the string, or the link a browser shows around it
/// (`https://<auth domain>/link#<device string>`). Its `kind` says what shows it, never the form.
fn check_code(code: &str, store_url: &str, now: u64) -> Result<DeviceString, String> {
    let device = DeviceString::parse_link(code).map_err(|_| {
        "That isn't a device code. Copy the whole code from the new device.".to_string()
    })?;
    if now >= device.exp {
        return Err("That code expired. Show a new code on the new device.".into());
    }
    if device.store.trim_end_matches('/') != store_url.trim_end_matches('/') {
        return Err(format!(
            "That device uses a different identity store ({}). Both devices need the same one.",
            device.store
        ));
    }
    Ok(device)
}

// ─── show my code (the new device's side) ────────────────────────────────────────

/// The new device shows its code; a holder scans it, the executor claims the ticket the holder
/// put for it (`link-ticket`), the person compares the match code, and the device follows the
/// claim until the holder confirms. The main window's state is read beside it into `reads`, which
/// the service keeps polling once the flow ends.
async fn run_show_code(reads: &mut StateReads<'_>, rx: &mut Rx, reply: &mut Reply) {
    let executor = match connect(reads.address, reads.vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    // Subscribed before the code exists, so a claim made at once is not missed.
    let events = match executor
        .rpc()
        .rpc()
        .watch_events(json!({ "link-ticket": null }))
        .await
    {
        Ok(events) => events,
        Err(e) => {
            log::warn!("custody: link-ticket events cannot be watched: {e}");
            return answer(
                reply,
                Ok(Screen::Failed {
                    message: "The identity service on this computer is still starting. Try \
                              again in a moment."
                        .into(),
                }),
            );
        }
    };
    show_code_on(&executor, events, reads, rx, reply).await
}

/// [`run_show_code`] once the executor answers and its `link-ticket` events are watched.
async fn show_code_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    mut events: broadcast::Receiver<Value>,
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    if let Err(refused) = trusted_store(executor).await {
        return answer(reply, Ok(refused));
    }
    // An identity made here and never published is this computer's: it is finished rather than
    // linked over.
    finish_pending_quietly(executor, reads.vault).await;
    match executor.status().await {
        Ok(status) => {
            if status.did.is_some() {
                return answer(
                    reply,
                    Ok(Screen::Failed {
                        message: "This computer already has an identity, so it can't link to \
                                  another."
                            .into(),
                    }),
                );
            }
        }
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    }
    let prepared = match executor
        .rpc()
        .call("identity.prepareDevice", json!({}))
        .await
    {
        Ok(prepared) => prepared,
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    };
    let (Some(code), Some(expires)) = (prepared["device"].as_str(), prepared["expires"].as_u64())
    else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "Couldn't make a code. Try again.".into(),
            }),
        );
    };
    answer(
        reply,
        Ok(Screen::DeviceCode {
            code: code.to_string(),
            qr_svg: qr_svg(code),
            expires,
        }),
    );

    // The main window's state is read beside the steps, never in their way: a slow read holds
    // neither a cancel nor the claim's deadline. A read still under way when the step's own
    // answer went out stays in `reads`, which the service goes on polling beside what comes next.
    follow_code(executor, &mut events, code, expires, reads, rx, reply).await;
}

/// [`show_code_on`] once the code is shown: the window's steps until the link ends or the window
/// cancels. Any cancel ends the code `device` (its ticket read and every claim from it) and the
/// claim seen here ([`cancel_claim`]).
async fn follow_code<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    events: &mut broadcast::Receiver<Value>,
    device: &str,
    expires: u64,
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let mut claim: Option<Claim> = None;
    loop {
        let input = match next_input_beside(reads, rx, reply).await {
            Ok(input) => input,
            Err(cancel) => {
                // A ticket already in before the window waited for it is ended with the cancel.
                let ready = match claim {
                    Some(_) => None,
                    None => ticket_ready(events).map(Claim::from_ticket),
                };
                return cancel_claim(
                    executor,
                    device,
                    claim.as_ref().or(ready.as_ref()),
                    Cancelled {
                        cancel,
                        ..Default::default()
                    },
                    reads,
                    rx,
                    reply,
                )
                .await;
            }
        };
        match input {
            StepInput::WaitLink if claim.is_none() => {
                let wait = Duration::from_secs(expires.saturating_sub(CLOCK.now()));
                // A ticket in beside a cancel is taken first, so the cancel ends its claim. The
                // state requests taken meanwhile stay with `reads`, whichever side wins.
                let outcome = tokio::select! {
                    biased;
                    claimed = tokio::time::timeout(wait, next_ticket(events)) => Ok(claimed),
                    cancel = next_cancel_beside(reads, rx) => Err(cancel),
                };
                match outcome {
                    Err(cancel) => {
                        // A ticket that came in as the cancel was taken is ended with it.
                        let claim = ticket_ready(events).map(Claim::from_ticket);
                        return cancel_claim(
                            executor,
                            device,
                            claim.as_ref(),
                            Cancelled {
                                cancel,
                                ..Default::default()
                            },
                            reads,
                            rx,
                            reply,
                        )
                        .await;
                    }
                    Ok(Err(_)) => {
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: "The code expired. Show a new code to try again.".into(),
                            }),
                        )
                    }
                    Ok(Ok(None)) => {
                        return answer(
                            reply,
                            Ok(Screen::Failed {
                                message: "The app stopped responding. Try again in a moment."
                                    .into(),
                            }),
                        )
                    }
                    Ok(Ok(Some(claimed))) => {
                        let claimed = Claim::from_ticket(claimed);
                        answer(reply, Ok(claimed.screen()));
                        claim = Some(claimed);
                    }
                }
            }
            StepInput::WaitJoin if claim.is_some() => {
                let claim = claim.as_mut().expect("checked above");
                match follow_claim(executor, claim, reads, rx, reply).await {
                    Err(cancel) => {
                        return cancel_claim(
                            executor,
                            device,
                            Some(claim),
                            cancel,
                            reads,
                            rx,
                            reply,
                        )
                        .await
                    }
                    // The other device confirmed; the person has yet to accept here.
                    Ok(screen @ Screen::DeviceMatch { .. }) => answer(reply, Ok(screen)),
                    Ok(screen) => return answer(reply, Ok(screen)),
                }
            }
            StepInput::Accept if claim.as_ref().is_some_and(Claim::awaits_accept) => {
                let claim = claim.as_mut().expect("checked above");
                match accept_or_cancel(executor, claim, reads, rx).await {
                    Err(cancel) => {
                        return cancel_claim(
                            executor,
                            device,
                            Some(claim),
                            Cancelled {
                                cancel,
                                waiting: None,
                            },
                            reads,
                            rx,
                            reply,
                        )
                        .await
                    }
                    Ok(Err(screen)) => return answer(reply, Ok(screen)),
                    Ok(Ok(())) => {}
                }
                let screen = match follow_claim(executor, claim, reads, rx, reply).await {
                    Err(cancel) => {
                        return cancel_claim(
                            executor,
                            device,
                            Some(claim),
                            cancel,
                            reads,
                            rx,
                            reply,
                        )
                        .await
                    }
                    Ok(screen) => screen,
                };
                return answer(reply, Ok(screen));
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

/// A ticket this executor claimed (`link-ticket`). `needs_accept`: the executor binds only once the
/// person accepts the identity here (`needsAccept`, from coasys/ad4m#1635; absent before it).
struct TicketClaimed {
    did: String,
    offer_id: String,
    match_code: String,
    needs_accept: bool,
}

/// The claim the new device follows, from its `link-ticket` to the join.
struct Claim {
    offer_id: String,
    did: String,
    code: String,
    needs_accept: bool,
    /// When the claim can no longer be confirmed.
    deadline: u64,
    /// The person accepted the identity here (`identity.acceptJoin`).
    accepted: bool,
    /// The holder confirmed (`awaiting-accept`), and the window was told.
    confirmed: bool,
}

impl Claim {
    fn screen(&self) -> Screen {
        Screen::DeviceMatch {
            code: self.code.clone(),
            did: self.did.clone(),
            needs_accept: self.needs_accept,
            accepted: self.accepted,
            confirmed: self.confirmed,
        }
    }

    /// The executor waits for the person to accept the identity here.
    fn awaits_accept(&self) -> bool {
        self.needs_accept && !self.accepted
    }

    /// The claim `ticket` made, from now.
    fn from_ticket(ticket: TicketClaimed) -> Claim {
        Claim {
            offer_id: ticket.offer_id,
            did: ticket.did,
            code: ticket.match_code,
            needs_accept: ticket.needs_accept,
            // The offer lives at most `OFFER_TTL_S` from its claim, and the holder's confirm may
            // land in the store's grace after it.
            deadline: CLOCK.now() + OFFER_TTL_S + CONFIRM_GRACE_S,
            accepted: false,
            confirmed: false,
        }
    }
}

/// The next `link-ticket` event; `None` once the connection closed.
async fn next_ticket(events: &mut broadcast::Receiver<Value>) -> Option<TicketClaimed> {
    loop {
        match events.recv().await {
            Ok(event) => {
                if let Some(ticket) = ticket_of(&event) {
                    return Some(ticket);
                }
            }
            Err(broadcast::error::RecvError::Lagged(_)) => {}
            Err(broadcast::error::RecvError::Closed) => return None,
        }
    }
}

/// A `link-ticket` event already received, without waiting for one.
fn ticket_ready(events: &mut broadcast::Receiver<Value>) -> Option<TicketClaimed> {
    loop {
        match events.try_recv() {
            Ok(event) => {
                if let Some(ticket) = ticket_of(&event) {
                    return Some(ticket);
                }
            }
            Err(broadcast::error::TryRecvError::Lagged(_)) => {}
            Err(_) => return None,
        }
    }
}

/// The ticket `event` is, if it is a `link-ticket` with its fields.
fn ticket_of(event: &Value) -> Option<TicketClaimed> {
    if event["type"] != "link-ticket" {
        return None;
    }
    let text = |key: &str| event[key].as_str().map(str::to_string);
    match (text("did"), text("offerId"), text("matchCode")) {
        (Some(did), Some(offer_id), Some(match_code)) => Some(TicketClaimed {
            did,
            offer_id,
            match_code,
            needs_accept: event["needsAccept"].as_bool().unwrap_or(false),
        }),
        _ => {
            log::warn!("custody: a link-ticket event without its fields");
            None
        }
    }
}

/// Follows this executor's claim (`identity.joinStatus`) every [`JOIN_POLL`] until the holder
/// confirms it (`Joined`), the offer ends, or the claim's deadline passes — each call and each wait
/// cut off there. While it waits it answers the window: a cancel ends it (`Err`, with the cancel's
/// reply for [`cancel_claim`]), and an [`StepInput::Accept`] accepts the identity, answers the
/// waiting request with the accepted `DeviceMatch` and becomes the request this answers. A claim
/// the holder confirmed but the person has not accepted (`awaiting-accept`) answers `DeviceMatch`
/// once, so the window asks. The main window's state is read beside it ([`StateReads`]), so a slow
/// read holds neither a cancel nor the deadline.
async fn follow_claim<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    claim: &mut Claim,
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Result<Screen, Cancelled> {
    let closed = claim_closed;
    let mut next_poll = tokio::time::Instant::now();
    loop {
        if claim.deadline <= CLOCK.now() {
            return Ok(closed());
        }
        let offer_id = claim.offer_id.clone();
        let deadline = claim.deadline;
        let poll = async move {
            tokio::time::sleep_until(next_poll).await;
            let left = deadline.saturating_sub(CLOCK.now());
            tokio::time::timeout(
                Duration::from_secs(left),
                executor
                    .rpc()
                    .call("identity.joinStatus", json!({ "offerId": offer_id })),
            )
            .await
        };
        let polled = tokio::select! {
            join = poll => Some(join),
            request = reads.recv(rx) => {
                match request {
                    None => return Err(Cancelled::default()),
                    Some(Request::Cancel(r)) => {
                        return Err(Cancelled {
                            cancel: Some(r),
                            ..Default::default()
                        })
                    }
                    Some(Request::Public(r)) => reads.ask(r),
                    Some(Request::Forget(r)) => {
                        let _ = r.send(Err(CustodyError::Busy));
                    }
                    Some(Request::Start(_, r)) => {
                        let _ = r.send(Err(CustodyError::Busy));
                    }
                    Some(Request::Step(StepInput::Accept, r)) if claim.awaits_accept() => {
                        match accept_or_cancel(executor, claim, reads, rx).await {
                            // The wait and the accept are both cut short: the cancel answers both.
                            Err(cancel) => {
                                let waiting = reply.replace(r);
                                return Err(Cancelled { cancel, waiting });
                            }
                            Ok(Err(screen)) => {
                                answer(reply, Ok(screen.clone()));
                                *reply = Some(r);
                                return Ok(screen);
                            }
                            Ok(Ok(())) => {}
                        }
                        answer(reply, Ok(claim.screen()));
                        *reply = Some(r);
                        // Asked again at once: the holder may have confirmed already.
                        next_poll = tokio::time::Instant::now();
                    }
                    Some(Request::Step(_, r)) => {
                        let _ = r.send(Err(CustodyError::Busy));
                    }
                }
                None
            }
        };
        let Some(join) = polled else {
            continue;
        };
        let join = match join {
            Ok(Ok(join)) => join,
            Ok(Err(e)) => return Ok(failed(&ClientError::from(e))),
            Err(_) => return Ok(closed()),
        };
        match join["state"].as_str() {
            Some("claimed") => {}
            // The holder confirmed; the executor binds once the person accepts here.
            Some("awaiting-accept") => {
                if !claim.accepted && !claim.confirmed {
                    claim.needs_accept = true;
                    claim.confirmed = true;
                    return Ok(claim.screen());
                }
            }
            Some("cancelled") => return Ok(cancelled_here()),
            Some("spent") => {
                return Ok(match (join["did"].as_str(), join["keyId"].as_str()) {
                    (Some(did), Some(key_id)) => Screen::Joined {
                        did: did.to_string(),
                        key_id: key_id.to_string(),
                    },
                    _ => Screen::Failed {
                        message: "The link was confirmed, but this computer isn't one of your \
                                  devices yet. Show a new code to try again."
                            .into(),
                    },
                })
            }
            other => {
                log::warn!(
                    "custody: the link ended unconfirmed ({})",
                    other.unwrap_or("unknown")
                );
                return Ok(Screen::Failed {
                    message: "The link wasn't confirmed. Show a new code to try again.".into(),
                });
            }
        }
        next_poll = tokio::time::Instant::now()
            + JOIN_POLL.min(Duration::from_secs(
                claim.deadline.saturating_sub(CLOCK.now()),
            ));
    }
}

/// The person accepts the identity of `offer_id` here: the executor may record it as its operator
/// once the holder confirms. `identity.acceptJoin` `{ offerId }` → `{ accepted: true }` is new in
/// coasys/ad4m#1635 and not in the client this crate pins yet, so it is called by name.
async fn accept_join<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    offer_id: &str,
) -> Result<(), Screen> {
    match executor
        .rpc()
        .call("identity.acceptJoin", json!({ "offerId": offer_id }))
        .await
    {
        Ok(_) => Ok(()),
        Err(e) if e.code == 409 && e.message.starts_with("cancelled") => Err(cancelled_here()),
        Err(e) if e.code == 404 => Err(Screen::Failed {
            message: "This link has closed. Show a new code to try again.".into(),
        }),
        Err(e) => Err(failed(&ClientError::from(e))),
    }
}

/// [`accept_join`] while the window can still cancel: the accept is cut off at the claim's
/// deadline, and a cancel that arrives meanwhile ends the wait (`Err`, with the cancel's reply for
/// [`cancel_claim`], which ends the executor's claim before it answers). The main window's state is
/// read beside the accept ([`StateReads`]): its lookup is several calls to the executor, which
/// would otherwise hold a cancel past the claim's deadline. Anything else is refused. `Ok` holds
/// what the accept came to; accepted, the claim says so.
async fn accept_or_cancel<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    claim: &mut Claim,
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
) -> Result<Result<(), Screen>, Option<CancelReply>> {
    let offer_id = claim.offer_id.clone();
    let left = Duration::from_secs(claim.deadline.saturating_sub(CLOCK.now()));
    let accepting = tokio::time::timeout(left, accept_join(executor, &offer_id));
    tokio::pin!(accepting);
    loop {
        tokio::select! {
            accepted = &mut accepting => {
                return Ok(match accepted {
                    Ok(Ok(())) => {
                        claim.accepted = true;
                        Ok(())
                    }
                    Ok(Err(screen)) => Err(screen),
                    Err(_) => Err(claim_closed()),
                });
            }
            request = reads.recv(rx) => match request {
                None => return Err(None),
                Some(Request::Cancel(r)) => return Err(Some(r)),
                Some(Request::Public(r)) => reads.ask(r),
                Some(Request::Forget(r)) => {
                    let _ = r.send(Err(CustodyError::Busy));
                }
                Some(Request::Start(_, r) | Request::Step(_, r)) => {
                    let _ = r.send(Err(CustodyError::Busy));
                }
            },
        }
    }
}

/// What a claim the holder did not confirm before its deadline ends with.
fn claim_closed() -> Screen {
    Screen::Failed {
        message: "The other device didn't confirm in time. Show a new code to try again.".into(),
    }
}

/// Ends this executor's claim of `offer_id` when the person cancels, so a confirm that lands later
/// does not join this computer: the fallback of [`end_code`] when the code's own end did not
/// cancel the claim seen here. `identity.cancelJoin` `{ offerId }` → `{ cancelled: true }` is new
/// in coasys/ad4m#1635, called by name until the pinned client has it. `None` once the executor
/// confirms the claim ended (or was cancelled already, 409 `cancelled`); else the screen to show
/// instead of a cancel. A claim that already bound (409 `already-joined`) is not undone, so this
/// computer did join. Any other answer, or none by `deadline` (an executor without `cancelJoin`
/// keeps the claim until the offer expires), leaves the claim standing: a confirm may still join
/// this computer, and the screen says so. The join's lookup is cut off at `deadline` too: the
/// custody thread answers nothing else meanwhile.
async fn cancel_join<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    offer_id: &str,
    deadline: tokio::time::Instant,
) -> Option<Screen> {
    let cancelled = tokio::time::timeout_at(
        deadline,
        executor
            .rpc()
            .call("identity.cancelJoin", json!({ "offerId": offer_id })),
    )
    .await;
    match cancelled {
        Ok(Ok(_)) => None,
        Ok(Err(e)) if e.code == 409 && e.message.starts_with("cancelled") => None,
        Ok(Err(e)) if e.code == 409 && e.message.starts_with("already-joined") => {
            log::info!("custody: the claim of offer {offer_id} had already joined; not cancelled");
            Some(already_joined(executor, offer_id, deadline).await)
        }
        Ok(Err(e)) => {
            log::warn!("custody: the claim was not cancelled: {e}");
            Some(cancel_unconfirmed())
        }
        Err(_) => {
            log::warn!("custody: the executor did not answer the cancel of offer {offer_id}");
            Some(cancel_unconfirmed())
        }
    }
}

/// Ends the shown code `device` when the person cancels, so neither a ticket read later nor a claim
/// already made joins this computer. `identity.endPrepared` `{ device }` (new in coasys/ad4m#1635,
/// called by name until the pinned client has it) stops the code's ticket read, waits for a ticket
/// it is taking, and cancels every claim the read made: `{ state: "ended", cancelled: [offerId] }`,
/// or `{ state: "already-joined", offerId, did }` when one had bound. `None` once the code ended
/// (the window closes as any cancel), with `claim`, the one seen here, among the cancelled or then
/// ended by [`cancel_join`]. An already joined claim shows the join ([`already_joined`]). An
/// executor that refuses the call (one without it, or restarted since the code was made) leaves the
/// claim seen here to [`cancel_join`]; with none seen, the code may still link: the cancel says it
/// was not confirmed. All of it is cut off at [`CANCEL_WAIT`].
async fn end_code<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    device: &str,
    claim: Option<&Claim>,
) -> Option<Screen> {
    let deadline = tokio::time::Instant::now() + CANCEL_WAIT;
    let ended = tokio::time::timeout_at(
        deadline,
        executor
            .rpc()
            .call("identity.endPrepared", json!({ "device": device })),
    )
    .await;
    let answer = match ended {
        Ok(Ok(answer)) => answer,
        Ok(Err(e)) => {
            log::warn!("custody: the code was not ended: {e}");
            return match claim {
                Some(claim) => cancel_join(executor, &claim.offer_id, deadline).await,
                None => Some(cancel_unconfirmed()),
            };
        }
        Err(_) => {
            log::warn!("custody: the executor did not answer the end of the code");
            return Some(cancel_unconfirmed());
        }
    };
    match answer["state"].as_str() {
        Some("ended") => {
            let cancelled = |offer_id: &str| {
                answer["cancelled"]
                    .as_array()
                    .is_some_and(|ids| ids.iter().any(|id| id.as_str() == Some(offer_id)))
            };
            match claim {
                Some(claim) if !cancelled(&claim.offer_id) => {
                    cancel_join(executor, &claim.offer_id, deadline).await
                }
                _ => None,
            }
        }
        Some("already-joined") => {
            let offer_id = answer["offerId"]
                .as_str()
                .or(claim.map(|c| c.offer_id.as_str()));
            log::info!("custody: a claim of the code had already joined; not cancelled");
            Some(match offer_id {
                Some(offer_id) => already_joined(executor, offer_id, deadline).await,
                None => Screen::Failed {
                    message: ALREADY_JOINED.into(),
                },
            })
        }
        _ => {
            log::warn!("custody: the end of the code answered {answer}");
            match claim {
                Some(claim) => cancel_join(executor, &claim.offer_id, deadline).await,
                None => Some(cancel_unconfirmed()),
            }
        }
    }
}

/// How long a cancel waits for the executor to end the claim before saying it could not.
const CANCEL_WAIT: Duration = Duration::from_secs(10);

/// Ends the code `device` and `claim` when the window cancels the step, before the cancel is
/// answered, so the window closes only once the executor confirmed it ([`end_code`]). The cancel
/// and a request still waiting on the claim are answered alike: `None`/`NoStep` once it ended, else
/// the screen to show. A claim whose `link-ticket` is still on the way is ended with the code, so
/// a cancel with no claim seen here closes the window too. A cancel that arrives while the executor is
/// asked, or is queued when the answer is known (with a claim or without), is the same cancel and
/// gets the same answer: answered later by the idle service, its `None` would close a window that
/// should show the join or the warning. The main window's state is read beside the cancel
/// ([`StateReads`]), and a read still under way once the cancel is answered stays there for the
/// service: its lookup is several calls to the executor, which would otherwise hold the cancel
/// past [`CANCEL_WAIT`].
async fn cancel_claim<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    device: &str,
    claim: Option<&Claim>,
    cancelled: Cancelled,
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let Cancelled {
        cancel,
        mut waiting,
    } = cancelled;
    let mut cancels: Vec<CancelReply> = cancel.into_iter().collect();
    let mut taken = |request, reads: &mut StateReads<'_>| match request {
        Request::Cancel(r) => cancels.push(r),
        Request::Public(r) => reads.ask(r),
        Request::Forget(r) => {
            let _ = r.send(Err(CustodyError::Busy));
        }
        Request::Start(_, r) | Request::Step(_, r) => {
            let _ = r.send(Err(CustodyError::Busy));
        }
    };
    let ending = end_code(executor, device, claim);
    tokio::pin!(ending);
    let instead = loop {
        tokio::select! {
            instead = &mut ending => break instead,
            Some(request) = reads.recv(rx) => taken(request, reads),
        }
    };
    // Requests queued by the time the cancel is decided are this cancel's too, with or without a
    // claim: a second cancel left to the idle service would close the window over the answer.
    while let Ok(request) = rx.try_recv() {
        taken(request, reads);
    }
    answer(reply, instead.clone().ok_or(CustodyError::NoStep));
    answer(&mut waiting, instead.clone().ok_or(CustodyError::NoStep));
    for cancel in cancels {
        let _ = cancel.send(instead.clone());
    }
}

/// The main window's state requests, read beside whatever the service does: one read of the state
/// at a time answers every request that came before it started, and the next answers those that
/// came while it ran. A wait that selects on [`StateReads::recv`] keeps the read going; the read
/// lives here, not in the wait, so a wait that loses its select drops no request and no read part
/// way. The service owns it across steps ([`serve`]): a read a flow left under way when its step
/// was answered goes on beside the next request ([`idle`]) or the next flow ([`beside`]), so it
/// never holds them, and [`StateReads::finish`] answers whatever is left once the app is gone.
struct StateReads<'a> {
    vault: &'a Arc<DesktopVault>,
    address: &'a ExecutorAddress,
    /// Starts one read of the state.
    read: Box<dyn Fn() -> StateRead<'a> + 'a>,
    /// The read under way and the requests it answers.
    reading: Option<Reading<'a>>,
    /// Requests that came while a read was under way: the next read answers them.
    queued: Vec<PublicReply>,
}

type StateRead<'a> = std::pin::Pin<Box<dyn std::future::Future<Output = CustodyPublic> + 'a>>;

type Reading<'a> = (StateRead<'a>, Vec<PublicReply>);

impl<'a> StateReads<'a> {
    fn new(vault: &'a Arc<DesktopVault>, address: &'a ExecutorAddress) -> Self {
        StateReads {
            vault,
            address,
            read: Box::new(move || Box::pin(public_state(vault, address))),
            reading: None,
            queued: Vec::new(),
        }
    }

    /// [`StateReads::new`] with `read` standing for the executor that answers, which a test has
    /// no socket for.
    #[cfg(test)]
    fn with_read(
        vault: &'a Arc<DesktopVault>,
        address: &'a ExecutorAddress,
        read: impl Fn() -> StateRead<'a> + 'a,
    ) -> Self {
        StateReads {
            read: Box::new(read),
            ..StateReads::new(vault, address)
        }
    }

    /// Takes a state request: read now when no read is under way, else by the next.
    fn ask(&mut self, r: PublicReply) {
        self.queued.push(r);
        self.start();
    }

    fn start(&mut self) {
        if self.reading.is_none() && !self.queued.is_empty() {
            let read = (self.read)();
            self.reading = Some((read, std::mem::take(&mut self.queued)));
        }
    }

    /// Answers the read under way once it ends, and starts the next; never ends with none under
    /// way. Safe to drop part way: the read stays here.
    async fn answer_one(&mut self) {
        let Some((read, _)) = self.reading.as_mut() else {
            return std::future::pending().await;
        };
        let state = read.await;
        if let Some((_, waiting)) = self.reading.take() {
            for r in waiting {
                let _ = r.send(state.clone());
            }
        }
        self.start();
    }

    /// The window's next request, the state read going on beside the wait. A state request is
    /// taken here and never returned. Safe to drop part way, as `rx.recv` is.
    async fn recv(&mut self, rx: &mut Rx) -> Option<Request> {
        loop {
            tokio::select! {
                request = rx.recv() => match request {
                    Some(Request::Public(r)) => self.ask(r),
                    other => return other,
                },
                () = self.answer_one() => {}
            }
        }
    }

    /// Answers every request taken, the read under way finished rather than dropped: once the app
    /// is gone, so no state request is left unanswered.
    async fn finish(&mut self) {
        while self.reading.is_some() {
            self.answer_one().await;
        }
    }
}

/// [`next_input_or_cancel`] with the state read beside the wait ([`StateReads`]).
async fn next_input_beside(
    reads: &mut StateReads<'_>,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Result<StepInput, Option<CancelReply>> {
    loop {
        match reads.recv(rx).await {
            None => return Err(None),
            Some(Request::Step(input, r)) => {
                *reply = Some(r);
                return Ok(input);
            }
            Some(Request::Cancel(r)) => return Err(Some(r)),
            Some(Request::Start(_, r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Public(r)) => reads.ask(r),
            Some(Request::Forget(r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
        }
    }
}

/// [`next_cancel`] with the state read beside the wait ([`StateReads`]): a wait that loses its
/// select drops no state request.
async fn next_cancel_beside(reads: &mut StateReads<'_>, rx: &mut Rx) -> Option<CancelReply> {
    loop {
        match reads.recv(rx).await {
            None => return None,
            Some(Request::Cancel(r)) => return Some(r),
            Some(Request::Public(r)) => reads.ask(r),
            Some(Request::Forget(r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Start(_, r) | Request::Step(_, r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
        }
    }
}

/// A cancel of a claim, for [`cancel_claim`]: the cancel's own reply (`None` once the window
/// closed), and a request it cut short beside the step's own (the wait for the join an accept
/// arrived beside), answered the same.
#[derive(Default)]
struct Cancelled {
    cancel: Option<CancelReply>,
    waiting: Reply,
}

/// What a cancel that came too late shows: `Joined`, from the claim's `identity.joinStatus`, or in
/// words when that does not name the key this computer joined as, or does not answer by `deadline`.
async fn already_joined<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    offer_id: &str,
    deadline: tokio::time::Instant,
) -> Screen {
    let status = tokio::time::timeout_at(
        deadline,
        executor
            .rpc()
            .call("identity.joinStatus", json!({ "offerId": offer_id })),
    )
    .await;
    match &status {
        Ok(Ok(join)) => {
            if let (Some("spent"), Some(did), Some(key_id)) = (
                join["state"].as_str(),
                join["did"].as_str(),
                join["keyId"].as_str(),
            ) {
                return Screen::Joined {
                    did: did.to_string(),
                    key_id: key_id.to_string(),
                };
            }
        }
        Ok(Err(_)) => {}
        Err(_) => log::warn!("custody: the executor did not say how offer {offer_id} joined"),
    }
    Screen::Failed {
        message: ALREADY_JOINED.into(),
    }
}

/// A cancel that reached the executor after this computer joined, when the join's key is unknown.
const ALREADY_JOINED: &str =
    "This computer was already linked when you cancelled, so it stays linked.";

/// A cancel the executor did not confirm: the claim may stand, and a confirm still join.
fn cancel_unconfirmed() -> Screen {
    Screen::Failed {
        message: CANCEL_UNCONFIRMED.into(),
    }
}

const CANCEL_UNCONFIRMED: &str =
    "The cancel wasn't confirmed. This computer is still linked if your other device \
     confirms.";

/// The claim was cancelled on this computer (`identity.acceptJoin` 409 `cancelled`, or a
/// `cancelled` `identity.joinStatus`).
fn cancelled_here() -> Screen {
    Screen::Failed {
        message: "This link was cancelled. Show a new code to try again.".into(),
    }
}

// ─── the master key on a linked device ──────────────────────────────────────────

/// A passphrase for a new sealed item, asked until it passes [`seal::check_new`]; `None` when
/// the window cancels.
async fn new_passphrase(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Option<Secret<String>> {
    answer(reply, Ok(Screen::SetPassphrase { error: None }));
    loop {
        let input = next_input(vault, address, rx, reply).await?;
        match input {
            StepInput::Passphrase {
                passphrase: p,
                confirm,
            } => {
                let p = p.into_secret();
                let confirm = confirm
                    .as_ref()
                    .map(TypedSecret::expose)
                    .unwrap_or_default();
                match seal::check_new(p.expose(), confirm) {
                    Ok(()) => return Some(p),
                    Err(problem) => answer(
                        reply,
                        Ok(Screen::SetPassphrase {
                            error: passphrase_error(problem),
                        }),
                    ),
                }
            }
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

/// Writes the holder mark owed since this computer kept a master key: the vault notes the debt
/// before each store or promote, so a stop before the record says it loses nothing. Written from
/// what the vault keeps now, with no master key sent again, and cleared only once the write lands
/// and, for a kept key, the vault keeps the proof of it ([`DesktopVault::holder_fact`]).
///
/// This computer's device key signs the mark, so a sealed key stays shut. The master key itself is
/// wanted for two things ([`complete_pending_mark`]): a record whose recovery key waits for its
/// attestation, and a kept key with no proven holder fact. Both are tried only where `unlocking`
/// can open the kept key: the operating system unlocks it, or a step that took the passphrase
/// runs. Otherwise the mark stays owed.
///
/// A kept key with no proof is proved before anything is written: [`hold_mark`] meets and clears
/// the custody receipt, and without it no later write says that this computer holds the key.
async fn write_owed_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    unlocking: &Unlocking<'_>,
    did: &str,
) {
    let Some(scid) = ad4m_identity_core::scid_of(did) else {
        return;
    };
    let read = {
        let (vault, scid) = (Arc::clone(vault), scid.to_string());
        keychain_call(move || -> Result<_, VaultError> {
            if !vault.mark_owed(&scid)? {
                return Ok(None);
            }
            // The epoch first: a change of the kept key after it leaves the mark owed.
            let epoch = vault.custody_epoch(&scid)?;
            let kept = vault.master_index(&scid)?;
            // Held with no index: nothing true can be written of it.
            if kept.is_none() && vault.holds(&scid)? {
                return Ok(None);
            }
            let sealed = kept.is_some() && vault.needs_passphrase_for(&scid)?;
            let unproven = kept.is_some() && vault.holder_fact(&scid)?.is_none();
            Ok(Some((epoch, kept.is_some(), sealed, unproven)))
        })
        .await
    };
    let (epoch, kept, opens, unproven) = match read {
        Ok(Some((epoch, kept, sealed, unproven))) => (
            epoch,
            kept,
            kept && (!sealed || unlocking.has_passphrase()),
            unproven,
        ),
        Ok(None) => return,
        Err(e) => return log::warn!("custody: the owed holder mark cannot be read now: {e}"),
    };
    if unproven && !opens {
        return;
    }
    let written = if unproven {
        match complete_pending_mark(executor, unlocking, did, &CLOCK, &RANDOM).await {
            Ok(_) => record_listed_proof(executor, vault, unlocking, did, scid).await,
            Err(e) => Err(e),
        }
    } else {
        let reader = record::Reader::Executor;
        match hold_mark(executor, unlocking, did, &reader, &RANDOM).await {
            Err(ClientError::RecoveryNeedsReattest) if opens => {
                complete_pending_mark(executor, unlocking, did, &CLOCK, &RANDOM).await
            }
            written => written,
        }
        .map(|_| ())
    };
    if let Err(e) = written {
        return log::warn!("custody: the record does not mark this computer yet: {e}");
    }
    let (vault, scid) = (Arc::clone(vault), scid.to_string());
    let cleared = keychain_call(move || -> Result<(), VaultError> {
        if kept && vault.holder_fact(&scid)?.is_none() {
            return Ok(());
        }
        vault.mark_landed(&scid, epoch)
    })
    .await;
    if let Err(e) = cleared {
        log::warn!("custody: the written holder mark could not be cleared: {e}");
    }
}

/// Puts the proof the vault keeps beside an entry that already lists this computer as holding that
/// master in this vault. A rename lists it so with no proof ([`list_own`]), and with no custody
/// receipt left [`complete_pending_mark`] proves the fact but leaves the holding as it is listed.
/// An entry that does not list the holding is left alone: only a receipt says it anew.
async fn record_listed_proof<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    unlocking: &Unlocking<'_>,
    did: &str,
    scid: &str,
) -> Result<(), ClientError> {
    let Some(proven) = vault.holder_fact(scid)? else {
        return Ok(());
    };
    let Some(opened) = record::read(executor, unlocking, did).await? else {
        return Ok(());
    };
    let here = vault.vault_id(scid)?;
    let unwritten = opened
        .record
        .devices
        .get(&proven.key_id)
        .is_some_and(|own| {
            own.holds_master == Holds::Yes
                && own.vault == Some(here)
                && own.master_index == proven.master_index
                && own.holder_fact.as_ref().and_then(|fact| fact.master_index)
                    != proven.master_index
        });
    if unwritten {
        let change = Change::HolderFact {
            kept: proven.master_index,
        };
        record::write(executor, unlocking, did, &[change], &RANDOM).await?;
    }
    Ok(())
}

/// Takes the master key waiting in this computer's inbox into the vault, where this computer
/// keeps a new item: behind the OS unlock (which then asks as the OS does), or sealed under a
/// passphrase set here. Only this step takes it: a state read leaves it waiting.
async fn run_take_master(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    take_master_on(&executor, vault, address, rx, reply).await
}

const NO_MASTER_WAITING: &str = "No master key was sent to this computer. Ask for it, then \
     send it from a device that has it.";

/// Said when the key is kept here and the record write that says so failed: the message then stays
/// in the inbox, and taking it again writes the record.
const TAKEN_NOT_LISTED: &str = "Your device list doesn't show this yet. Accept the master key \
     again later to update it.";

/// Said when a make kept the master key here and the record write that lists this computer
/// failed: the mark is owed ([`CustodyPublic::record_owed`]), and the Devices page offers it.
const MAKE_NOT_LISTED: &str = "Your device list wasn't saved. Open Settings > Devices and choose \
     Finish setting up this computer.";

/// Said when a host was added and the record write that lists it failed: the key log has the host,
/// so the add stands and the host serves the person; only the device list lacks its entry.
const HOST_NOT_LISTED: &str = "The host was added, but your device list wasn't updated with it. \
     Check Settings > Devices.";

/// The note for a host's add whose record write `record` failed; `None` when it was written. The
/// add stands either way.
fn host_listed_note(record: &Result<u64, ClientError>) -> Option<String> {
    record.as_ref().err().map(|e| {
        log::warn!("custody: the host was not listed in the record: {e}");
        HOST_NOT_LISTED.to_string()
    })
}

/// Logs what a take left to do: the vault keeps the key either way, and the message stays in the
/// inbox until the record says this computer keeps it ([`Taken::record`]) and the acknowledgement
/// arrives ([`Taken::ack`]), so a later take finishes it.
fn log_unfinished_take(taken: &Taken) {
    if let Err(e) = &taken.record {
        log::warn!("custody: the record does not mark this computer yet: {e}");
    }
    if let Some(Err(e)) = &taken.ack {
        log::warn!("custody: the taken master key's message was not acknowledged: {e}");
    }
}

/// [`run_take_master`] once the executor answers.
async fn take_master_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let status = match executor.status().await {
        Ok(status) => status,
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    };
    // Taking writes the record and acknowledges the message; a mark repair writes the record.
    if let Some(message) = store_block(&status) {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: message.into(),
            }),
        );
    }
    let Some(did) = status.did.clone() else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "This computer isn't linked yet.".into(),
            }),
        );
    };
    if master_waits(executor).await != Some(true) {
        // A key sealed to an enc key this computer no longer keeps never shows as waiting, and no
        // mark repair helps a computer that cannot open its record.
        if enc_lost_now(executor).await {
            return answer(
                reply,
                Ok(Screen::Failed {
                    message: ENC_MISMATCH.into(),
                }),
            );
        }
        return repair_mark_on(executor, vault, &status, &did, address, rx, reply).await;
    }
    let Some(scid) = ad4m_identity_core::scid_of(&did) else {
        return answer(reply, Ok(failed(&ClientError::Vault(VaultError::NotFound))));
    };
    // A key already kept here is replaced where it rests, and opened with its passphrase; a new
    // one goes where a new item goes.
    let sealed = match held_sealed(vault, scid) {
        Ok(Some(sealed)) => sealed,
        Ok(None) => false,
        Err(e) => return answer(reply, Ok(failed(&ClientError::Vault(e)))),
    };
    let held = matches!(vault.holds(scid), Ok(true));
    let mut unlocking = vault.unlocking(None);
    if !held && vault.needs_passphrase() {
        let Some(p) = new_passphrase(vault, address, rx, reply).await else {
            return;
        };
        unlocking = vault.unlocking(Some(p));
    } else if sealed {
        answer(reply, Ok(Screen::EnterPassphrase { error: None }));
    }
    loop {
        if sealed {
            let Some(input) = next_input(vault, address, rx, reply).await else {
                return;
            };
            let StepInput::Passphrase { passphrase: p, .. } = input else {
                answer(reply, Err(CustodyError::WrongInput));
                continue;
            };
            unlocking = vault.unlocking(Some(p.into_secret()));
        }
        let taken = match take_master(executor, &unlocking, &RANDOM).await {
            // A take whose mark waits on the record's recovery key is finished with the master
            // just taken (one more unlock, for [`MasterUse::Record`]).
            Ok(Some(mut taken)) => {
                complete_taken(executor, &unlocking, &mut taken, &CLOCK, &RANDOM).await;
                Ok(Some(taken))
            }
            other => other,
        };
        let screen = match taken {
            Ok(Some(taken)) => {
                log_unfinished_take(&taken);
                Screen::MasterTaken {
                    note: taken.record.is_err().then(|| TAKEN_NOT_LISTED.to_string()),
                    did: taken.did,
                }
            }
            Ok(None) => Screen::Failed {
                message: NO_MASTER_WAITING.into(),
            },
            Err(ClientError::Vault(VaultError::Cancelled)) if sealed => {
                answer(reply, Ok(wrong_passphrase()));
                continue;
            }
            Err(e) => failed(&e),
        };
        return answer(reply, Ok(screen));
    }
}

/// Whether this computer owes the record its mark for the master key it keeps: its custody note
/// (`own_key`'s) is a receipt for the index the vault keeps ([`CustodyNote::landed`]), so a take
/// or promote here kept the key and its record write was cancelled or failed. No unlock, and no
/// prompt: the state read asks this ([`DesktopVault::unprompted`]).
fn receipt_owed(vault: &DesktopVault, scid: &str, own_key: Option<&str>) -> bool {
    let Some(key_id) = own_key else {
        return false;
    };
    let unprompted = vault.unprompted();
    match unprompted.custody_note(scid, key_id) {
        Ok(Some(note)) => note.landed(&unprompted, scid).unwrap_or_else(|e| {
            log::warn!("custody: cannot tell whether the custody note has landed: {e}");
            false
        }),
        Ok(None) => false,
        Err(e) => {
            log::warn!("custody: the custody note cannot be read: {e}");
            false
        }
    }
}

/// [`receipt_owed`], asked off the custody task: it waits for the custody folder's lock.
async fn receipt_owed_off(vault: &Arc<DesktopVault>, scid: &str, own_key: Option<&str>) -> bool {
    let (vault, scid) = (Arc::clone(vault), scid.to_string());
    let own_key = own_key.map(str::to_string);
    keychain_call(move || receipt_owed(&vault, &scid, own_key.as_deref())).await
}

/// "Take the master key" with no master key waiting: the mark this computer still owes the
/// record for the key it keeps ([`receipt_owed`]) is made now ([`refresh_master`]), the click
/// being the consent its unlock needs. A sealed item asks for its passphrase first, which the
/// refresh that runs as the app starts ([`refresh_stale`]) cannot. Nothing owed:
/// [`NO_MASTER_WAITING`].
#[allow(clippy::too_many_arguments)]
async fn repair_mark_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    status: &IdentityStatus,
    did: &str,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let owed = ad4m_identity_core::scid_of(did)
        .filter(|scid| receipt_owed(vault, scid, status.key_id.as_deref()));
    let Some(scid) = owed else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: NO_MASTER_WAITING.into(),
            }),
        );
    };
    let sealed = match held_sealed(vault, scid) {
        Ok(sealed) => sealed == Some(true),
        Err(e) => return answer(reply, Ok(failed(&ClientError::Vault(e)))),
    };
    if sealed {
        answer(reply, Ok(Screen::EnterPassphrase { error: None }));
    }
    let mut unlocking = vault.unlocking(None);
    loop {
        if sealed {
            let Some(input) = next_input(vault, address, rx, reply).await else {
                return;
            };
            let StepInput::Passphrase { passphrase: p, .. } = input else {
                answer(reply, Err(CustodyError::WrongInput));
                continue;
            };
            unlocking = vault.unlocking(Some(p.into_secret()));
        }
        let screen = match refresh_master(executor, &unlocking, did, &CLOCK, &RANDOM).await {
            // The mark is signed by the master, opened for it: a wrong passphrase leaves the
            // mark owed, and is asked again.
            Ok(
                Refreshed::Repaired {
                    record: Err(ClientError::Vault(VaultError::Cancelled)),
                    ..
                }
                | Refreshed::Promoted {
                    record: Err(ClientError::Vault(VaultError::Cancelled)),
                    ..
                },
            )
            | Err(ClientError::Vault(VaultError::Cancelled))
                if sealed =>
            {
                answer(reply, Ok(wrong_passphrase()));
                continue;
            }
            Ok(Refreshed::Repaired { record, .. } | Refreshed::Promoted { record, .. }) => {
                Screen::MasterTaken {
                    did: did.to_string(),
                    note: record.err().map(not_listed_yet),
                }
            }
            // A key sent again met the owed mark: said as any take is.
            Ok(Refreshed::Taken(taken)) => {
                log_unfinished_take(&taken);
                Screen::MasterTaken {
                    note: taken.record.is_err().then(|| TAKEN_NOT_LISTED.to_string()),
                    did: taken.did,
                }
            }
            Ok(Refreshed::Asked(id)) => Screen::Asked {
                key_id: status.key_id.clone().unwrap_or_default(),
                fingerprint: crate::keylog::fingerprint(&status.device_key),
                code: ad4m_identity_core::link::match_code(scid, &id, &status.device_key, None),
            },
            Ok(Refreshed::Ended) => Screen::Failed {
                message: "This identity has ended. The master key kept here was removed.".into(),
            },
            Ok(Refreshed::Current | Refreshed::Unknown) => Screen::Failed {
                message: NO_MASTER_WAITING.into(),
            },
            Err(e) => failed(&e),
        };
        return answer(reply, Ok(screen));
    }
}

/// The note of a key kept here whose record write failed: the record is marked later.
fn not_listed_yet(e: ClientError) -> String {
    log::warn!("custody: the record does not mark this computer yet: {e}");
    "Your device list shows this after its next change.".to_string()
}

/// What a step says when the master key it was asked to send again did not go.
const STILL_UNSENT: &str = "The master key still couldn't be sent. Try again later.";

/// What a step says with an empty retry list.
const NOTHING_TO_SEND: &str = "No master key is waiting to be sent.";

async fn run_retry_send(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    retry_send_on(&executor, vault, address, rx, reply).await
}

/// [`run_retry_send`] once the executor answers: unlocks the master key (asking for its passphrase
/// where it is sealed) and pushes what the retry list keeps.
async fn retry_send_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let refuse = |message: &str| Screen::Failed {
        message: message.into(),
    };
    let (did, _) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let Some(scid) = ad4m_identity_core::scid_of(&did).filter(|scid| waiting_pushes(vault, scid))
    else {
        return answer(reply, Ok(refuse(NOTHING_TO_SEND)));
    };
    let sealed = match held_sealed(vault, scid) {
        Ok(Some(sealed)) => sealed,
        Ok(None) => return answer(reply, Ok(failed(&ClientError::Vault(VaultError::NotFound)))),
        Err(e) => return answer(reply, Ok(failed(&ClientError::Vault(e)))),
    };
    if sealed {
        answer(reply, Ok(Screen::EnterPassphrase { error: None }));
    }
    loop {
        let mut passphrase = None;
        if sealed {
            let Some(input) = next_input(vault, address, rx, reply).await else {
                return;
            };
            let StepInput::Passphrase { passphrase: p, .. } = input else {
                answer(reply, Err(CustodyError::WrongInput));
                continue;
            };
            passphrase = Some(p.into_secret());
        }
        let unlocking = vault.unlocking(passphrase);
        let screen = match retry_pushes(executor, &unlocking, &did, &CLOCK, &RANDOM).await {
            Ok(retried) => {
                if let Some(Err(e)) = &retried.record {
                    log::warn!("custody: the record was not marked after the pushes: {e}");
                }
                let mut screen = Screen::MasterSent;
                for (key_id, pushed) in &retried.pushes {
                    if let Err(e) = pushed {
                        log::warn!("custody: the master key did not reach {key_id}: {e}");
                        screen = refuse(STILL_UNSENT);
                    }
                }
                screen
            }
            Err(ClientError::Vault(VaultError::Cancelled)) if sealed => {
                answer(reply, Ok(wrong_passphrase()));
                continue;
            }
            Err(e) => failed(&e),
        };
        return answer(reply, Ok(screen));
    }
}

/// A linked app without the master key asks the identity's other devices for it: a
/// `send-master` request in the identity's box, which a holder answers.
async fn run_ask_master(vault: &Arc<DesktopVault>, address: &ExecutorAddress, reply: &mut Reply) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    answer(reply, Ok(ask_master_on(&executor, vault).await));
}

/// [`run_ask_master`] once the executor answers.
async fn ask_master_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
) -> Screen {
    let status = match executor.status().await {
        Ok(status) => status,
        Err(e) => return failed(&ClientError::from(e)),
    };
    if let Some(message) = store_block(&status) {
        return Screen::Failed {
            message: message.into(),
        };
    }
    let (Some(did), Some(key_id)) = (status.did, status.key_id) else {
        return Screen::Failed {
            message: "This computer isn't linked yet.".into(),
        };
    };
    let Some(scid) = ad4m_identity_core::scid_of(&did) else {
        return Screen::Failed {
            message: "This computer isn't linked yet.".into(),
        };
    };
    if matches!(vault.holds(scid), Ok(true)) {
        return Screen::Failed {
            message: "This computer already has the master key.".into(),
        };
    }
    // The holder would seal it to the enc key the log lists, which this computer cannot open.
    if enc_lost_now(executor).await {
        return Screen::Failed {
            message: ENC_MISMATCH.into(),
        };
    }
    match executor
        .post_request(&DeviceRequestBody::SendMaster {}, None)
        .await
    {
        Ok(id) => Screen::Asked {
            key_id,
            fingerprint: crate::keylog::fingerprint(&status.device_key),
            // A request answers no device string, so the code covers no `r`.
            code: ad4m_identity_core::link::match_code(scid, &id, &status.device_key, None),
        },
        Err(e) => failed(&ClientError::from(e)),
    }
}

// ─── a request in the box (the holder's answer) ───────────────────────────────────

/// Shows a waiting request, by the names the record gives its devices, and does what it asks
/// when the person says yes. Saying no is closing the window: the request waits until it
/// expires, for another holder to answer.
async fn run_answer(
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
    answer_on(&executor, vault, address, rx, reply, id).await
}

/// A `confirm-revoke` request that names this computer's own key: refused, never answered.
const OWN_KEY_IN_REQUEST: &str = "This request asks to lock out this computer, which this \
     computer can't do. Nothing was locked out. If you didn't expect this request, a device that \
     made it may be in the wrong hands.";

/// [`run_answer`] once the executor answers.
async fn answer_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    id: String,
) {
    if let Err(refused) = trusted_store(executor).await {
        return answer(reply, Ok(refused));
    }
    let (did, own_key) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let request = match executor.requests(0).await {
        Ok(requests) => requests.into_iter().find(|r| r.id == id),
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    };
    let Some(request) = request else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "This request is no longer open.".into(),
            }),
        );
    };
    let needs = match passphrase_for(vault, &did) {
        Ok(needs) => needs,
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    let names = match record::read(executor, &vault.unlocking(None), &did).await {
        Ok(Some(opened)) => opened.record.devices,
        _ => Default::default(),
    };
    let name_of = |key_id: &str| {
        names
            .get(key_id)
            .map(|entry| entry.name.clone())
            .unwrap_or_else(|| format!("Device {key_id}"))
    };
    // Who asks and, for a revoke, which keys go, from the log: signing keys and whether each
    // claim said it may keep the master key. The record's names and kinds, and what it says
    // about the master key, are any linked device's to write.
    let events = match executor.events(&did).await {
        Ok(events) => events,
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    };
    let (kind, targets) = match &request.body {
        DeviceRequestBody::SendMaster {} => ("send-master", Vec::new()),
        DeviceRequestBody::ConfirmRevoke { key_ids, .. } => {
            // As a revoke started here refuses this computer's own key ([`open_key_change`]), so
            // does an answer: ad4m's `answer` does not, and any linked device may post the request.
            if key_ids
                .iter()
                .any(|key_id| Some(key_id) == own_key.as_ref())
            {
                return answer(
                    reply,
                    Ok(Screen::Failed {
                        message: OWN_KEY_IN_REQUEST.into(),
                    }),
                );
            }
            let mut targets = Vec::with_capacity(key_ids.len());
            for key_id in key_ids {
                let Some(logged) = crate::keylog::device(&events, key_id) else {
                    return answer(
                        reply,
                        Ok(Screen::Failed {
                            message: format!(
                                "This request asks to lock out {key_id}, which isn't one of your devices."
                            ),
                        }),
                    );
                };
                targets.push(RevokeTarget {
                    key_id: key_id.clone(),
                    fingerprint: crate::keylog::fingerprint(&logged.sign),
                    record_name: names.get(key_id.as_str()).map(|entry| entry.name.clone()),
                    may_hold_master: logged.may_keep_master,
                });
            }
            ("confirm-revoke", targets)
        }
    };
    let logged = crate::keylog::device(&events, &request.by);
    let (Some(logged), Some(scid)) = (logged, ad4m_identity_core::scid_of(&did)) else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "The device asking isn't one of your devices.".into(),
            }),
        );
    };
    let fingerprint = crate::keylog::fingerprint(&logged.sign);
    if kind == "send-master" && !logged.may_keep_master {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: format!(
                    "Device {} (key {fingerprint}) was linked as a device that can't have the \
                     master key. Nothing was sent.",
                    request.by
                ),
            }),
        );
    }
    let code = ad4m_identity_core::link::match_code(scid, &request.id, &logged.sign, None);
    let device = name_of(&request.by);
    let card = |error: Option<String>| Screen::Request {
        id: id.clone(),
        kind,
        key_id: request.by.clone(),
        fingerprint: fingerprint.clone(),
        code: code.clone(),
        device: device.clone(),
        targets: targets.clone(),
        passphrase: needs,
        error,
    };
    answer(reply, Ok(card(None)));
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Answer { passphrase } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let unlocking = vault.unlocking(passphrase.map(TypedSecret::into_secret));
        let answered_screen = |answered: Answered, stopped: bool| {
            let targets = revoke_targets(&request);
            request_answered(kind, device.clone(), answered, targets, stopped)
        };
        match requests::answer(executor, &unlocking, &did, &request, &CLOCK, &RANDOM).await {
            Ok(answered) => {
                let stopped = rotation_stopped(executor, &answered).await;
                let (screen, standing) = answered_screen(answered, stopped);
                return after_rotation(
                    executor, vault, address, rx, reply, &unlocking, &did, screen, standing,
                )
                .await;
            }
            // The request also asks to rotate the master key: the words sign that rotation.
            // The passphrase seals the new key where the old one rests, so it is checked first.
            Err(ClientError::NeedsWords) if needs && !opens(&unlocking, &did) => answer(
                reply,
                Ok(card(Some(
                    "That passphrase doesn't open your master key.".into(),
                ))),
            ),
            Err(ClientError::NeedsWords) => {
                // Read before the rotation, which rewrites the record without the devices it
                // unlinks: a retry screen names them from here.
                let names = record_names(executor, vault, &did).await;
                let mut error = None;
                let (screen, standing) = loop {
                    // The typed words and the parsed ones end with this block, before the wait
                    // for a retry: a pending revoke may wait long, and holds neither.
                    let answered = {
                        let Some((_typed, words)) =
                            ask_words(vault, address, rx, reply, "answer", error.take()).await
                        else {
                            return;
                        };
                        requests::answer_with_words(
                            executor, &unlocking, &did, &request,
                            // The request screens ask for no "Missing since" time.
                            None, &words, &CLOCK, &RANDOM,
                        )
                        .await
                    };
                    match answered {
                        Ok(answered) => {
                            let stopped = rotation_stopped(executor, &answered).await;
                            break answered_screen(answered, stopped);
                        }
                        Err(ClientError::NotTheseWords(_)) => {
                            error = Some((NOT_THESE_WORDS.into(), None))
                        }
                        // The master key is rotated; the revoke is not published yet.
                        Err(ClientError::RotatedNotRevoked { pending, cause }) => {
                            let resumed = resume_revoke(
                                executor,
                                vault,
                                address,
                                rx,
                                reply,
                                &unlocking,
                                &did,
                                Some(&request),
                                &names,
                                pending,
                                cause,
                                "answer",
                            )
                            .await;
                            break match resumed {
                                None => return,
                                Some(Ok((revoked, pending, left))) => {
                                    let note = joined(
                                        handed_over(&[], &revoked.record, false),
                                        left.clone(),
                                    );
                                    match kept_after_retry(&unlocking, &did, &pending, note.clone())
                                    {
                                        Ok(_) => (
                                            Screen::RequestAnswered {
                                                kind,
                                                device: device.clone(),
                                                note,
                                            },
                                            None,
                                        ),
                                        Err(not_kept) => (*not_kept, left),
                                    }
                                }
                                Some(Err(e)) => (failed_after_rotation(&e), None),
                            };
                        }
                        Err(e) => break (failed(&e), None),
                    }
                };
                return after_rotation(
                    executor, vault, address, rx, reply, &unlocking, &did, screen, standing,
                )
                .await;
            }
            Err(ClientError::Vault(VaultError::Cancelled)) if needs => answer(
                reply,
                Ok(card(Some(
                    "That passphrase doesn't open your master key.".into(),
                ))),
            ),
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    }
}

/// What an answer says when the request could not be removed from the box.
const NOT_REMOVED: &str = "The request wasn't removed and may still show in Requests.";

/// [`NOT_REMOVED`] when the answered request could not be `deleted`: the answer stands either way.
fn not_removed(deleted: Result<(), ClientError>) -> Option<String> {
    deleted.err().map(|e| {
        log::warn!("custody: the answered request was not removed: {e}");
        NOT_REMOVED.to_string()
    })
}

/// The screen of an answered request. The master key was sent, or the keys revoked, whatever
/// its note says did not follow: the record's change, or the request's removal. `targets` are the
/// keys the request asked to revoke. Beside a [`Screen::MasterNotKept`], what its note says of
/// the request itself: that stands through a "Try again", which hands over anew
/// ([`after_rotation`]).
fn request_answered(
    kind: &'static str,
    device: String,
    answered: Answered,
    targets: Vec<String>,
    stopped: bool,
) -> (Screen, Option<String>) {
    let note = match answered {
        Answered::MasterSent { sent, deleted } => {
            joined(handed_over(&[], &sent.record, false), not_removed(deleted))
        }
        Answered::Revoked { revoked, deleted } => joined(
            handed_over(&[], &revoked.record, false),
            not_removed(deleted),
        ),
        Answered::Rotated { rotated, deleted } => {
            // The rotation is published: a request left in the box is a note.
            let left = not_removed(deleted);
            if rotated.kept.is_err() {
                let answered = format!("The request from {device} was answered.");
                let standing = joined(Some(answered), left);
                let screen = rotation_done(rotated, targets, standing.clone(), stopped);
                return (screen, standing);
            }
            joined(handed_over(&rotated.pushes, &rotated.record, stopped), left)
        }
    };
    let screen = Screen::RequestAnswered { kind, device, note };
    (screen, None)
}

// ─── rename a device ────────────────────────────────────────────────────────────────

/// Names the device `key_id` in the identity's private record. Any linked device may: the record
/// is written with this executor's device key, and no master key is unlocked.
async fn run_rename(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    rename_on(&executor, vault, address, rx, reply, key_id).await
}

/// [`run_rename`] once the executor answers.
async fn rename_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let (did, own_key) = match holder_of(executor, vault).await {
        Ok(holder) => holder,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    // A device without the master key names only itself: the record is written with any
    // linked device's key, so naming another device is the master key holder's to do.
    let holds =
        ad4m_identity_core::scid_of(&did).is_some_and(|scid| matches!(vault.holds(scid), Ok(true)));
    if !holds && own_key.as_deref() != Some(key_id.as_str()) {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "Only a device with the master key can rename other devices.".into(),
            }),
        );
    }
    let listed = match record::read(executor, &vault.unlocking(None), &did).await {
        Ok(opened) => opened.and_then(|o| o.record.devices.get(&key_id).cloned()),
        Err(e) => return answer(reply, Ok(failed(&e))),
    };
    answer(
        reply,
        Ok(Screen::Rename {
            key_id: key_id.clone(),
            name: listed.as_ref().map(|e| e.name.clone()).unwrap_or_default(),
            error: None,
        }),
    );
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Name { name } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let Some(name) = given_name(Some(name)) else {
            answer(
                reply,
                Ok(Screen::Rename {
                    key_id: key_id.clone(),
                    name: String::new(),
                    error: Some("Enter a name.".into()),
                }),
            );
            continue;
        };
        // A device the record does not list yet (this computer, which made the identity before
        // any record existed) is listed with the name; a rename alone would change nothing.
        let changes = if listed.is_some() {
            vec![Change::Rename {
                key_id: key_id.clone(),
                name: name.clone(),
            }]
        } else if own_key.as_deref() == Some(key_id.as_str()) {
            let holds = ad4m_identity_core::scid_of(&did)
                .is_some_and(|scid| matches!(vault.holds(scid), Ok(true)));
            list_own(
                key_id.clone(),
                Some(name.clone()),
                holds,
                kept_index(vault, &did),
            )
        } else {
            vec![Change::Device {
                key_id: key_id.clone(),
                entry: DeviceEntry {
                    name: name.clone(),
                    kind: DeviceKind::Server,
                    place: None,
                    address: None,
                    runs_executor: true,
                    holds_master: Holds::No,
                    master_index: None,
                    vault: None,
                    operator: None,
                    holder_fact: None,
                },
            }]
        };
        let screen =
            match record::write(executor, &vault.unlocking(None), &did, &changes, &RANDOM).await {
                Ok(_) => {
                    if own_key.as_deref() == Some(key_id.as_str()) {
                        owe_unproven(vault, &did).await;
                    }
                    Screen::Renamed {
                        key_id: key_id.clone(),
                        name,
                    }
                }
                Err(e) => failed(&e),
            };
        return answer(reply, Ok(screen));
    }
}

/// Resolves when the window cancels; answers `Public` in passing and refuses anything else.
async fn wait_cancel(vault: &Arc<DesktopVault>, address: &ExecutorAddress, rx: &mut Rx) {
    if let Some(cancel) = next_cancel(vault, address, rx).await {
        let _ = cancel.send(None);
    }
}

/// [`wait_cancel`], for a flow that must end something before the cancel is answered: the
/// cancel's reply, `None` when the window went away.
async fn next_cancel(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
) -> Option<CancelReply> {
    loop {
        match rx.recv().await {
            None => return None,
            Some(Request::Cancel(r)) => return Some(r),
            Some(Request::Forget(r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Public(r)) => {
                let _ = r.send(public_state(vault, address).await);
            }
            Some(Request::Start(_, r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
            Some(Request::Step(_, r)) => {
                let _ = r.send(Err(CustodyError::Busy));
            }
        }
    }
}

fn offer_expiry(clock: &dyn Clock) -> u64 {
    clock.now() + ad4m_identity_core::link::OFFER_TTL_S
}

/// The offer link as a QR code, SVG, drawn in the theme's colours by the window's CSS.
pub fn qr_svg(link: &str) -> String {
    match qrcode::QrCode::new(link.as_bytes()) {
        Ok(code) => code
            .render::<qrcode::render::svg::Color<'_>>()
            .min_dimensions(200, 200)
            .quiet_zone(true)
            .build(),
        Err(_) => String::new(),
    }
}

// ─── unlink and revoke ──────────────────────────────────────────────────────────

/// What the store said about a revoke's `since`, as a sentence for the confirm screen; `None` when
/// the error is not about `since`.
fn since_refusal(e: &ClientError) -> Option<String> {
    let ClientError::Rpc(rpc) = e else {
        return None;
    };
    since_sentence(&rpc.message)
}

/// [`since_refusal`] for a store's message as text, the cause a [`ClientError::RotatedNotRevoked`]
/// carries.
fn since_sentence(message: &str) -> Option<String> {
    if !message.contains("since") {
        return None;
    }
    Some(if message.contains("later than") {
        "That time is in the future. Pick a time that has passed.".into()
    } else if message.contains("before the store appended") {
        "That is before this device was added. Pick a later time.".into()
    } else {
        log::warn!("custody: the store refused the revoke's time: {message}");
        "That time wasn't accepted. Pick a time after the device was linked.".into()
    })
}

/// What a key change opens with, shared by unlink and revoke: the store is trusted, a pending
/// identity is finished, the identity exists, the key is not this computer's own, and whether the
/// passphrase is needed. `Err` is the screen that ends the step.
async fn open_key_change<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    key_id: &str,
    own_key_refused: &str,
) -> Result<(String, bool), Screen> {
    trusted_store(executor).await?;
    finish_pending_quietly(executor, vault).await;
    let status = executor
        .status()
        .await
        .map_err(|e| failed(&ClientError::from(e)))?;
    let Some(did) = status.did else {
        return Err(Screen::Failed {
            message: "Make your identity first.".into(),
        });
    };
    if status.key_id.as_deref() == Some(key_id) {
        return Err(Screen::Failed {
            message: own_key_refused.into(),
        });
    }
    let needs = passphrase_for(vault, &did).map_err(|e| failed(&e))?;
    Ok((did, needs))
}

async fn run_unlink(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    unlink_on(&executor, vault, address, rx, reply, key_id).await
}

/// [`run_unlink`] once the executor answers.
async fn unlink_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let (did, needs) = match open_key_change(
        executor,
        vault,
        &key_id,
        "This computer can't remove itself. Remove it from another device.",
    )
    .await
    {
        Ok(opened) => opened,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    answer(
        reply,
        Ok(Screen::UnlinkConfirm {
            key_id: key_id.clone(),
            passphrase: needs,
            error: None,
        }),
    );
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Unlink { passphrase } = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let unlocking = vault.unlocking(passphrase.map(TypedSecret::into_secret));
        match unlink_key(executor, &unlocking, &did, &key_id, &CLOCK, &RANDOM).await {
            Ok(unlinked) => {
                if let Err(e) = &unlinked.record {
                    log::warn!("custody: the record still lists the unlinked device: {e}");
                }
                // Nothing sends a waiting master key without the person, and a state read cannot
                // unlock a sealed key; this unlock does the pushes and an owed holder mark.
                finish_owed(executor, vault, &unlocking, &did).await;
                return answer(
                    reply,
                    Ok(Screen::Unlinked {
                        key_id,
                        seq: unlinked.head.seq,
                    }),
                );
            }
            Err(ClientError::Vault(VaultError::Cancelled)) if needs => answer(
                reply,
                Ok(Screen::UnlinkConfirm {
                    key_id: key_id.clone(),
                    passphrase: true,
                    error: Some("That passphrase doesn't open your master key.".into()),
                }),
            ),
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    }
}

async fn run_revoke(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    revoke_on(&executor, vault, address, rx, reply, key_id).await
}

/// [`run_revoke`] once the executor answers. With "Also replace master key" ticked (by
/// default when the key log says the device may hold a copy, [`may_hold_master`]), the 12 words
/// are asked next and the revoke is one rotation to a new master key: the revoked device's copy
/// stops acting with it.
async fn revoke_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    key_id: String,
) {
    let (did, needs) = match open_key_change(
        executor,
        vault,
        &key_id,
        "This computer can't lock itself out. Lock it out from another device.",
    )
    .await
    {
        Ok(opened) => opened,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    let may_hold_master = may_hold_master(executor, &did, &key_id).await;
    // Read before the rotation: it rewrites the record without the devices it unlinks, so a retry
    // screen after it names them from here.
    let names = record_names(executor, vault, &did).await;
    let name = name_in(&names, &key_id);
    let confirm = |error: Option<String>| Screen::RevokeConfirm {
        key_id: key_id.clone(),
        name: name.clone(),
        may_hold_master,
        rotate: may_hold_master,
        passphrase: needs,
        error,
    };
    answer(reply, Ok(confirm(None)));
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Revoke {
            passphrase,
            rotate,
            since,
        } = input
        else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        let unlocking = vault.unlocking(passphrase.map(TypedSecret::into_secret));
        if rotate {
            // The words sign the rotation; the passphrase seals the new key where the old one
            // rests, so it is checked before any word is asked.
            if needs && !opens(&unlocking, &did) {
                answer(
                    reply,
                    Ok(confirm(Some(
                        "That passphrase doesn't open your master key.".into(),
                    ))),
                );
                continue;
            }
            if let Some(refused) = unknown_key(vault, &did).await {
                return answer(reply, Ok(refused));
            }
            let revoke = [ad4m_identity_core::KeyId::from(key_id.as_str())];
            let mut error = None;
            let screen = loop {
                // The typed words and the parsed ones end with this block, before the wait for
                // a retry: a pending revoke may wait long, and holds neither.
                let rotated = {
                    let Some((_typed, words)) =
                        ask_words(vault, address, rx, reply, "revoke", error.take()).await
                    else {
                        return;
                    };
                    revoke_and_rotate(
                        executor, &unlocking, &did, &revoke, since, &words, &CLOCK, &RANDOM,
                    )
                    .await
                };
                match rotated {
                    Ok(rotated) => {
                        let stopped = stopped_at_record(executor, &rotated.record).await;
                        break rotation_done(rotated, vec![key_id.clone()], None, stopped);
                    }
                    // The master key is rotated; the revoke is not published yet.
                    Err(ClientError::RotatedNotRevoked { pending, cause }) => {
                        let resumed = resume_revoke(
                            executor, vault, address, rx, reply, &unlocking, &did, None, &names,
                            pending, cause, "revoke",
                        )
                        .await;
                        break match resumed {
                            None => return,
                            Some(Ok((revoked, pending, _))) => {
                                let note = handed_over(&[], &revoked.record, false);
                                match kept_after_retry(&unlocking, &did, &pending, note.clone()) {
                                    Ok(kept) => Screen::MasterRotated {
                                        index: kept,
                                        revoked: key_names(&pending),
                                        note,
                                    },
                                    Err(not_kept) => *not_kept,
                                }
                            }
                            Some(Err(e)) => failed_after_rotation(&e),
                        };
                    }
                    Err(ClientError::NotTheseWords(_)) => {
                        error = Some((NOT_THESE_WORDS.into(), None))
                    }
                    Err(e) => break failed(&e),
                }
            };
            return after_rotation(
                executor, vault, address, rx, reply, &unlocking, &did, screen, None,
            )
            .await;
        }
        match revoke(
            executor,
            &unlocking,
            &did,
            std::slice::from_ref(&key_id),
            since,
            &CLOCK,
            &RANDOM,
        )
        .await
        {
            Ok(revoked) => {
                if let Err(e) = &revoked.record {
                    log::warn!("custody: the record still lists the revoked device: {e}");
                }
                // Nothing sends a waiting master key without the person, and a state read cannot
                // unlock a sealed key; this unlock does the pushes and an owed holder mark.
                finish_owed(executor, vault, &unlocking, &did).await;
                return answer(
                    reply,
                    Ok(Screen::Revoked {
                        key_id,
                        seq: revoked.head.seq,
                    }),
                );
            }
            Err(ClientError::Vault(VaultError::Cancelled)) if needs => answer(
                reply,
                Ok(confirm(Some(
                    "That passphrase doesn't open your master key.".into(),
                ))),
            ),
            Err(e) => match since_refusal(&e) {
                Some(error) => answer(reply, Ok(confirm(Some(error)))),
                None => return answer(reply, Ok(failed(&e))),
            },
        }
    }
}

/// The key ids a `confirm-revoke` request names.
fn revoke_targets(request: &DeviceRequest) -> Vec<String> {
    match &request.body {
        DeviceRequestBody::ConfirmRevoke { key_ids, .. } => key_ids.clone(),
        _ => Vec::new(),
    }
}

/// The key ids a pending revoke names.
fn key_names(pending: &PendingRevoke) -> Vec<String> {
    pending
        .key_ids
        .iter()
        .map(|k| k.as_str().to_string())
        .collect()
}

/// The last screen of a rotation whose revoke stopped for good (the log moved on, the words are
/// not the current master's): the master key stands rotated, so the step never says that nothing
/// changed.
fn failed_after_rotation(e: &ClientError) -> Screen {
    revoke_stopped(e, "Lock them out again from Devices.")
}

/// [`failed_after_rotation`] with what to do `next`.
fn revoke_stopped(e: &ClientError, next: &str) -> Screen {
    Screen::Failed {
        message: format!(
            "Your master key was replaced, but the devices aren't locked out: {} {next}",
            after_publish(e)
        ),
    }
}

/// The record's name for each device it lists, as `(key id, name)`: empty when the record cannot be
/// read, so a screen falls back to the key id.
async fn record_names<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    did: &str,
) -> Vec<(String, String)> {
    match record::read(executor, &vault.unlocking(None), did).await {
        Ok(opened) => opened
            .map(|o| device_names(&o.record))
            .unwrap_or_default()
            .into_iter()
            .map(|d| (d.key_id, d.name))
            .collect(),
        Err(e) => {
            log::warn!("custody: the device names cannot be read now: {e}");
            Vec::new()
        }
    }
}

/// The name `names` gives `key_id`, if any and not blank.
fn name_in(names: &[(String, String)], key_id: &str) -> Option<String> {
    names
        .iter()
        .find(|(id, name)| id == key_id && !name.trim().is_empty())
        .map(|(_, name)| name.clone())
}

/// What a [`Screen::RotatedNotRevoked`] says is wrong, in words: the store's refusal of the time
/// when that was it, else the cause. Never a word or a passphrase: the cause is the executor's.
fn not_revoked_reason(cause: &ClientError) -> String {
    if matches!(cause, ClientError::NewerFormat { .. }) {
        return ad4m_identity_steps::NEWER_FORMAT.into();
    }
    since_refusal(cause).unwrap_or_else(|| {
        log::warn!("custody: the revoke was refused: {cause}");
        "The lock-out wasn't accepted. Try again.".into()
    })
}

/// Shows [`Screen::RotatedNotRevoked`] and waits for [`StepInput::RetryRevoke`]: the `since` to
/// publish the revoke with. `None` when the window cancels (the rotation stands).
#[allow(clippy::too_many_arguments)]
async fn ask_retry_revoke(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    pending: &PendingRevoke,
    names: &[(String, String)],
    cause: &ClientError,
    words: bool,
) -> Option<Option<u64>> {
    answer(
        reply,
        Ok(Screen::RotatedNotRevoked {
            index: pending.index,
            key_ids: key_names(pending),
            names: key_names(pending)
                .iter()
                .map(|id| name_in(names, id))
                .collect(),
            reason: not_revoked_reason(cause),
            needs_words: words,
        }),
    );
    loop {
        match next_input(vault, address, rx, reply).await? {
            StepInput::RetryRevoke { since } => return Some(since),
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    }
}

/// The revoke a published rotation left ([`ClientError::RotatedNotRevoked`]), published on its own:
/// [`finish_revoke`] (or [`requests::finish_answer`] when `request` is the one being answered)
/// never rotates again. Each try shows [`Screen::RotatedNotRevoked`], asks the 12 words again (the
/// service holds none between steps; they go to the call and are wiped on drop, never to a screen
/// or the log) and takes a `since` the person may have corrected. A refusal of the revoke shows the
/// screen again with the store's words. `Ok` carries the published revoke, its pending (the keys
/// it ended) and, for a request, a note when it could not be deleted; `Err` is a refusal no retry
/// answers (the log moved on). `None` when the window cancels.
#[allow(clippy::too_many_arguments)]
async fn resume_revoke<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    unlocking: &Unlocking<'_>,
    did: &str,
    request: Option<&DeviceRequest>,
    names: &[(String, String)],
    mut pending: PendingRevoke,
    mut cause: Box<ClientError>,
    purpose: &'static str,
) -> Option<Result<(Revoked, PendingRevoke, Option<String>), ClientError>> {
    loop {
        let since =
            ask_retry_revoke(vault, address, rx, reply, &pending, names, &cause, true).await?;
        let mut error = None;
        loop {
            let (_typed, words) =
                ask_words(vault, address, rx, reply, purpose, error.take()).await?;
            let published = match request {
                None => finish_revoke(
                    executor, unlocking, did, &words, &pending, since, &CLOCK, &RANDOM,
                )
                .await
                .map(|revoked| (revoked, None)),
                Some(request) => requests::finish_answer(
                    executor, unlocking, did, request, &words, &pending, since, &CLOCK, &RANDOM,
                )
                .await
                .map(|(revoked, deleted)| (revoked, not_removed(deleted))),
            };
            match published {
                Ok((revoked, left)) => return Some(Ok((revoked, pending, left))),
                Err(ClientError::NotTheseWords(_)) => error = Some((NOT_THESE_WORDS.into(), None)),
                Err(ClientError::RotatedNotRevoked {
                    pending: again,
                    cause: why,
                }) => {
                    pending = again;
                    cause = why;
                    break;
                }
                Err(e) => return Some(Err(e)),
            }
        }
    }
}

/// The index this computer keeps after a retried revoke ([`resume_revoke`]) published. The first
/// call of the step reported nothing about the keep: `revoke_and_rotate` answers only the pending
/// revoke when the revoke fails, and the retry signs from the words and never stores a key. So the
/// vault is asked, and a key the rotation left staged is promoted (the way `Rotated::kept` does).
/// [`Screen::MasterNotKept`], with why and `note`, when no key at the rotation's index or later
/// is kept; the rotation stands, and "Try again" rotates the master key once more.
fn kept_after_retry(
    unlocking: &Unlocking<'_>,
    did: &str,
    pending: &PendingRevoke,
    note: Option<String>,
) -> Result<u32, Box<Screen>> {
    let kept = ad4m_identity_core::scid_of(did)
        .ok_or(VaultError::NotFound)
        .and_then(|scid| match unlocking.promote_master(scid, pending.index) {
            Ok(Stored::Stored { .. }) => Ok(pending.index),
            Ok(Stored::AlreadyNewer { kept }) => Ok(kept),
            // Nothing staged: another app kept it already, or no key was ever staged.
            Err(VaultError::NotFound) => match unlocking.master_index(scid)? {
                Some(kept) if kept >= pending.index => Ok(kept),
                _ => Err(VaultError::NotFound),
            },
            Err(e) => Err(e),
        });
    kept.map_err(|e| {
        log::warn!(
            "custody: master #{} is current, and this computer did not keep it: {e}",
            pending.index
        );
        Box::new(Screen::MasterNotKept {
            index: pending.index,
            revoked: key_names(pending),
            reason: after_publish(&ClientError::Vault(e)),
            note,
        })
    })
}

/// Whether `unlocking` opens the master key of `did` kept here: a passphrase checked before a step
/// that publishes, so a wrong one cannot leave a new key published and not kept.
fn opens(unlocking: &Unlocking<'_>, did: &str) -> bool {
    let Some(scid) = ad4m_identity_core::scid_of(did) else {
        return false;
    };
    Vault::unlock(unlocking, scid, MasterUse::Revoke, CLOCK.now()).is_ok()
}

// ─── the 12 words: rotate the master key, restore ──────────────────────────────────

/// Asks for the 12 words until they parse, saying why each refused set was (a word by its place,
/// never by what was typed). `None` when the window cancels. The typed string is wiped on drop.
async fn ask_words(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    purpose: &'static str,
    mut error: Option<(String, Option<usize>)>,
) -> Option<(Secret<String>, Words)> {
    loop {
        let (message, position) = error.take().map_or((None, None), |(m, p)| (Some(m), p));
        answer(
            reply,
            Ok(Screen::EnterWords {
                purpose,
                error: message,
                position,
            }),
        );
        let typed = loop {
            match next_input(vault, address, rx, reply).await? {
                StepInput::TwelveWords { words } => break words.into_secret(),
                _ => answer(reply, Err(CustodyError::WrongInput)),
            }
        };
        match words::parse(typed.expose()) {
            Ok(parsed) => return Some((typed, parsed)),
            Err(e) => error = Some(words_refused(&e)),
        }
    }
}

/// The last screen of a rotation that was published, saying what did not happen yet (`extra`
/// first). When this computer could not keep the new key, [`Screen::MasterNotKept`]: the rotation
/// stands either way, so neither screen says nothing changed.
fn rotation_done(
    rotated: Rotated,
    revoked: Vec<String>,
    extra: Option<String>,
    stopped: bool,
) -> Screen {
    let note = joined(
        extra,
        handed_over(&rotated.pushes, &rotated.record, stopped),
    );
    match rotated.kept {
        // The index this computer keeps: the rotation's, or a later one another app on this
        // computer kept first (the vault never goes back a generation).
        Ok(kept) => Screen::MasterRotated {
            index: kept,
            revoked,
            note,
        },
        Err(e) => {
            log::warn!(
                "custody: master #{} is current, and this computer did not keep it: {e}",
                rotated.index
            );
            Screen::MasterNotKept {
                index: rotated.index,
                revoked,
                reason: after_publish(&e),
                note,
            }
        }
    }
}

/// Why a part of a step after its publish did not happen, in words a person reads. Never says that
/// nothing changed, as [`failed`] does for a step that stopped before its publish: the publish
/// stands.
fn after_publish(e: &ClientError) -> String {
    match e {
        e if names_no_store(e) => "The identity service isn't set up for this computer.".into(),
        ClientError::Vault(VaultError::Cancelled) => "The unlock was cancelled.".into(),
        ClientError::Vault(VaultError::NotFound) => {
            "The new master key went missing on this computer.".into()
        }
        ClientError::Vault(e) if crate::pending::is_lost_epoch(e) => LOST_EPOCH.into(),
        ClientError::Vault(e) if crate::store::is_keyring_locked(e) => {
            "Your keyring is locked. Unlock it when your desktop asks for its password.".into()
        }
        ClientError::Vault(VaultError::Unavailable(why)) => format!("Key storage error: {why}"),
        ClientError::LogBusy => "Another device kept changing your identity.".into(),
        ClientError::OfferEnded(state) => {
            log::warn!("custody: linking this computer ended unconfirmed ({state})");
            "Linking this computer wasn't confirmed.".into()
        }
        ClientError::NotAKeeper(_) => "That device can't have the master key.".into(),
        ClientError::Poster(why) => {
            log::warn!("custody: the request does not check out: {why}");
            "This request couldn't be verified.".into()
        }
        ClientError::NotTheseWords(_) => "This recovery phrase doesn't match your identity.".into(),
        // [`failed`] says nothing was signed for these, which is not so after a publish.
        ClientError::ServedLog { .. } | ClientError::LogBehind { .. } => {
            log::warn!("custody: the key log served is behind: {e}");
            "This computer got an old copy of your identity.".into()
        }
        ClientError::ForkedLog { .. } => {
            log::warn!("custody: the key log served is another branch: {e}");
            "Your identity doesn't match the one this computer saw before.".into()
        }
        // `failed`'s sentences that say nothing changed hold before a publish only.
        e => match failed(e) {
            Screen::Failed { message } => without_denial(&message),
            _ => unreachable!("failed() answers Failed"),
        },
    }
}

/// Asks for the 12 words (unless `first` holds them) and rotates the master key with them,
/// asking again for words that are not the identity's. The screen it ends on; `None` when the
/// window cancels.
#[allow(clippy::too_many_arguments)]
async fn rotate_with_words<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    unlocking: &Unlocking<'_>,
    did: &str,
    mut first: Option<Words>,
) -> Option<Result<Screen, ClientError>> {
    let mut error = None;
    loop {
        let words = match first.take() {
            Some(words) => words,
            None => {
                ask_words(vault, address, rx, reply, "rotate", error.take())
                    .await?
                    .1
            }
        };
        let rotated =
            rotate_words(executor, unlocking, &**vault, did, &words, &CLOCK, &RANDOM).await;
        match rotated {
            Ok(rotated) => {
                let stopped = stopped_at_record(executor, &rotated.record).await;
                return Some(Ok(rotation_done(rotated, Vec::new(), None, stopped)));
            }
            Err(ClientError::NotTheseWords(_)) => error = Some((NOT_THESE_WORDS.into(), None)),
            Err(e) => return Some(Err(e)),
        }
    }
}

/// `screen`, a rotation's last one, naming the devices `done` before it as well as its own.
fn also_revoked(mut screen: Screen, done: Vec<String>) -> Screen {
    if let Screen::MasterRotated { revoked, .. } | Screen::MasterNotKept { revoked, .. } =
        &mut screen
    {
        let new = std::mem::take(revoked);
        revoked.extend(done);
        for key_id in new {
            if !revoked.contains(&key_id) {
                revoked.push(key_id);
            }
        }
    }
    screen
}

/// `screen`, a rotation's last one, with `standing` ahead of its own note.
fn also_noted(mut screen: Screen, standing: Option<String>) -> Screen {
    if let Screen::MasterRotated { note, .. } | Screen::MasterNotKept { note, .. } = &mut screen {
        *note = joined(standing, note.take());
    }
    screen
}

/// Answers the screen a published rotation ended on, after what is owed is done
/// ([`finish_owed`]). On [`Screen::MasterNotKept`] the step stays open: [`StepInput::TryAgain`]
/// asks for the 12 words and rotates the master key once more, with a key this computer keeps. A
/// second attempt that fails shows `MasterNotKept` again, with why: the first rotation stands, so
/// the step never says that nothing changed.
///
/// `standing` is the part of the first screen's note that no later rotation redoes (an answered
/// request that was not removed): a published retry's note replaces the rest and keeps it.
#[allow(clippy::too_many_arguments)]
async fn after_rotation<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
    unlocking: &Unlocking<'_>,
    did: &str,
    mut screen: Screen,
    standing: Option<String>,
) {
    loop {
        finish_owed(executor, vault, unlocking, did).await;
        let Screen::MasterNotKept {
            index,
            ref revoked,
            ref note,
            ..
        } = screen
        else {
            return answer(reply, Ok(screen));
        };
        // What was done stands whatever the next try does.
        let (done, undone) = (revoked.clone(), note.clone());
        answer(reply, Ok(screen));
        loop {
            match next_input(vault, address, rx, reply).await {
                None => return,
                Some(StepInput::TryAgain) => break,
                Some(_) => answer(reply, Err(CustodyError::WrongInput)),
            }
        }
        screen = match rotate_with_words(executor, vault, address, rx, reply, unlocking, did, None)
            .await
        {
            None => return,
            // A new rotation hands its own key over and writes the record: its note replaces
            // what the last one left of those.
            Some(Ok(next)) => also_noted(also_revoked(next, done), standing.clone()),
            // Nothing was published: what the last rotation left undone is still undone.
            Some(Err(e)) => {
                log::warn!("custody: rotating master #{index} again did not work: {e}");
                Screen::MasterNotKept {
                    index,
                    revoked: done,
                    reason: after_publish(&e),
                    note: undone,
                }
            }
        };
    }
}

/// What the hand-over of a new master key left undone, in words: the apps it has not reached yet
/// (the retry list sends it again at each unlock), and the device list not updated yet. `stopped`
/// ([`stopped_at_record`]): the hand-over stopped before any push because this computer cannot
/// open the record, so no other device was sent the key and nothing writes the list here.
fn handed_over(
    pushes: &[(ad4m_identity_core::KeyId, Result<String, ClientError>)],
    record: &Result<u64, ClientError>,
    stopped: bool,
) -> Option<String> {
    // Stopped before any push: there are no pushes to report, and the list never catches up here.
    if stopped {
        if let Err(e) = record {
            log::warn!("custody: the record was not written after the rotation: {e}");
        }
        return Some(NOT_HANDED_OVER.into());
    }
    ad4m_identity_steps::handed_over(
        pushes,
        record,
        "It's sent again the next time this computer unlocks.",
    )
}

/// The note of a rotation whose hand-over stopped at the record ([`stopped_at_record`]): the key
/// log lists an enc key for this computer it no longer keeps ([`ENC_MISMATCH`]), so no other
/// device was sent the new master key. A device that asks for it is sent it from here all the
/// same (a push seals to that device's enc key), and holding it, that device revokes this one.
pub const NOT_HANDED_OVER: &str =
    "Your other devices weren't sent the new master key, because this computer has lost the key \
     that opens your device list. When one of them asks for it, review the request in Settings > \
     Devices here to send it. Then, on that device, lock out this computer and link it again.";

/// Whether the hand-over of a new master key stopped at the record, before any push, because this
/// computer cannot open it. ad4m's hand-over reads the record as `Reader::Recovery`:
/// the words' `"recovery"` entry opens it, and a record without one opens only through this
/// computer's own entry, whose failure it answers as `NoEntry("recovery")` with no push made. That
/// error alone also covers a read that failed for a passing reason, so the log is asked too: the
/// enc key it lists for this computer is one it no longer keeps ([`enc_lost_now`]), and that
/// entry will not open again.
async fn stopped_at_record<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    record: &Result<u64, ClientError>,
) -> bool {
    use ad4m_identity_core::record::{RecordError, RECOVERY_ENTRY};
    matches!(
        record,
        Err(ClientError::Record(RecordError::NoEntry(entry))) if entry == RECOVERY_ENTRY
    ) && enc_lost_now(executor).await
}

/// [`stopped_at_record`] for an answered request: only a rotation hands a new master key over.
async fn rotation_stopped<R: ExecutorRpc>(executor: &ViaExecutor<R>, answered: &Answered) -> bool {
    match answered {
        Answered::Rotated { rotated, .. } => stopped_at_record(executor, &rotated.record).await,
        Answered::MasterSent { .. } | Answered::Revoked { .. } => false,
    }
}

/// The executor's identity, or the screen saying it has none.
async fn identity_of<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Result<String, Screen> {
    match executor.status().await {
        Ok(IdentityStatus { did: Some(did), .. }) => Ok(did),
        Ok(_) => Err(Screen::Failed {
            message: "This computer isn't linked yet.".into(),
        }),
        Err(e) => Err(failed(&ClientError::from(e))),
    }
}

/// The vault for a step that keeps a new master key of `scid` here: with the passphrase of the key
/// kept here, checked by opening it; with a new one where none is kept and a new item is sealed;
/// else with none. `None` when the window cancels.
async fn unlocking_to_keep<'v>(
    vault: &'v Arc<DesktopVault>,
    did: &str,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) -> Option<Result<Unlocking<'v>, Screen>> {
    let scid = ad4m_identity_core::scid_of(did)?;
    match held_sealed(vault, scid) {
        Err(e) => Some(Err(failed(&ClientError::Vault(e)))),
        Ok(None) if vault.needs_passphrase() => {
            let p = new_passphrase(vault, address, rx, reply).await?;
            Some(Ok(vault.unlocking(Some(p))))
        }
        Ok(None) | Ok(Some(false)) => Some(Ok(vault.unlocking(None))),
        Ok(Some(true)) => {
            answer(reply, Ok(Screen::EnterPassphrase { error: None }));
            loop {
                let StepInput::Passphrase { passphrase, .. } =
                    next_input(vault, address, rx, reply).await?
                else {
                    answer(reply, Err(CustodyError::WrongInput));
                    continue;
                };
                let unlocking = vault.unlocking(Some(passphrase.into_secret()));
                if opens(&unlocking, did) {
                    return Some(Ok(unlocking));
                }
                answer(reply, Ok(wrong_passphrase()));
            }
        }
    }
}

async fn run_rotate_master(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    rotate_master_on(&executor, vault, address, rx, reply).await
}

/// Rotates the master key to the next one the 12 words make. Any device of the identity may:
/// the words, not a kept key, sign the rotation, and this computer keeps the new key — behind its
/// passphrase where it keeps the old one sealed, or a new one where a new item is sealed. The
/// other apps that kept the old key are sent the new one; a push that fails stays on the retry
/// list.
async fn rotate_master_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    if let Err(refused) = trusted_store(executor).await {
        return answer(reply, Ok(refused));
    }
    finish_pending_quietly(executor, vault).await;
    let did = match identity_of(executor).await {
        Ok(did) => did,
        Err(screen) => return answer(reply, Ok(screen)),
    };
    // A key nothing could be kept over: refused before a rotation is published.
    if let Some(refused) = unknown_key(vault, &did).await {
        return answer(reply, Ok(refused));
    }
    // Words first, so a typo is caught before a passphrase is asked.
    let Some((typed, words)) = ask_words(vault, address, rx, reply, "rotate", None).await else {
        return;
    };
    let unlocking = match unlocking_to_keep(vault, &did, address, rx, reply).await {
        None => return,
        Some(Err(screen)) => return answer(reply, Ok(screen)),
        Some(Ok(unlocking)) => unlocking,
    };
    drop(typed);
    let screen = match rotate_with_words(
        executor,
        vault,
        address,
        rx,
        reply,
        &unlocking,
        &did,
        Some(words),
    )
    .await
    {
        None => return,
        Some(Ok(screen)) => screen,
        Some(Err(e)) => {
            finish_owed(executor, vault, &unlocking, &did).await;
            return answer(reply, Ok(failed(&e)));
        }
    };
    after_rotation(
        executor, vault, address, rx, reply, &unlocking, &did, screen, None,
    )
    .await
}

async fn run_restore(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    restore_on(&executor, vault, address, rx, reply).await
}

/// "Restore with recovery phrase" on a computer of no identity: the words name the identity (the store's key
/// index knows whose master #0 they make), its devices are listed with the apps ticked to lock out,
/// and one rotation revokes the ticked ones and gives this computer the new master key; then
/// this computer joins as a device, and the apps not locked out are sent the new key.
async fn restore_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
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
    // The parsed words are kept past the flow's start: they are what recovers a lost custody
    // epoch of the identity they name (`recover_lost_epoch`), once checked against its log.
    let Some((mut typed, mut words)) = ask_words(vault, address, rx, reply, "restore", None).await
    else {
        return;
    };
    // The flow is given a vault with no passphrase yet: which one it needs depends on the
    // identity, which the words name.
    let unlocking = vault.unlocking(None);
    let mut flow = loop {
        match RestoreFlow::start(executor, &unlocking, typed.expose(), &CLOCK, &RANDOM).await {
            Ok(flow) => break flow,
            Err(ClientError::NotTheseWords(_)) => {
                match ask_words(
                    vault,
                    address,
                    rx,
                    reply,
                    "restore",
                    Some((NOT_THESE_WORDS.into(), None)),
                )
                .await
                {
                    Some((again, parsed)) => {
                        typed = again;
                        words = parsed;
                    }
                    None => return,
                }
            }
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    };
    drop(typed);
    let did = flow.did().to_string();
    if let Some(refused) = unknown_key(vault, &did).await {
        return answer(reply, Ok(refused));
    }
    // Before the flow keeps the new key: the passphrase of a key of this identity sealed here
    // already (the new one goes where it rests), or a new one where a new item is sealed.
    match unlocking_to_keep(vault, &did, address, rx, reply).await {
        None => return,
        Some(Err(screen)) => return answer(reply, Ok(screen)),
        Some(Ok(chosen)) => unlocking.adopt(chosen),
    }
    let devices: Vec<RestoreDevice> = listed(&flow);
    let note = record_note(&flow);
    answer(
        reply,
        Ok(Screen::RestoreDevices {
            did: did.clone(),
            devices: devices.clone(),
            note,
        }),
    );
    let (lock_out, name, since) = loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        match input {
            StepInput::LockOut {
                key_ids,
                name,
                since,
            } => match lock_out_of(&devices, &key_ids) {
                Some(lock_out) => break (lock_out, name, since),
                None => answer(reply, Err(CustodyError::WrongInput)),
            },
            _ => answer(reply, Err(CustodyError::WrongInput)),
        }
    };
    // The vault's item carries the index; the record's comes from the hand-over that keeps it.
    let entry = this_computer(given_name(name), true, None);
    let name = entry.name.clone();
    // Before the stage the rotation makes: a custody epoch of this identity this computer lost
    // (a first restore stopped, a file of the custody folder gone) is recovered here, the words
    // checked first to make the identity's current master. "Replace master key", the way back
    // on a linked computer, refuses this one: it is not linked yet.
    // Read again, last before the rotation: choosing the devices takes a while, and this computer
    // may have joined an identity meanwhile (a link finished in another window or app). The flow
    // would refuse that only at the enrolment, after the rotation and the revoke are public.
    match executor.status().await {
        Ok(IdentityStatus {
            did: Some(held), ..
        }) => return answer(reply, Ok(failed(&ClientError::HasIdentity(held)))),
        Ok(_) => {}
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    }
    let mut finished = finish_restore(
        &mut flow,
        executor,
        &**vault,
        &words,
        &lock_out,
        since,
        entry.clone(),
    )
    .await;
    // Set once the rotation is known to be published and the lock-out's revoke is not.
    let mut rotated = false;
    let restored = loop {
        match finished {
            Ok(restored) => break restored,
            // The rotation is published and the lock-out's revoke is not: the flow holds the
            // pending revoke and the words, so a retry takes only the `since`, which the person
            // may correct, and enrols after the revoke.
            Err(ClientError::RotatedNotRevoked { pending, cause }) => {
                let named: Vec<(String, String)> = devices
                    .iter()
                    .filter_map(|d| Some((d.key_id.clone(), d.name.clone()?)))
                    .collect();
                let Some(since) =
                    ask_retry_revoke(vault, address, rx, reply, &pending, &named, &cause, false)
                        .await
                else {
                    return;
                };
                rotated = true;
                finished = revoke_again(&mut flow, since, entry.clone()).await;
            }
            // This computer is not linked yet, so another restore is what revokes them.
            Err(e) if rotated => {
                let next = "Restore with your recovery phrase again to lock them out.";
                return answer(reply, Ok(revoke_stopped(&e, next)));
            }
            Err(e) => return answer(reply, Ok(failed(&e))),
        }
    };
    // Published from here: the identity is restored and the lock-out stands, whatever follows.
    let revoked: Vec<String> = restored
        .revoked
        .iter()
        .map(|k| k.as_str().to_string())
        .collect();
    let mut enrolled = restored.enrolled;
    loop {
        match enrolled {
            Ok(enrolled) => {
                finish_owed(executor, vault, &unlocking, &did).await;
                let stopped = stopped_at_record(executor, &enrolled.record).await;
                return answer(
                    reply,
                    Ok(Screen::Restored {
                        note: handed_over(&enrolled.pushes, &enrolled.record, stopped),
                        did: restored.did,
                        name,
                        key_id: enrolled.key_id.as_str().to_string(),
                        revoked,
                    }),
                );
            }
            Err(e) => {
                log::warn!("custody: restored, and this computer is not linked yet: {e}");
                answer(
                    reply,
                    Ok(Screen::RestoreNotLinked {
                        did: did.clone(),
                        revoked: revoked.clone(),
                        reason: after_publish(&e),
                    }),
                );
            }
        }
        // The same flow links this computer again: it holds the words, which are not asked
        // again, and refuses a second rotation.
        loop {
            match next_input(vault, address, rx, reply).await {
                None => return,
                Some(StepInput::TryAgain) => break,
                Some(_) => answer(reply, Err(CustodyError::WrongInput)),
            }
        }
        // The same words, checked again, recover an epoch lost since the rotation.
        enrolled = enrol_again(&flow, executor, &**vault, &words, entry.clone()).await;
    }
}

// ─── remove the master key from this computer ────────────────────────────────────

async fn run_remove_master(
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let executor = match connect(address, vault).await {
        Ok(e) => e,
        Err(message) => return answer(reply, Ok(Screen::Failed { message })),
    };
    remove_master_on(&executor, vault, address, rx, reply).await
}

/// Forgets this computer's copy of the master key, once the record no longer lists it as
/// holding one. Refused, with the key left where it is, while no other computer or phone of the
/// identity keeps a copy, and while the store is out of date or untrusted ([`store_block`]): the
/// removal writes the record and acknowledges the inbox. No unlock: forgetting a key needs none.
async fn remove_master_on<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &Arc<DesktopVault>,
    address: &ExecutorAddress,
    rx: &mut Rx,
    reply: &mut Reply,
) {
    let status = match executor.status().await {
        Ok(status) => status,
        Err(e) => return answer(reply, Ok(failed(&ClientError::from(e)))),
    };
    // The removal acknowledges a master key waiting in the inbox and may change the record, and
    // the client forgets the kept key only after those writes: no store, no step.
    if let Some(message) = store_block(&status) {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: message.into(),
            }),
        );
    }
    let Some(did) = status.did else {
        return answer(
            reply,
            Ok(Screen::Failed {
                message: "This computer isn't linked yet.".into(),
            }),
        );
    };
    let Some(scid) = ad4m_identity_core::scid_of(&did) else {
        return answer(reply, Ok(failed(&ClientError::Vault(VaultError::NotFound))));
    };
    match vault.holds(scid) {
        Ok(true) => {}
        Err(e) => return answer(reply, Ok(failed(&ClientError::Vault(e)))),
        Ok(false) => return answer(reply, Ok(failed(&ClientError::Vault(VaultError::NotFound)))),
    }
    // The client forgets no key of unknown index, and says nothing of it.
    if let Some(refused) = unknown_key(vault, &did).await {
        return answer(reply, Ok(refused));
    }
    answer(reply, Ok(Screen::RemoveMaster { error: None }));
    loop {
        let Some(input) = next_input(vault, address, rx, reply).await else {
            return;
        };
        let StepInput::Remove = input else {
            answer(reply, Err(CustodyError::WrongInput));
            continue;
        };
        // The client forgets the kept key and owns the staged slot: a stage at or behind the log
        // goes, one ahead of it (another app's rotation in flight) stays.
        let screen = match remove_master(executor, &vault.unlocking(None), &did, &RANDOM).await {
            // The client answers Ok for a key it left: removed only if it is gone.
            Ok(_) => match vault.holds(scid) {
                Ok(false) => Screen::MasterRemoved,
                Ok(true) => Screen::Failed {
                    message: STILL_KEPT.into(),
                },
                Err(e) => failed(&ClientError::Vault(e)),
            },
            // A call the executor or the store did not answer, the acknowledgement of a master
            // key still waiting in the inbox among them: the client stops with the key in the
            // vault, so the same screen asks again.
            Err(e @ ClientError::Rpc(_))
                if !names_no_store(&e) && matches!(vault.holds(scid), Ok(true)) =>
            {
                log::warn!("custody: the master key was not removed yet: {e}");
                answer(
                    reply,
                    Ok(Screen::RemoveMaster {
                        error: Some(REMOVE_UNFINISHED.into()),
                    }),
                );
                continue;
            }
            Err(e) => failed(&e),
        };
        return answer(reply, Ok(screen));
    }
}

/// Whether device `key_id` may still hold a valid master key, as the key log says
/// ([`crate::keylog::device`]): it made the identity (a standing key of the incept), or the claim
/// it joined with said `canKeepMaster`. Never the private record, which any linked device can write:
/// a record that says `holdsMaster: false` cannot hide a copy the log let the device keep. A revoke
/// does not change the master key, so such a copy stays valid until it is rotated. With no log to
/// read, it may.
async fn may_hold_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    key_id: &str,
) -> bool {
    match executor.events(did).await {
        Ok(events) => crate::keylog::device(&events, key_id).is_some_and(|d| d.may_keep_master),
        Err(e) => {
            log::warn!("custody: the key log cannot be read now: {e}");
            true
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::{Cell, RefCell};
    use std::rc::Rc;

    use ad4m_identity_client::flows::create::{CreateFlow, CreateScreen};
    use ad4m_identity_client::vault::KeySigner;
    use ad4m_identity_client::{KeyCalls, RpcError, Vault};
    use ad4m_identity_core::build::{cosign, Signer};
    use ad4m_identity_core::{did_of, words, Event};
    use serde_json::{json, Value};

    use crate::pending::PendingIncepts;
    use crate::seal::Kdf;
    use crate::store::FileStore;

    const CHEAP: Kdf = Kdf {
        m_kib: 64,
        t: 1,
        p: 1,
    };
    const PASSPHRASE: &str = "a passphrase of some length";

    /// An executor with one device key that co-signs and takes a publish, answering
    /// `identity.status` from what it took. Its publish can be made to fail once.
    struct FakeExecutor {
        device: KeySigner,
        held: RefCell<Option<String>>,
        refuse_publish: Cell<bool>,
        /// Vouching tokens the store refuses event #0 for (`403 forbidden: "vouch"`).
        refuse_vouch: RefCell<Vec<String>>,
        /// A store that wants a vouching token: a publish without `vouchToken` answers
        /// `vouch-required`.
        vouch_required: Cell<bool>,
        /// A refusal every publish answers with, as a store that never takes this incept.
        refuse_for_good: RefCell<Option<(u16, String)>>,
        /// Every `identity.publish` the executor was asked for, taken or refused.
        publish_attempts: Cell<u32>,
        /// A refusal every publish after the first `n` answers with, as a store that takes a
        /// rotation and refuses the revoke on top of it.
        refuse_after: RefCell<Option<(u32, u16, String)>>,
        /// The events `refuse_after` refused with a `422`. The store refuses such an event each
        /// time it is sent, so these stay refused when a test lifts `refuse_after`: the client
        /// sends a kept event again before it builds on the log.
        refused_events: RefCell<Vec<(Value, String)>>,
        /// The log served from the `n`th publish on, answered once that publish is taken.
        log_from: RefCell<Option<(u32, Value)>>,
        refuse_cosign: Cell<bool>,
        /// What `identity.status` answers as `store`: a trusted one unless a test says otherwise.
        store: RefCell<Value>,
        publishes: Cell<u32>,
        calls: Cell<u32>,
        /// What any other method answers, by name (`identity.inbox`, `identity.prepareDevice`, …).
        canned: RefCell<std::collections::HashMap<&'static str, Value>>,
        /// Every call by name, with its params, in order.
        seen: RefCell<Vec<(String, Value)>>,
        /// The log whose identity's record a `identity.recordPut` keeps: the record put is what
        /// `identity.record` answers next, with the store's receipt
        /// ([`FakeExecutor::keep_puts`]). `None`: a put answers 404.
        keeps_record: RefCell<Option<Vec<Event>>>,
        /// Once the key's method is called, the method named beside it answers its value.
        then: RefCell<std::collections::HashMap<&'static str, Vec<(&'static str, Value)>>>,
        /// What a method refuses with, by name, ahead of anything it would answer.
        refusals: RefCell<std::collections::HashMap<&'static str, (u16, &'static str)>>,
        /// Refusals that end after their first answer ([`FakeExecutor::refuse_once`]).
        refuse_once: RefCell<std::collections::HashSet<&'static str>>,
        /// How long a method takes to answer, by name.
        delays: RefCell<std::collections::HashMap<&'static str, Duration>>,
        /// Events `identity.publish` took, in order, answered back by `identity.log`.
        events: RefCell<Vec<Value>>,
        /// The signed offer `identity.openOffer` took, listed by `identity.offers`.
        offer: RefCell<Option<Value>>,
        /// While set, an `identity.offers` call that waits (`wait > 0`) waits until it clears.
        hold_offers: Arc<std::sync::atomic::AtomicBool>,
        /// Set while such a wait is in progress.
        offers_waiting: Arc<std::sync::atomic::AtomicBool>,
        /// Wakes the waiting `identity.offers` so it rechecks `hold_offers`.
        offer_release: Arc<tokio::sync::Notify>,
        /// The seed of the key that claimed the open offer, as the store lists it: `identity.offers`
        /// answers the offer claimed by that key, co-signed by it ([`claim_listing`]).
        claimed_by: Cell<Option<u8>>,
        /// Set where `identity.recordPut` stores the record ([`list_d2`]).
        stores_records: Cell<bool>,
    }

    impl FakeExecutor {
        fn new() -> Self {
            FakeExecutor {
                device: KeySigner::new(&[5u8; 32], 0),
                held: RefCell::new(None),
                refuse_publish: Cell::new(false),
                refuse_vouch: RefCell::new(Vec::new()),
                vouch_required: Cell::new(false),
                refuse_for_good: RefCell::new(None),
                publish_attempts: Cell::new(0),
                refuse_after: RefCell::new(None),
                refused_events: RefCell::new(Vec::new()),
                log_from: RefCell::new(None),
                refuse_cosign: Cell::new(false),
                store: RefCell::new(json!({ "url": "https://store.example", "trusted": true })),
                publishes: Cell::new(0),
                calls: Cell::new(0),
                canned: RefCell::new(Default::default()),
                seen: RefCell::new(Vec::new()),
                keeps_record: RefCell::new(None),
                then: RefCell::new(Default::default()),
                refusals: RefCell::new(Default::default()),
                refuse_once: RefCell::new(Default::default()),
                delays: RefCell::new(Default::default()),
                events: RefCell::new(Vec::new()),
                offer: RefCell::new(None),
                hold_offers: Arc::new(std::sync::atomic::AtomicBool::new(false)),
                offers_waiting: Arc::new(std::sync::atomic::AtomicBool::new(false)),
                offer_release: Arc::new(tokio::sync::Notify::new()),
                claimed_by: Cell::new(None),
                stores_records: Cell::new(false),
            }
        }

        /// `method` answers `value` from now on.
        fn answer(&self, method: &'static str, value: Value) {
            self.canned.borrow_mut().insert(method, value);
        }

        /// This executor's key id in the log and its signing seed: `d2` of `log_with_d2` when a canned
        /// status says so ([`joined_executor`]), else `d1`.
        fn own_device(&self) -> (&'static str, u8) {
            match self.canned.borrow().get("identity.status") {
                Some(status) if status["keyId"] == "d2" => ("d2", 4),
                _ => ("d1", 2),
            }
        }

        /// A `identity.recordPut` of the record of `events`' identity is kept, as the executor
        /// and the store keep it: an envelope sent with an empty `sig` is signed by `d1`, the
        /// executor's device key in [`executor_with`]'s log; `identity.record` answers it from
        /// then on, its receipt signed by [`store_key`] at the log's head; the put answers its
        /// version. So a flow that writes twice reads its own first write.
        fn keep_puts(&self, events: &[Event]) {
            *self.keeps_record.borrow_mut() = Some(events.to_vec());
            // A record key the client drew opens only with `d1`'s secret, not a fixed answer.
            self.canned.borrow_mut().remove("identity.unwrapRecordKey");
        }

        /// Once `when` is called, `method` answers `value` (an `identity.acceptJoin` that lets the
        /// executor join, say).
        fn answer_after(&self, when: &'static str, method: &'static str, value: Value) {
            self.then
                .borrow_mut()
                .entry(when)
                .or_default()
                .push((method, value));
        }

        /// `method` refuses with `code` and `message` from now on.
        fn refuse(&self, method: &'static str, code: u16, message: &'static str) {
            self.refusals.borrow_mut().insert(method, (code, message));
        }

        /// `method` refuses with `code` and `message` the next time it is called, and only then.
        fn refuse_once(&self, method: &'static str, code: u16, message: &'static str) {
            self.refuse(method, code, message);
            self.refuse_once.borrow_mut().insert(method);
        }

        /// `method` answers only `by` after it is called, from now on.
        fn delay(&self, method: &'static str, by: Duration) {
            self.delays.borrow_mut().insert(method, by);
        }

        fn called(&self, method: &str) -> Vec<Value> {
            self.seen
                .borrow()
                .iter()
                .filter(|(m, _)| m == method)
                .map(|(_, p)| p.clone())
                .collect()
        }
    }

    #[async_trait::async_trait(?Send)]
    impl KeyCalls for FakeExecutor {}

    #[async_trait::async_trait(?Send)]
    impl ExecutorRpc for FakeExecutor {
        fn keys(&self) -> &dyn KeyCalls {
            self
        }

        async fn call(&self, method: &str, p: Value) -> Result<Value, RpcError> {
            self.calls.set(self.calls.get() + 1);
            self.seen.borrow_mut().push((method.to_string(), p.clone()));
            let delay = self.delays.borrow().get(method).copied();
            if let Some(delay) = delay {
                tokio::time::sleep(delay).await;
            }
            let then = self.then.borrow_mut().remove(method);
            for (next, value) in then.into_iter().flatten() {
                self.canned.borrow_mut().insert(next, value);
            }
            let refused = self.refusals.borrow().get(method).copied();
            if let Some((code, message)) = refused {
                if self.refuse_once.borrow_mut().remove(method) {
                    self.refusals.borrow_mut().remove(method);
                }
                return Err(RpcError {
                    code,
                    message: message.to_string(),
                });
            }
            // The key index lists master #0 of `log_with_d2`'s words alone, so an owner a test
            // cans is the answer for that key: any other, a rotation's next master among them, is
            // in no log.
            if method == "identity.keyOwner" {
                let seed = words::seed(&words::from_entropy(&[41u8; 16]));
                let m0 = Signer::key(&words::master_key(&seed, 0).unwrap());
                let canned = self.canned.borrow().get(method).cloned();
                return Ok(canned
                    .filter(|_| p["key"] == json!(m0))
                    .unwrap_or(Value::Null));
            }
            if let Some(value) = self.canned.borrow().get(method) {
                return Ok(value.clone());
            }
            match method {
                "identity.status" => {
                    let held = self.held.borrow().clone();
                    // An executor that keeps the record unwraps its key with `d1`'s enc secret,
                    // the enc key the log lists for `d1`, so it answers that one.
                    let enc = match self.keeps_record.borrow().is_some() {
                        true => ad4m_identity_core::x25519_multikey_of(
                            &ad4m_identity_core::X25519Secret::from(
                                crate::keylog::tests::D1_ENC_SECRET,
                            ),
                        ),
                        false => ad4m_identity_core::encode_x25519_multikey(&[6u8; 32]),
                    };
                    Ok(json!({
                        "did": held.as_deref().map(did_of),
                        "deviceKey": Signer::key(&self.device),
                        "deviceEnc": enc,
                        "keyId": held.map(|_| "d1"),
                        "revoked": null,
                        "head": null,
                        "fork": null,
                        "store": self.store.borrow().clone(),
                    }))
                }
                "identity.cosignIncept" => {
                    if self.refuse_cosign.get() {
                        return Err(RpcError {
                            code: 500,
                            message: "the keystore is locked".into(),
                        });
                    }
                    let mut event = Event::from_json(&p["event"]).unwrap();
                    cosign(&mut event, "d1", &self.device).unwrap();
                    Ok(serde_json::to_value(&event).unwrap())
                }
                "identity.unwrapRecordKey" if self.keeps_record.borrow().is_some() => {
                    let events = self.keeps_record.borrow().clone().unwrap();
                    let secret =
                        ad4m_identity_core::X25519Secret::from(crate::keylog::tests::D1_ENC_SECRET);
                    let key = ad4m_identity_core::record::unwrap_key(
                        p["wrapped"].as_str().unwrap(),
                        &events[0].scid,
                        &secret,
                    )
                    // A key wrapped for another device: refused, as the executor refuses it.
                    .map_err(|e| RpcError {
                        code: 400,
                        message: e.to_string(),
                    })?;
                    Ok(json!({ "key": bs58::encode(*key).into_string() }))
                }
                "identity.recordPut" if self.keeps_record.borrow().is_some() => {
                    // At the log as it is now: the one served, when a test serves one, else the
                    // one `keep_puts` was given.
                    let events: Vec<Event> = match self.canned.borrow().get("identity.log") {
                        Some(log) => log["events"]
                            .as_array()
                            .unwrap()
                            .iter()
                            .map(|e| Event::from_json(e).unwrap())
                            .collect(),
                        None => self.keeps_record.borrow().clone().unwrap(),
                    };
                    let chain = ad4m_identity_core::fold(&events).unwrap();
                    let mut sealed: ad4m_identity_core::record::SealedRecord =
                        serde_json::from_value(p["record"].clone()).unwrap();
                    if sealed.sig.is_empty() {
                        let own = KeySigner::new(&[self.own_device().1; 32], 0);
                        ad4m_identity_core::record::sign_envelope(&chain, &mut sealed, &own)
                            .unwrap();
                    }
                    let receipt = ad4m_identity_core::record::sign_receipt(
                        chain.id(),
                        &sealed,
                        &chain.head(),
                        CLOCK.now(),
                        &store_key(),
                    )
                    .unwrap();
                    self.answer(
                        "identity.record",
                        json!({ "record": sealed, "receipt": receipt }),
                    );
                    // As the executor: the store's answer with the envelope's signature.
                    Ok(json!({
                        "version": sealed.version, "sig": sealed.sig, "receipt": receipt,
                    }))
                }
                // As the executor: its device key about its own key id ([`Self::own_device`]).
                // That key is the log's when puts are kept, else the one it co-signs with.
                "identity.signHolderFact" if self.held.borrow().is_some() => {
                    let scid = self.held.borrow().clone().unwrap();
                    let kept = p["masterIndex"].as_u64().map(|n| {
                        let vault: VaultId = serde_json::from_value(p["vault"].clone()).unwrap();
                        (u32::try_from(n).unwrap(), vault)
                    });
                    let n = p["n"].as_u64().unwrap();
                    let (key_id, seed) = self.own_device();
                    let mut fact =
                        ad4m_identity_core::record::HolderFact::unsigned(&scid, key_id, kept, n);
                    let bytes = fact.signing_bytes().unwrap();
                    let sig = if self.keeps_record.borrow().is_some() {
                        Signer::sign(&KeySigner::new(&[seed; 32], 0), &bytes)
                    } else {
                        Signer::sign(&self.device, &bytes)
                    };
                    // A proof value: base58btc multibase.
                    fact.sig = format!("z{}", bs58::encode(sig).into_string());
                    Ok(serde_json::to_value(&fact).unwrap())
                }
                "identity.publish" => {
                    self.publish_attempts.set(self.publish_attempts.get() + 1);
                    // The store's refusal of a vouching token, as the executor words it.
                    if p["vouchToken"]
                        .as_str()
                        .is_some_and(|t| self.refuse_vouch.borrow().iter().any(|r| r == t))
                    {
                        return Err(RpcError {
                            code: 403,
                            message: "forbidden: \"vouch\"".into(),
                        });
                    }
                    if let Some((code, message)) = self.refuse_for_good.borrow().clone() {
                        return Err(RpcError { code, message });
                    }
                    let refused = self
                        .refused_events
                        .borrow()
                        .iter()
                        .find(|(event, _)| *event == p["events"][0])
                        .map(|(_, message)| message.clone());
                    if let Some(message) = refused {
                        return Err(RpcError { code: 422, message });
                    }
                    if let Some((n, code, message)) = self.refuse_after.borrow().clone() {
                        if self.publishes.get() >= n {
                            if code == 422 {
                                let event = p["events"][0].clone();
                                self.refused_events
                                    .borrow_mut()
                                    .push((event, message.clone()));
                            }
                            return Err(RpcError { code, message });
                        }
                    }
                    if self.refuse_publish.replace(false) {
                        return Err(RpcError {
                            code: 503,
                            message: "the store did not answer".into(),
                        });
                    }
                    if self.vouch_required.get() && p.get("vouchToken").is_none() {
                        return Err(RpcError {
                            code: 400,
                            message: "invalid: vouch-required".into(),
                        });
                    }
                    let event = Event::from_json(&p["events"][0]).unwrap();
                    self.events.borrow_mut().push(p["events"][0].clone());
                    self.publishes.set(self.publishes.get() + 1);
                    if let Some((n, log)) = self.log_from.borrow().clone() {
                        if self.publishes.get() >= n {
                            self.canned.borrow_mut().insert("identity.log", log);
                        }
                    }
                    *self.held.borrow_mut() = Some(event.scid.clone());
                    // A canned log grows with what is published to it, as the store's would: the
                    // client refuses a log that lacks an event it has had published.
                    let canned = self.canned.borrow().get("identity.log").cloned();
                    if let Some(log) = canned {
                        let mut events: Vec<Event> = log["events"]
                            .as_array()
                            .into_iter()
                            .flatten()
                            .map(|e| Event::from_json(e).unwrap())
                            .collect();
                        if events.last().is_some_and(|last| {
                            last.scid == event.scid && last.seq + 1 == event.seq
                        }) {
                            events.push(event.clone());
                            self.answer("identity.log", log_answer(&events));
                        }
                    }
                    Ok(json!({
                        "scid": event.scid, "seq": 0, "hash": "h", "time": 0,
                        "store": "did:key:zStore", "sig": "s",
                    }))
                }
                // The log of what `identity.publish` took; no log before any publish.
                "identity.log" if !self.events.borrow().is_empty() => {
                    let events = self.events.borrow().clone();
                    let scid = events
                        .first()
                        .and_then(|e| e["scid"].as_str())
                        .unwrap_or("")
                        .to_string();
                    Ok(json!({
                        "did": p["did"], "events": events, "fork": null,
                        "head": {
                            "scid": scid, "seq": 0, "hash": "h", "time": 0,
                            "store": "did:key:zStore", "sig": "s",
                        },
                    }))
                }
                // As the executor and store: the envelope signed with this device's key, a
                // receipt by the store key `log_answer` names, and the record served from then
                // on. Only where a test asked for it.
                "identity.recordPut" if self.stores_records.get() => {
                    let events: Vec<Event> = self.canned.borrow()["identity.log"]["events"]
                        .as_array()
                        .unwrap()
                        .iter()
                        .map(|e| Event::from_json(e).unwrap())
                        .collect();
                    let chain = ad4m_identity_core::fold(&events).unwrap();
                    let mut sealed: ad4m_identity_core::record::SealedRecord =
                        serde_json::from_value(p["record"].clone()).unwrap();
                    ad4m_identity_core::record::sign_envelope(&chain, &mut sealed, &self.device)
                        .unwrap();
                    let receipt = ad4m_identity_core::record::sign_receipt(
                        &events[0].scid,
                        &sealed,
                        &chain.head(),
                        CLOCK.now(),
                        &KeySigner::new(&[9u8; 32], 0),
                    )
                    .unwrap();
                    let stored = json!({
                        "version": p["record"]["version"], "sig": sealed.sig, "receipt": receipt,
                    });
                    self.canned.borrow_mut().insert(
                        "identity.record",
                        json!({ "record": sealed, "receipt": receipt }),
                    );
                    Ok(stored)
                }
                "identity.openOffer" => {
                    let offer = p["signedOffer"].clone();
                    let id = offer["offer"]["offerId"].as_str().unwrap_or("").to_string();
                    *self.offer.borrow_mut() = Some(offer);
                    Ok(json!({ "offerId": id }))
                }
                "identity.offers" => {
                    use std::sync::atomic::Ordering::SeqCst;
                    if p["wait"].as_u64().unwrap_or(0) > 0 && self.hold_offers.load(SeqCst) {
                        self.offers_waiting.store(true, SeqCst);
                        while self.hold_offers.load(SeqCst) {
                            // A release that lands between the check and the wait is caught by the
                            // short timeout.
                            let _ = tokio::time::timeout(
                                Duration::from_millis(20),
                                self.offer_release.notified(),
                            )
                            .await;
                        }
                        self.offers_waiting.store(false, SeqCst);
                    }
                    let offer = self.offer.borrow().clone().unwrap_or(Value::Null);
                    match self.claimed_by.get() {
                        Some(seed) => Ok(claim_listing(&offer, seed)),
                        None => Ok(json!([{ "offer": offer, "state": { "state": "open" } }])),
                    }
                }
                // Ends the code `identity.prepareDevice` gave, with no claim of it: a test that
                // sees a claim cancelled by the end answers it.
                "identity.endPrepared"
                    if self
                        .canned
                        .borrow()
                        .get("identity.prepareDevice")
                        .is_some_and(|prepared| prepared["device"] == p["device"]) =>
                {
                    Ok(json!({ "state": "ended", "cancelled": [] }))
                }
                // A universe with no identity services (a test cans `runtime.info` to give it).
                "runtime.info" => Ok(json!({ "universe": { "name": "local" } })),
                other => Err(RpcError {
                    code: 404,
                    message: format!("no {other}"),
                }),
            }
        }
    }

    /// A create of fixed words, past the two words typed back.
    /// A store whose reads sit inside an unlock prompt until it is let through, as the OS
    /// keychain's can. A reader that blocked the custody task would hold everything else with it.
    struct PromptStore {
        inner: crate::store::MemoryStore,
        open: Arc<(std::sync::Mutex<bool>, std::sync::Condvar)>,
    }

    impl PromptStore {
        fn pass(&self) {
            let (held, released) = &*self.open;
            let mut held = held.lock().unwrap();
            while *held {
                held = released.wait(held).unwrap();
            }
        }
    }

    impl crate::store::SecretStore for PromptStore {
        fn kind(&self) -> crate::store::StoreKind {
            self.inner.kind()
        }
        fn kind_of(&self, n: &str) -> Result<crate::store::StoreKind, VaultError> {
            self.pass();
            self.inner.kind_of(n)
        }
        fn put(&self, n: &str, b: &[u8]) -> Result<(), VaultError> {
            self.inner.put(n, b)
        }
        fn claim_public(&self, n: &str, b: &[u8]) -> Result<bool, VaultError> {
            self.inner.claim_public(n, b)
        }
        fn get(&self, n: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.pass();
            self.inner.get(n)
        }
        fn contains(&self, n: &str) -> Result<bool, VaultError> {
            self.pass();
            self.inner.contains(n)
        }
        fn delete(&self, n: &str) -> Result<(), VaultError> {
            self.inner.delete(n)
        }
        fn claim_secret(
            &self,
            n: &str,
            b: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.inner.claim_secret(n, b)
        }
        fn put_tagged(
            &self,
            n: &str,
            b: &[u8],
            tag: &crate::store::ItemTag,
        ) -> Result<(), VaultError> {
            self.inner.put_tagged(n, b, tag)
        }
        fn tag_of(&self, n: &str) -> Result<Option<crate::store::ItemTag>, VaultError> {
            self.inner.tag_of(n)
        }
        fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
            self.inner.rename(from, to)
        }
    }

    /// A state read whose keychain half waits in an unlock prompt leaves the custody task free: a
    /// timer on the same task fires, and the read finishes once the prompt does. With the read on
    /// the task, the timer never gets its turn and the read ends only when the prompt does.
    #[tokio::test]
    async fn a_state_read_waiting_in_the_keychain_leaves_the_custody_task_free() {
        let open = Arc::new((std::sync::Mutex::new(false), std::sync::Condvar::new()));
        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(PromptStore {
                inner: crate::store::MemoryStore::as_kind(crate::store::StoreKind::Keychain),
                open: Arc::clone(&open),
            }),
            PendingIncepts::memory(),
            CHEAP,
        ));
        let executor = ViaExecutor::new(FakeExecutor::new());
        confirmed(41)
            .finish(
                &executor,
                &vault.unlocking(None),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await
            .expect("create");
        fn let_through(open: &(std::sync::Mutex<bool>, std::sync::Condvar)) {
            *open.0.lock().unwrap() = false;
            open.1.notify_all();
        }
        *open.0.lock().unwrap() = true;
        // If the read blocks the task, this frees it after three seconds and the test fails below.
        let watchdog = std::thread::spawn({
            let open = Arc::clone(&open);
            move || {
                std::thread::sleep(Duration::from_secs(3));
                let_through(&open);
            }
        });
        let read = public_state_on(Some(&executor), &vault);
        tokio::pin!(read);
        let started = std::time::Instant::now();
        tokio::select! {
            _ = &mut read => panic!("the read ended while the keychain was in its prompt"),
            () = tokio::time::sleep(Duration::from_millis(300)) => {}
        }
        assert!(
            started.elapsed() < Duration::from_secs(2),
            "the custody task waited on the keychain"
        );
        let_through(&open);
        let public = tokio::time::timeout(Duration::from_secs(5), read)
            .await
            .expect("the read ends once the prompt does");
        assert!(public.did.is_some(), "{public:?}");
        watchdog.join().unwrap();
    }

    /// A keychain whose calls sit until [`Block::release`], once [`Block::arm`]ed: the unlock
    /// prompt a locked Secret Service opens. The claim of the enc key is where the state read waits.
    struct BlockingKeychain {
        inner: crate::store::MemoryStore,
        block: Arc<Block>,
    }

    struct Block {
        state: std::sync::Mutex<BlockState>,
        changed: std::sync::Condvar,
    }

    #[derive(Default)]
    struct BlockState {
        armed: bool,
        in_flight: u32,
        max_in_flight: u32,
    }

    impl Block {
        fn new() -> Arc<Self> {
            Arc::new(Block {
                state: Default::default(),
                changed: std::sync::Condvar::new(),
            })
        }

        fn enter(&self) {
            let mut g = self.state.lock().unwrap();
            if !g.armed {
                return;
            }
            g.in_flight += 1;
            g.max_in_flight = g.max_in_flight.max(g.in_flight);
            while g.armed {
                g = self.changed.wait(g).unwrap();
            }
            g.in_flight -= 1;
        }

        fn arm(&self) {
            self.state.lock().unwrap().armed = true;
        }

        fn release(&self) {
            self.state.lock().unwrap().armed = false;
            self.changed.notify_all();
        }

        fn in_flight(&self) -> u32 {
            self.state.lock().unwrap().in_flight
        }

        fn max_in_flight(&self) -> u32 {
            self.state.lock().unwrap().max_in_flight
        }
    }

    impl crate::store::SecretStore for BlockingKeychain {
        fn kind(&self) -> crate::store::StoreKind {
            crate::store::StoreKind::Keychain
        }
        fn kind_of(&self, n: &str) -> Result<crate::store::StoreKind, VaultError> {
            self.block.enter();
            self.inner.kind_of(n)
        }
        fn put(&self, n: &str, b: &[u8]) -> Result<(), VaultError> {
            self.block.enter();
            self.inner.put(n, b)
        }
        fn get(&self, n: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.block.enter();
            self.inner.get(n)
        }
        fn contains(&self, n: &str) -> Result<bool, VaultError> {
            self.block.enter();
            self.inner.contains(n)
        }
        fn delete(&self, n: &str) -> Result<(), VaultError> {
            self.block.enter();
            self.inner.delete(n)
        }
        fn claim_public(&self, n: &str, b: &[u8]) -> Result<bool, VaultError> {
            self.block.enter();
            self.inner.claim_public(n, b)
        }
        fn claim_secret(
            &self,
            n: &str,
            b: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.block.enter();
            self.inner.claim_secret(n, b)
        }
        fn put_tagged(
            &self,
            n: &str,
            b: &[u8],
            tag: &crate::store::ItemTag,
        ) -> Result<(), VaultError> {
            self.block.enter();
            self.inner.put_tagged(n, b, tag)
        }
        fn tag_of(&self, n: &str) -> Result<Option<crate::store::ItemTag>, VaultError> {
            self.block.enter();
            self.inner.tag_of(n)
        }
        fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
            self.block.enter();
            self.inner.rename(from, to)
        }
    }

    struct ManualClock(std::sync::atomic::AtomicU64);

    impl Clock for ManualClock {
        fn now(&self) -> u64 {
            self.0.load(std::sync::atomic::Ordering::SeqCst)
        }
    }

    fn wait_until(timeout: Duration, pred: impl Fn() -> bool) -> bool {
        let start = std::time::Instant::now();
        while start.elapsed() < timeout {
            if pred() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        pred()
    }

    /// Which answer must arrive while the enc key's look-up is still inside its prompt.
    enum WhileBlocked {
        Cancel,
        Deadline,
    }

    /// One link waiting for its claim, served as the window reaches it ([`beside`] over
    /// [`StateReads`]), while the window's state read waits in the keychain's unlock prompt for the
    /// enc key. `mode` is the answer that has to arrive within a second anyway.
    async fn blocked_enc_key_lookup_while_linked(mode: WhileBlocked) -> Result<(), String> {
        use std::sync::atomic::{AtomicU64, Ordering::SeqCst};
        let block = Block::new();
        let clock = Arc::new(ManualClock(AtomicU64::new(1_700_000_000)));
        let (to_service, mut rx) = mpsc::unbounded_channel();
        let (first_tx, first_rx) = oneshot::channel();
        let held = FakeExecutor::new();
        let (hold_offers, offers_waiting, offer_release) = (
            Arc::clone(&held.hold_offers),
            Arc::clone(&held.offers_waiting),
            Arc::clone(&held.offer_release),
        );
        hold_offers.store(true, SeqCst);

        let thread = std::thread::Builder::new()
            .name("custody-link-test".into())
            .spawn({
                let (block, clock) = (Arc::clone(&block), Arc::clone(&clock));
                move || {
                    let rt = tokio::runtime::Builder::new_current_thread()
                        .enable_all()
                        .build()
                        .expect("test runtime");
                    rt.block_on(async move {
                        let device_key = Signer::key(&held.device).as_str().to_string();
                        let executor = ViaExecutor::new(held);
                        let vault = Arc::new(DesktopVault::with_kdf(
                            Box::new(BlockingKeychain {
                                inner: crate::store::MemoryStore::as_kind(
                                    crate::store::StoreKind::Keychain,
                                ),
                                block,
                            }),
                            PendingIncepts::memory(),
                            CHEAP,
                        ));
                        confirmed(41)
                            .finish(
                                &executor,
                                &vault.unlocking(None),
                                this_computer(None, true, Some((0, VaultId([1; 16])))),
                                &CLOCK,
                                &RANDOM,
                            )
                            .await
                            .expect("create");
                        let (address, _, _, _, _) = opened();
                        // The window's state read, as the served path makes it: the enc key first.
                        let mut reads = StateReads::with_read(&vault, &address, || {
                            Box::pin(public_state_reached(
                                FakeExecutor::new(),
                                &device_key,
                                &vault,
                            ))
                        });
                        let (to_flow, mut flow_rx) = mpsc::unbounded_channel();
                        let mut reply = Some(first_tx);
                        let flow = link_on(
                            &executor,
                            &vault,
                            &address,
                            &mut flow_rx,
                            &mut reply,
                            clock.as_ref(),
                            OfferKind::Node,
                        );
                        beside(&mut reads, &mut rx, to_flow, flow).await;
                        reads.finish().await;
                    });
                }
            })
            .expect("custody test thread");

        // Lets the prompt and the offer poll go if this case returns early, then joins.
        struct Stop {
            block: Arc<Block>,
            hold_offers: Arc<std::sync::atomic::AtomicBool>,
            offer_release: Arc<tokio::sync::Notify>,
            thread: Option<std::thread::JoinHandle<()>>,
        }
        impl Drop for Stop {
            fn drop(&mut self) {
                self.block.release();
                self.hold_offers.store(false, SeqCst);
                self.offer_release.notify_waiters();
                if let Some(thread) = self.thread.take() {
                    if thread.join().is_err() {
                        eprintln!("the custody test thread panicked");
                    }
                }
            }
        }
        let _stop = Stop {
            block: Arc::clone(&block),
            hold_offers: Arc::clone(&hold_offers),
            offer_release: Arc::clone(&offer_release),
            thread: Some(thread),
        };

        let first = match tokio::time::timeout(Duration::from_secs(20), first_rx).await {
            Ok(Ok(Ok(screen))) => screen,
            Ok(Ok(Err(e))) => return Err(format!("the link refused the step: {e:?}")),
            Ok(Err(_)) => return Err("the link ended before a screen".into()),
            Err(_) => return Err("no screen within 20s".into()),
        };
        let Screen::Offer { expires, .. } = first else {
            return Err(format!("expected the offer, got {first:?}"));
        };

        let (step_tx, step_rx) = oneshot::channel();
        to_service
            .send(Request::Step(StepInput::WaitClaim, step_tx))
            .map_err(|_| "the link ended before wait-claim".to_string())?;
        if !wait_until(Duration::from_secs(10), || offers_waiting.load(SeqCst)) {
            return Err("the claim poll never started".into());
        }

        block.arm();
        let (pub_tx, _pub_rx) = oneshot::channel();
        let (pub2_tx, _pub2_rx) = oneshot::channel();
        for public in [pub_tx, pub2_tx] {
            to_service
                .send(Request::Public(public))
                .map_err(|_| "the link ended before the state read".to_string())?;
        }
        if !wait_until(Duration::from_secs(10), || block.in_flight() >= 1) {
            return Err("the state read never reached the keychain".into());
        }
        // The second read is queued behind the first, so the keychain sees one call.
        std::thread::sleep(Duration::from_millis(50));
        let max = block.max_in_flight();
        if max != 1 {
            return Err(format!("keychain calls in flight at once: {max}"));
        }

        let bound = Duration::from_secs(1);
        match mode {
            WhileBlocked::Cancel => {
                let (cancel_tx, cancel_rx) = oneshot::channel();
                to_service
                    .send(Request::Cancel(cancel_tx))
                    .map_err(|_| "the link ended before cancel".to_string())?;
                match tokio::time::timeout(bound, cancel_rx).await {
                    Ok(Ok(_)) => Ok(()),
                    Ok(Err(_)) => Err("cancel was dropped".into()),
                    Err(_) => Err(
                        "cancel did not answer within 1s while the enc key's look-up was blocked"
                            .into(),
                    ),
                }
            }
            WhileBlocked::Deadline => {
                clock.0.store(expires, SeqCst);
                hold_offers.store(false, SeqCst);
                offer_release.notify_waiters();
                match tokio::time::timeout(bound, step_rx).await {
                    Ok(Ok(Ok(Screen::Failed { message }))) if message.contains("expired") => Ok(()),
                    Ok(Ok(other)) => Err(format!("the deadline answered {other:?}")),
                    Ok(Err(_)) => Err("the claim wait was dropped".into()),
                    Err(_) => Err("the claim deadline did not answer within 1s while the enc \
                                   key's claim was blocked"
                        .into()),
                }
            }
        }
    }

    /// A window's state read, served beside a link waiting for its claim, whose enc key's look-up
    /// sits in the keychain's unlock prompt: Cancel and the claim deadline are answered meanwhile,
    /// and a second read waits behind the first instead of opening another prompt. With the look-up
    /// made on the custody task, neither is answered until the prompt ends.
    #[tokio::test]
    async fn a_blocked_enc_key_lookup_during_a_link_lets_cancel_and_the_deadline_fire() {
        blocked_enc_key_lookup_while_linked(WhileBlocked::Cancel)
            .await
            .unwrap();
        blocked_enc_key_lookup_while_linked(WhileBlocked::Deadline)
            .await
            .unwrap();
    }

    /// A flow under `beside` is not shown state requests, and its Cancel is answered while the
    /// state request waits: the read stays with `reads`, which answers it.
    #[tokio::test]
    async fn a_flow_under_beside_gets_its_cancel_and_never_a_state_request() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, _, window, _) = opened();
        let mut reads = StateReads::new(&vault, &address);
        let (to_flow, mut flow_rx) = mpsc::unbounded_channel();
        let flow = async {
            let Some(Request::Cancel(r)) = flow_rx.recv().await else {
                panic!("the flow was shown something but its cancel");
            };
            let _ = r.send(None);
        };
        let (public_tx, public) = oneshot::channel();
        window.tx.send(Request::Public(public_tx)).unwrap();
        let (cancel_tx, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel_tx)).unwrap();
        tokio::time::timeout(
            Duration::from_secs(5),
            beside(&mut reads, &mut rx, to_flow, flow),
        )
        .await
        .expect("the flow ended on its cancel");
        assert_eq!(cancelled.await.unwrap(), None);
        reads.finish().await;
        assert!(public.await.is_ok(), "the state request was answered");
    }

    fn confirmed(entropy: u8) -> CreateFlow {
        let words = words::from_entropy(&[entropy; 16]);
        let list: Vec<String> = words.words().iter().map(|w| w.to_string()).collect();
        let (mut flow, _) = CreateFlow::from_words(words);
        let CreateScreen::ConfirmWords { positions } = flow.words_written(&RANDOM).unwrap() else {
            panic!("expected the confirm screen");
        };
        flow.confirm([&list[positions[0] - 1], &list[positions[1] - 1]])
            .unwrap();
        flow
    }

    /// The desktop vault over `dir`, as the app opens it on each start.
    fn open_vault(dir: &std::path::Path) -> Arc<DesktopVault> {
        Arc::new(DesktopVault::with_kdf(
            Box::new(FileStore::new(dir)),
            PendingIncepts::file(dir),
            CHEAP,
        ))
    }

    fn pass() -> Option<Secret<String>> {
        Some(Secret::new(PASSPHRASE.to_string()))
    }

    #[tokio::test]
    async fn a_create_whose_publish_failed_is_finished_after_the_app_starts_again() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());

        // The publish fails after custody: the master key and the incept are kept, nothing is public.
        executor.rpc().refuse_publish.set(true);
        let vault = open_vault(dir.path());
        let failed_create = confirmed(21)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        assert!(
            matches!(&failed_create, Err(ClientError::Rpc(e)) if e.code == 503),
            "{failed_create:?}"
        );
        assert!(executor.rpc().held.borrow().is_none());
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        drop(vault);

        // The app starts again: the incept and the master key are still here.
        let vault = open_vault(dir.path());
        assert_eq!(vault.pending_incepts().unwrap().len(), 1);
        assert!(vault.holds(&scid).unwrap());

        // Other words are refused while it is pending, in words a person reads.
        let other = confirmed(22)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let Err(e @ ClientError::CreatePending(did)) = &other else {
            panic!("{other:?}");
        };
        assert_eq!(*did, did_of(&scid));
        let Screen::Failed { message } = failed(e) else {
            unreachable!()
        };
        assert!(message.contains(did.as_str()), "{message}");

        // Finishing it publishes the same incept, with no unlock, and forgets it.
        let created = finish_pending(&executor, &vault, None).await.unwrap();
        let created = created.expect("a pending identity");
        assert_eq!(created.did, did_of(&scid));
        assert_eq!(created.device_key_id, "d1");
        assert_eq!(executor.rpc().publishes.get(), 1);
        assert_eq!(executor.rpc().held.borrow().as_deref(), Some(scid.as_str()));
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert!(open_vault(dir.path()).pending_incepts().unwrap().is_empty());
        assert!(vault
            .unlocking(pass())
            .unlock(&scid, ad4m_identity_client::MasterUse::Link, 0)
            .is_ok());

        // Nothing left: finishing again asks the executor nothing.
        let calls = executor.rpc().calls.get();
        assert!(finish_pending(&executor, &vault, None)
            .await
            .unwrap()
            .is_none());
        assert_eq!(executor.rpc().calls.get(), calls);
    }

    #[tokio::test]
    async fn the_public_state_names_an_identity_made_here_and_not_published_yet() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().refuse_publish.set(true);
        let vault = open_vault(dir.path());
        let failed_create = confirmed(24)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        assert!(failed_create.is_err(), "{failed_create:?}");
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();

        // The publish was refused: no identity yet, but the one made here is named, so the
        // main window can say it was made rather than that nothing changed. Publishing it is the
        // person's step (`a_state_read_publishes_no_pending_identity`).
        let public = public_state_on(Some(&executor), &vault).await;
        assert_eq!(public.did, None);
        assert_eq!(public.pending.as_deref(), Some(did_of(&scid).as_str()));
        let wire = serde_json::to_value(&public).unwrap();
        assert_eq!(wire["pending"], json!(did_of(&scid)));

        // With no executor nothing is known, so nothing is claimed.
        let unknown = public_state_on::<FakeExecutor>(None, &vault).await;
        assert_eq!(unknown.pending, None);
    }

    #[tokio::test]
    async fn a_create_that_publishes_leaves_nothing_pending() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        let created = confirmed(23)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await
            .unwrap();
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert!(!dir.path().join(crate::pending::FILE_NAME).exists());
        assert!(vault
            .holds(ad4m_identity_core::scid_of(&created.did).unwrap())
            .unwrap());
    }

    /// The words of a create, as a person confirms them: the screen after them.
    async fn confirm_words(window: &Window, first: Screen) -> Screen {
        let Screen::ShowWords { words } = first else {
            panic!("{first:?}");
        };
        let Screen::ConfirmWords { positions, .. } = window.step(StepInput::WordsWritten).await
        else {
            panic!("expected the confirm screen");
        };
        let answers = [
            words[positions[0] - 1].clone().into(),
            words[positions[1] - 1].clone().into(),
        ];
        window.step(StepInput::Words { answers }).await
    }

    /// An executor in a universe whose identity services are at `https://dev.coasys.id`, and the
    /// opens of the system browser recorded.
    fn executor_with_email_page() -> ViaExecutor<FakeExecutor> {
        crate::email_page::tests::record_opens();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "runtime.info",
            json!({ "universe": { "name": "development", "identityServices": "https://dev.coasys.id" } }),
        );
        executor
    }

    /// What the email page in the browser does: sends `answer` (the query after `state=`) to the
    /// listener of the page last opened, and what the other requests a browser makes did.
    async fn page_answers(answer: &str) {
        use crate::email_page::tests::{get, opens, parts};
        let url = opens().pop().expect("the browser was opened");
        let (state, port) = parts(&url);
        // Requests that are not the page's answer change nothing.
        assert!(get(port, "/favicon.ico").await.starts_with("HTTP/1.1 404"));
        let wrong = "W".repeat(state.len());
        assert!(get(port, &format!("/email?state={wrong}&{answer}"))
            .await
            .starts_with("HTTP/1.1 404"));
        assert!(get(port, &format!("/email?state={state}&{answer}"))
            .await
            .starts_with("HTTP/1.1 200"));
    }

    /// A create in a universe with identity services: the words, then the email check on the
    /// services' page in the browser, then the identity, whose event #0 goes out with the token
    /// the page sent back, bound to the DID the words make.
    #[tokio::test]
    async fn a_create_checks_the_email_in_the_browser_and_publishes_with_the_token() {
        let executor = executor_with_email_page();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![confirm_words(&window, first).await];
            // The page again: the same page, for the same listener.
            seen.push(window.step(StepInput::OpenEmailPage).await);
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("token=tok-1")
            );
            seen.push(waited);
            seen
        })
        .await;
        let waiting = Screen::CheckEmailInBrowser {
            url_opened: true,
            note: None,
            discard: false,
        };
        assert_eq!(screens[0], waiting);
        assert_eq!(screens[1], waiting);
        let Screen::IdentityReady { did, .. } = &screens[2] else {
            panic!("{screens:?}");
        };
        let opens = crate::email_page::tests::opens();
        assert_eq!(opens.len(), 2);
        assert_eq!(opens[0], opens[1], "the same page, state and listener");
        let url = url::Url::parse(&opens[0]).unwrap();
        let query: std::collections::HashMap<_, _> = url.query_pairs().into_owned().collect();
        assert_eq!(url.host_str(), Some("dev.coasys.id"));
        assert_eq!(url.path(), "/email");
        assert_eq!(query["did"], *did);
        assert!(query["return"].starts_with("http://127.0.0.1:"));
        assert!(query["return"].ends_with("/email"));
        let published = executor.rpc().called("identity.publish");
        assert_eq!(published.len(), 1);
        assert_eq!(published[0]["vouchToken"], json!("tok-1"));
    }

    /// The store refuses the token (expired): the check starts again for the same DID, with a new
    /// page and state, and the identity is published with the new token.
    #[tokio::test]
    async fn a_token_the_store_refuses_starts_the_email_check_again_for_the_same_did() {
        let executor = executor_with_email_page();
        executor.rpc().refuse_vouch.borrow_mut().push("old".into());
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![confirm_words(&window, first).await];
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("token=old")
            );
            seen.push(waited);
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("token=new")
            );
            seen.push(waited);
            seen
        })
        .await;
        assert_eq!(
            screens[1],
            Screen::CheckEmailInBrowser {
                url_opened: true,
                note: Some(TOKEN_REFUSED.into()),
                discard: false
            }
        );
        let Screen::IdentityReady { did, .. } = &screens[2] else {
            panic!("{screens:?}");
        };
        let opens = crate::email_page::tests::opens();
        assert_eq!(opens.len(), 2);
        let did_of = |url: &str| {
            url::Url::parse(url)
                .unwrap()
                .query_pairs()
                .find(|(k, _)| k == "did")
                .map(|(_, v)| v.into_owned())
        };
        assert_eq!(did_of(&opens[0]).as_deref(), Some(did.as_str()));
        assert_eq!(did_of(&opens[1]).as_deref(), Some(did.as_str()));
        assert_ne!(
            crate::email_page::tests::parts(&opens[0]).0,
            crate::email_page::tests::parts(&opens[1]).0,
            "a new page has a state of its own"
        );
        let tokens: Vec<_> = executor
            .rpc()
            .called("identity.publish")
            .iter()
            .map(|p| p["vouchToken"].clone())
            .collect();
        assert_eq!(tokens, vec![json!("old"), json!("new")]);
    }

    /// `error=cancelled` from the page ends the step with nothing made, and closes the listener.
    #[tokio::test]
    async fn a_cancel_on_the_email_page_ends_the_step() {
        let executor = executor_with_email_page();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![confirm_words(&window, first).await];
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("error=cancelled")
            );
            seen.push(waited);
            seen
        })
        .await;
        assert!(
            matches!(&screens[1], Screen::Failed { message } if message.contains("cancelled")),
            "{screens:?}"
        );
        assert!(executor.rpc().called("identity.publish").is_empty());
        let (_, port) = crate::email_page::tests::parts(&crate::email_page::tests::opens()[0]);
        assert!(tokio::net::TcpStream::connect(("127.0.0.1", port))
            .await
            .is_err());
    }

    /// The window's Cancel ends the step and closes the listener, with or without a wait held.
    #[tokio::test]
    async fn the_windows_cancel_ends_the_email_check_and_closes_the_listener() {
        let executor = executor_with_email_page();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let seen = vec![confirm_words(&window, first).await];
            let (wait_tx, wait) = oneshot::channel();
            window
                .tx
                .send(Request::Step(StepInput::WaitEmailCheck, wait_tx))
                .unwrap();
            let (cancel_tx, cancel) = oneshot::channel();
            window.tx.send(Request::Cancel(cancel_tx)).unwrap();
            assert_eq!(cancel.await.unwrap(), None);
            // The held wait is answered, not left hanging.
            assert!(matches!(wait.await.unwrap(), Ok(Screen::Failed { .. })));
            seen
        })
        .await;
        assert!(matches!(screens[0], Screen::CheckEmailInBrowser { .. }));
        let (_, port) = crate::email_page::tests::parts(&crate::email_page::tests::opens()[0]);
        assert!(tokio::net::TcpStream::connect(("127.0.0.1", port))
            .await
            .is_err());
        assert!(executor.rpc().called("identity.publish").is_empty());
    }

    /// A page not answered in time says so and offers the check again, with a new listener.
    #[tokio::test]
    async fn an_email_page_not_answered_in_time_can_be_started_again() {
        let executor = executor_with_email_page();
        crate::email_page::tests::set_lifetime(Duration::from_millis(150));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![confirm_words(&window, first).await];
            seen.push(window.step(StepInput::WaitEmailCheck).await);
            seen.push(window.step(StepInput::OpenEmailPage).await);
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("token=tok-2")
            );
            seen.push(waited);
            seen
        })
        .await;
        assert_eq!(screens[1], Screen::EmailCheckTimedOut);
        assert!(matches!(
            screens[2],
            Screen::CheckEmailInBrowser {
                url_opened: true,
                ..
            }
        ));
        assert!(
            matches!(&screens[3], Screen::IdentityReady { .. }),
            "{screens:?}"
        );
        let opens = crate::email_page::tests::opens();
        assert_eq!(opens.len(), 2);
        assert_ne!(opens[0], opens[1]);
        let published = executor.rpc().called("identity.publish");
        assert_eq!(published[0]["vouchToken"], json!("tok-2"));
    }

    /// A universe with no identity services asks for no email, and publishes with no token.
    #[tokio::test]
    async fn a_create_without_identity_services_asks_for_no_email() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let Screen::ShowWords { words } = first else {
                panic!("{first:?}");
            };
            let Screen::ConfirmWords { positions, .. } = window.step(StepInput::WordsWritten).await
            else {
                panic!("expected the confirm screen");
            };
            let answers = [
                words[positions[0] - 1].clone().into(),
                words[positions[1] - 1].clone().into(),
            ];
            vec![window.step(StepInput::Words { answers }).await]
        })
        .await;
        assert!(
            matches!(&screens[0], Screen::IdentityReady { .. }),
            "{screens:?}"
        );
        let published = executor.rpc().called("identity.publish");
        assert_eq!(published.len(), 1);
        assert!(published[0].get("vouchToken").is_none(), "{published:?}");
    }

    /// A pending identity whose first send carried no token the store took (`vouch-required`) is
    /// not refused for good: the create offers the email check again for the same pending DID,
    /// on the page, and publishes the kept incept with the new token.
    #[tokio::test]
    async fn a_pending_incept_the_store_wants_a_token_for_gets_a_new_email_check() {
        let dir = tempfile::tempdir().unwrap();
        let executor = executor_with_email_page();
        executor.rpc().refuse_publish.set(true);
        executor.rpc().vouch_required.set(true);
        let vault = open_vault(dir.path());
        let failed_create = confirmed(41)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        assert!(failed_create.is_err(), "{failed_create:?}");
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        let did = did_of(&scid);

        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![first];
            let (waited, ()) = tokio::join!(
                window.step(StepInput::WaitEmailCheck),
                page_answers("token=t-2")
            );
            seen.push(waited);
            seen
        })
        .await;
        assert_eq!(
            screens[0],
            Screen::CheckEmailInBrowser {
                url_opened: true,
                note: None,
                discard: true
            },
            "{screens:?}"
        );
        assert!(
            matches!(&screens[1], Screen::IdentityReady { did: made, .. } if *made == did),
            "{screens:?}"
        );
        let opens = crate::email_page::tests::opens();
        assert_eq!(opens.len(), 1);
        let url = url::Url::parse(&opens[0]).unwrap();
        let page_did = url
            .query_pairs()
            .find(|(k, _)| k == "did")
            .map(|(_, v)| v.into_owned());
        assert_eq!(page_did.as_deref(), Some(did.as_str()));
        let published = executor.rpc().called("identity.publish");
        assert_eq!(published.last().unwrap()["vouchToken"], json!("t-2"));
        assert!(vault.pending_incepts().unwrap().is_empty());
    }

    /// The email check of a pending identity offers to discard it: the discard asks the same
    /// confirmation as for one the store refused for good, and then nothing is pending.
    #[tokio::test]
    async fn the_email_check_of_a_pending_incept_can_discard_it() {
        let dir = tempfile::tempdir().unwrap();
        let executor = executor_with_email_page();
        executor.rpc().refuse_publish.set(true);
        executor.rpc().vouch_required.set(true);
        let vault = open_vault(dir.path());
        let failed_create = confirmed(42)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        assert!(failed_create.is_err(), "{failed_create:?}");
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        let did = did_of(&scid);

        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![first];
            seen.push(window.step(StepInput::Discard).await);
            seen.push(window.step(StepInput::Discard).await);
            seen
        })
        .await;
        assert_eq!(
            screens[0],
            Screen::CheckEmailInBrowser {
                url_opened: true,
                note: None,
                discard: true
            },
            "{screens:?}"
        );
        assert!(
            matches!(&screens[1], Screen::PendingRefused { did: asked, .. } if *asked == did),
            "{screens:?}"
        );
        // Discarded: the create goes on to new words.
        assert!(
            matches!(&screens[2], Screen::ShowWords { words } if words.len() == 12),
            "{screens:?}"
        );
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert_eq!(vault.publishing().refusal_of(&scid), None);
    }

    /// Asked on the email check but not confirmed, the pending identity stays kept.
    #[tokio::test]
    async fn a_discard_asked_on_the_email_check_is_not_done_until_confirmed() {
        let dir = tempfile::tempdir().unwrap();
        let executor = executor_with_email_page();
        executor.rpc().refuse_publish.set(true);
        executor.rpc().vouch_required.set(true);
        let vault = open_vault(dir.path());
        let _ = confirmed(43)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            vec![first, window.step(StepInput::Discard).await]
        })
        .await;
        assert!(
            matches!(&screens[1], Screen::PendingRefused { .. }),
            "{screens:?}"
        );
        assert_eq!(vault.pending_incepts().unwrap().len(), 1);
    }

    /// A fresh create's check has nothing kept to discard: it does not offer it, and refuses it.
    #[tokio::test]
    async fn the_email_check_of_a_new_identity_does_not_offer_discard() {
        let executor = executor_with_email_page();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let checking = confirm_words(&window, first).await;
            let (tx, rx) = oneshot::channel();
            window
                .tx
                .send(Request::Step(StepInput::Discard, tx))
                .unwrap();
            let refused = rx.await.unwrap();
            assert!(
                matches!(refused, Err(CustodyError::WrongInput)),
                "{refused:?}"
            );
            vec![checking]
        })
        .await;
        assert!(
            matches!(
                &screens[0],
                Screen::CheckEmailInBrowser { discard: false, .. }
            ),
            "{screens:?}"
        );
    }

    /// A second quiet finish does not ask the store again for a token it said it wants; a finish
    /// with a token publishes; forgetting clears what was remembered.
    #[tokio::test]
    async fn a_store_that_wants_a_token_is_not_asked_again_without_one() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().refuse_publish.set(true);
        executor.rpc().vouch_required.set(true);
        let vault = open_vault(dir.path());
        let _ = confirmed(44)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        let before = executor.rpc().publish_attempts.get();

        // The first finish asks the store, which wants a token.
        let first = finish_pending(&executor, &vault, None).await;
        let Err(PublishError::Failed(e)) = &first else {
            panic!("{first:?}");
        };
        assert!(ad4m_identity_steps::needs_vouch(e), "{e:?}");
        assert_eq!(executor.rpc().publish_attempts.get(), before + 1);

        // Reads and further finishes with no token answer the same, asking nothing.
        finish_pending_quietly(&executor, &vault).await;
        let again = finish_pending(&executor, &vault, None).await;
        let Err(PublishError::Failed(e)) = &again else {
            panic!("{again:?}");
        };
        assert!(ad4m_identity_steps::needs_vouch(e), "{e:?}");
        assert_eq!(executor.rpc().publish_attempts.get(), before + 1);

        // Forgotten, the store is asked again.
        vault.publishing().forget(&scid);
        let _ = finish_pending(&executor, &vault, None).await;
        assert_eq!(executor.rpc().publish_attempts.get(), before + 2);

        // A token is always offered to the store, and the incept publishes.
        let created = finish_pending(&executor, &vault, Some("t-3")).await;
        assert!(matches!(created, Ok(Some(_))), "{created:?}");
        assert_eq!(executor.rpc().publish_attempts.get(), before + 3);
        assert!(vault.pending_incepts().unwrap().is_empty());
    }

    #[test]
    fn the_stores_since_refusals_become_sentences_on_the_confirm_screen() {
        let refused = |message: &str| {
            ClientError::Rpc(RpcError {
                code: 400,
                message: message.into(),
            })
        };
        assert!(since_refusal(&refused(
            "since: since is later than the store's time of the revoke"
        ))
        .unwrap()
        .contains("future"));
        assert!(since_refusal(&refused(
            "since: since is before the store appended the add of d2"
        ))
        .unwrap()
        .contains("before this device was added"));
        // As the executor words it for the agent language's refusal: code, then the store's detail.
        assert!(since_refusal(&refused(
            "invalid: since: since is later than the store's time of the revoke"
        ))
        .unwrap()
        .contains("future"));
        assert!(since_refusal(&refused(
            "invalid: since: since is before the store appended the add of d2"
        ))
        .unwrap()
        .contains("before this device was added"));
        assert_eq!(since_refusal(&refused("the keystore is locked")), None);
        assert_eq!(
            since_refusal(&ClientError::Vault(VaultError::Cancelled)),
            None
        );
    }

    #[test]
    fn steps_and_screens_cross_ipc_in_the_shapes_the_windows_expect() {
        let step: IdentityStep = serde_json::from_str(r#"{"kind":"revoke","keyId":"d2"}"#).unwrap();
        assert_eq!(
            step,
            IdentityStep::Revoke {
                key_id: "d2".into()
            }
        );
        let step: IdentityStep = serde_json::from_str(r#"{"kind":"unlink","keyId":"d2"}"#).unwrap();
        assert_eq!(
            step,
            IdentityStep::Unlink {
                key_id: "d2".into()
            }
        );
        let input: StepInput =
            serde_json::from_str(r#"{"kind":"revoke","passphrase":null,"since":1700000000000}"#)
                .unwrap();
        assert!(matches!(
            input,
            StepInput::Revoke {
                passphrase: None,
                rotate: false,
                since: Some(1_700_000_000_000)
            }
        ));
        let input: StepInput = serde_json::from_str(r#"{"kind":"revoke"}"#).unwrap();
        assert!(matches!(input, StepInput::Revoke { since: None, .. }));
        let input: StepInput =
            serde_json::from_str(r#"{"kind":"unlink","passphrase":"x"}"#).unwrap();
        assert!(matches!(
            input,
            StepInput::Unlink {
                passphrase: Some(_)
            }
        ));
        let screen = serde_json::to_value(Screen::Unlinked {
            key_id: "d2".into(),
            seq: 2,
        })
        .unwrap();
        assert_eq!(
            (screen["screen"].as_str(), screen["keyId"].as_str()),
            (Some("unlinked"), Some("d2"))
        );
        assert_eq!(
            serde_json::to_value(Screen::CheckEmailInBrowser {
                url_opened: false,
                note: None,
                discard: true
            })
            .unwrap(),
            json!({
                "screen": "check-email-in-browser",
                "urlOpened": false,
                "note": null,
                "discard": true
            })
        );
        assert_eq!(
            serde_json::to_value(Screen::EmailCheckTimedOut).unwrap(),
            json!({ "screen": "email-check-timed-out" })
        );
        let input: StepInput = serde_json::from_str(r#"{"kind":"wait-email-check"}"#).unwrap();
        assert!(matches!(input, StepInput::WaitEmailCheck));
        let input: StepInput = serde_json::from_str(r#"{"kind":"open-email-page"}"#).unwrap();
        assert!(matches!(input, StepInput::OpenEmailPage));
        let step: IdentityStep = serde_json::from_str(r#"{"kind":"add-device"}"#).unwrap();
        assert_eq!(step, IdentityStep::AddDevice);
        let step: IdentityStep = serde_json::from_str(r#"{"kind":"retry-send"}"#).unwrap();
        assert_eq!(step, IdentityStep::RetrySend);
        assert_eq!(
            serde_json::to_value(Screen::MasterSent).unwrap()["screen"],
            "master-sent"
        );
        let screen = serde_json::to_value(Screen::ConfirmWords {
            positions: [3, 11],
            error: None,
        })
        .unwrap();
        assert_eq!(screen["screen"], "confirm-words");
        assert_eq!(screen["positions"][1], 11);
        let public = serde_json::to_value(CustodyPublic {
            did: Some("did:scid:coasys:1:Qm".into()),
            holds_master: Some(HoldsMaster { index: Some(0) }),
            unlock: "passphrase",
            blocked: Some(NO_STORE.into()),
            devices: vec![DeviceName {
                key_id: "d1".into(),
                name: "Work laptop".into(),
                kind: DeviceKind::DesktopApp,
                holds_master: Holds::Offered,
            }],
            ended_holders: vec!["d3".into()],
            requests: vec![RequestView {
                id: "r1".into(),
                kind: "send-master".into(),
                by: "d2".into(),
                key_ids: vec![],
                expires: 9,
            }],
            master_waiting: true,
            record_owed: true,
            another_copy: true,
            enc_mismatch: true,
            coasys_host_url: "https://friend.example.org".into(),
            pending: Some("did:scid:coasys:1:Qm".into()),
            unsent: true,
            master_left: true,
        })
        .unwrap();
        assert_eq!(public["pending"], "did:scid:coasys:1:Qm");
        assert_eq!(public["unsent"], true);
        assert_eq!(public["masterLeft"], true);
        assert_eq!(public["anotherCopy"], true);
        assert_eq!(public["coasysHostUrl"], "https://friend.example.org");
        assert_eq!(public["devices"][0]["keyId"], "d1");
        assert_eq!(public["devices"][0]["kind"], "desktop-app");
        assert_eq!(public["devices"][0]["holdsMaster"], "offered");
        assert_eq!(public["requests"][0]["kind"], "send-master");
        assert_eq!(public["requests"][0]["keyIds"], json!([]));
        assert_eq!(public["masterWaiting"], true);
        assert_eq!(public["encMismatch"], true);
        assert_eq!(public["endedHolders"], json!(["d3"]));
        assert_eq!(public["holdsMaster"]["index"], 0);
        assert_eq!(public["blocked"], NO_STORE);
        let screen = serde_json::to_value(Screen::PendingRefused {
            did: "did:scid:coasys:1:Qm".into(),
            message: "refused".into(),
        })
        .unwrap();
        assert_eq!(screen["screen"], "pending-refused");
        let input: StepInput = serde_json::from_str(r#"{"kind":"discard"}"#).unwrap();
        assert!(matches!(input, StepInput::Discard));
    }

    #[test]
    fn an_input_never_prints_what_was_typed() {
        let input: StepInput =
            serde_json::from_str(r#"{"kind":"passphrase","passphrase":"hunter2 hunter2 hunter2"}"#)
                .unwrap();
        assert_eq!(format!("{input:?}"), "passphrase");
        let input: StepInput =
            serde_json::from_str(r#"{"kind":"words","answers":["orbit","lamp"]}"#).unwrap();
        assert!(!format!("{input:?}").contains("orbit"));
    }

    // Every device reads the record, so an unnamed computer is written by what it is: "This
    // computer" on the phone's Devices page named the phone's host as the phone itself.
    #[test]
    fn an_unnamed_computer_is_written_by_what_it_is_never_as_this_computer() {
        assert_eq!(computer_name("macos"), "Mac");
        assert_eq!(computer_name("windows"), "Windows PC");
        assert_eq!(computer_name("linux"), "Linux computer");
        assert_eq!(computer_name("freebsd"), "Computer");
        let entry = this_computer(None, true, Some((0, VaultId([1; 16]))));
        assert_eq!(entry.name, computer_name(std::env::consts::OS));
        assert_ne!(entry.name, "This computer");
        assert_eq!(entry.kind, DeviceKind::DesktopApp);
        assert_eq!(
            this_computer(Some("Studio".into()), false, None).name,
            "Studio"
        );
    }

    #[test]
    fn only_the_last_screens_end_a_step() {
        assert_eq!(Screen::ShowWords { words: vec![] }.outcome(), None);
        assert_eq!(
            Screen::Linked {
                seq: 1,
                master_sent: false,
                note: None,
                bot: false
            }
            .outcome(),
            Some(StepOutcome::Done)
        );
        for done in [
            Screen::Joined {
                did: "did:scid:x".into(),
                key_id: "d2".into(),
            },
            Screen::MasterTaken {
                did: "did:scid:x".into(),
                note: None,
            },
            Screen::RequestAnswered {
                kind: "send-master",
                device: "Phone".into(),
                note: None,
            },
            Screen::Asked {
                key_id: "d2".into(),
                fingerprint: "ABCD EFGH".into(),
                code: "R7K Q2M".into(),
            },
            Screen::Renamed {
                key_id: "d2".into(),
                name: "Desk".into(),
            },
        ] {
            assert_eq!(done.outcome(), Some(StepOutcome::Done), "{done:?}");
        }
        for open in [
            Screen::EnterCode { error: None },
            Screen::CodeSent { expires: 1 },
            Screen::DeviceCode {
                code: "c".into(),
                qr_svg: String::new(),
                expires: 1,
            },
            Screen::DeviceMatch {
                code: "R7K Q2M".into(),
                did: "did:scid:x".into(),
                needs_accept: true,
                accepted: true,
                confirmed: false,
            },
        ] {
            assert_eq!(open.outcome(), None, "{open:?}");
        }
        assert_eq!(
            Screen::Failed {
                message: String::new()
            }
            .outcome(),
            Some(StepOutcome::Failed)
        );
    }

    /// An offer names the store the executor reports it uses; with none, or one it trusts no key
    /// for, the step is refused in the same words the executor's own refusal reads as.
    #[tokio::test]
    async fn a_step_publishes_through_the_store_the_executor_reports_or_is_refused() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        *executor.rpc().store.borrow_mut() =
            json!({ "url": "https://store.network.example", "trusted": true });
        assert_eq!(
            trusted_store(&executor).await,
            Ok("https://store.network.example".to_string())
        );
        let no_store = Screen::Failed {
            message: NO_STORE.into(),
        };
        for store in [
            Value::Null,
            json!({ "url": "https://store.network.example", "trusted": false }),
        ] {
            *executor.rpc().store.borrow_mut() = store;
            assert_eq!(trusted_store(&executor).await, Err(no_store.clone()));
        }
        // An executor that predates `store` has none to report, and is refused the same way.
        assert_eq!(
            ViaExecutor::new(OldExecutor).status().await.unwrap().store,
            None
        );
        assert_eq!(
            trusted_store(&ViaExecutor::new(OldExecutor)).await,
            Err(no_store)
        );
    }

    /// `identity.status` as an executor answered it before it reported its store.
    struct OldExecutor;

    #[async_trait::async_trait(?Send)]
    impl KeyCalls for OldExecutor {}

    #[async_trait::async_trait(?Send)]
    impl ExecutorRpc for OldExecutor {
        fn keys(&self) -> &dyn KeyCalls {
            self
        }

        async fn call(&self, _: &str, _: Value) -> Result<Value, RpcError> {
            Ok(json!({ "did": null, "deviceKey": "z6Mk", "deviceEnc": "z6LS" }))
        }
    }

    /// The first-run screen draws "Make my identity here" disabled from `blocked`: set from the
    /// executor's store, and not set while nothing is known.
    #[tokio::test]
    async fn the_public_state_is_blocked_when_the_executor_has_no_store_it_trusts() {
        let vault = Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::new()),
            PendingIncepts::memory(),
        ));
        let executor = ViaExecutor::new(FakeExecutor::new());
        assert_eq!(public_state_on(Some(&executor), &vault).await.blocked, None);
        for store in [
            Value::Null,
            json!({ "url": "https://store.example", "trusted": false }),
        ] {
            *executor.rpc().store.borrow_mut() = store;
            assert_eq!(
                public_state_on(Some(&executor), &vault).await.blocked,
                Some(NO_STORE.into())
            );
        }
        assert_eq!(
            public_state_on::<FakeExecutor>(None, &vault).await.blocked,
            None
        );
    }

    /// A store that answers everything but a read or a claim of the enc key: a Secret Service
    /// whose collection will not unlock, say.
    struct NoEncKeys(crate::store::MemoryStore);

    const LOCKED_COLLECTION: &str = "Secret Service: the collection would not unlock";

    impl crate::store::SecretStore for NoEncKeys {
        fn kind(&self) -> crate::store::StoreKind {
            self.0.kind()
        }
        fn kind_of(&self, n: &str) -> Result<crate::store::StoreKind, VaultError> {
            self.0.kind_of(n)
        }
        fn put(&self, n: &str, b: &[u8]) -> Result<(), VaultError> {
            self.0.put(n, b)
        }
        fn get(&self, n: &str) -> Result<Option<Vec<u8>>, VaultError> {
            if n.starts_with("coasys.custody.enc/") {
                return Err(VaultError::Unavailable(LOCKED_COLLECTION.into()));
            }
            self.0.get(n)
        }
        fn contains(&self, n: &str) -> Result<bool, VaultError> {
            self.0.contains(n)
        }
        fn delete(&self, n: &str) -> Result<(), VaultError> {
            self.0.delete(n)
        }
        fn claim_public(&self, n: &str, b: &[u8]) -> Result<bool, VaultError> {
            self.0.claim_public(n, b)
        }
        fn claim_secret(
            &self,
            _: &str,
            _: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            Err(VaultError::Unavailable(LOCKED_COLLECTION.into()))
        }
    }

    /// A master key that missed the new device's inbox: the link screen promises another try
    /// only while the push is on the retry list; a push the store refused for good is off it,
    /// so the note sends the person to "Ask for master key" on that device.
    #[test]
    fn the_link_note_promises_a_retry_only_for_a_push_still_listed() {
        let vault = DesktopVault::new(
            Box::new(crate::store::MemoryStore::new()),
            PendingIncepts::memory(),
        );
        let unlocking = vault.unlocking(None);
        unlocking
            .keep_push(&ad4m_identity_client::PendingPush {
                scid: "QmA".into(),
                key_id: "d2".into(),
            })
            .unwrap();
        assert_eq!(
            master_note(&unlocking, "d2"),
            "The master key wasn't sent yet. Send it again in Settings > Devices."
        );
        assert_eq!(
            master_note(&unlocking, "d3"),
            "The master key couldn't be sent. On that device, use Ask for master key."
        );
    }

    /// An executor that answers while the store cannot read this computer's enc key is not
    /// offline: the main window is told why nothing can be done, in a step's own words.
    #[tokio::test]
    async fn a_store_that_cannot_keep_the_enc_key_reaches_the_person_not_offline() {
        let vault = Arc::new(DesktopVault::new(
            Box::new(NoEncKeys(crate::store::MemoryStore::new())),
            PendingIncepts::memory(),
        ));
        let fake = FakeExecutor::new();
        let device_key = Signer::key(&fake.device).as_str().to_string();
        let public = public_state_reached(fake, &device_key, &vault).await;
        let blocked = public.blocked.expect("the person is told");
        assert_eq!(
            blocked,
            "This computer couldn't keep the key that opens your master key: the vault is \
             unavailable: Secret Service: the collection would not unlock"
        );
        // The step's own refusal is the same words.
        assert_eq!(
            with_enc_key(FakeExecutor::new(), &device_key, &vault)
                .await
                .err(),
            Some(blocked.clone())
        );
        // And it crosses to the main window as the reason, where `NO_STORE` does.
        let json = serde_json::to_value(CustodyPublic {
            blocked: Some(blocked.clone()),
            ..public_state_on::<FakeExecutor>(None, &vault).await
        })
        .unwrap();
        assert_eq!(json["blocked"], blocked);

        // A store that keeps it: not blocked, and the executor's state is read.
        let vault = Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::new()),
            PendingIncepts::memory(),
        ));
        let public = public_state_reached(FakeExecutor::new(), &device_key, &vault).await;
        assert_eq!(public.blocked, None);
    }

    #[test]
    fn an_offer_link_becomes_a_qr_code() {
        let svg = qr_svg("https://coasys.id/o#coasys:offer:1:abc");
        assert!(svg.starts_with("<?xml") || svg.starts_with("<svg"));
    }

    #[tokio::test]
    async fn a_step_input_with_no_step_open_is_refused_and_cancel_is_harmless() {
        let vault = Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::new()),
            crate::pending::PendingIncepts::memory(),
        ));
        let handle = spawn(
            vault,
            ExecutorAddress {
                url: "http://127.0.0.1:9".into(),
                credential: Arc::from("x"),
            },
        );
        assert_eq!(
            handle.step(StepInput::WaitClaim).await,
            Err(CustodyError::NoStep)
        );
        handle.cancel().await;
        // No executor answers on port 9: the step stops at once, publishing nothing.
        let screen = handle.start(IdentityStep::Create).await.unwrap();
        assert!(matches!(screen, Screen::Failed { .. }));
        // With no executor there is no identity to report.
        let public = handle.public_state().await.unwrap();
        assert_eq!(
            (
                public.did,
                public.holds_master,
                public.unlock,
                public.blocked
            ),
            (None, None, "passphrase", None)
        );
    }

    /// With no store the executor trusts, making an identity stops before any words are made,
    /// and asks nothing more of the executor than its status.
    #[tokio::test]
    async fn a_create_with_no_trusted_store_is_refused_before_words_are_made() {
        for store in [
            Value::Null,
            json!({ "url": "https://store.example", "trusted": false }),
        ] {
            let executor = ViaExecutor::new(FakeExecutor::new());
            *executor.rpc().store.borrow_mut() = store;
            let vault = Arc::new(DesktopVault::new(
                Box::new(crate::store::MemoryStore::new()),
                PendingIncepts::memory(),
            ));
            let screens =
                run_create_on(&executor, &vault, |_, first| async move { vec![first] }).await;
            assert_eq!(
                screens,
                vec![Screen::Failed {
                    message: NO_STORE.into()
                }]
            );
            assert_eq!(executor.rpc().calls.get(), 1);
            assert_eq!(executor.rpc().publishes.get(), 0);
        }
    }

    /// A store older than this build is said as such, by the state read and by a step, before any
    /// words are made: not as odd refusals mid-flow.
    #[tokio::test]
    async fn an_outdated_store_is_said_before_a_step_starts() {
        let store = json!({
            "url": "https://store.example", "trusted": true, "protocol": 0, "outdated": true
        });
        let executor = ViaExecutor::new(FakeExecutor::new());
        *executor.rpc().store.borrow_mut() = store;
        let vault = Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::new()),
            PendingIncepts::memory(),
        ));
        let public = public_state_on(Some(&executor), &vault).await;
        assert_eq!(public.blocked.as_deref(), Some(OUTDATED_STORE));
        assert!(OUTDATED_STORE.contains("out of date"));
        let screens = run_create_on(&executor, &vault, |_, first| async move { vec![first] }).await;
        assert_eq!(
            screens,
            vec![Screen::Failed {
                message: OUTDATED_STORE.into()
            }]
        );
        assert_eq!(executor.rpc().publishes.get(), 0);
    }

    /// The store a test marks out of date, as `identity.status` reports it.
    fn outdated_store() -> Value {
        json!({ "url": "https://store.example", "trusted": true, "protocol": 0, "outdated": true })
    }

    /// The calls that change the store or what it holds for this computer, which a store that is
    /// out of date is never sent.
    fn writes_to_store(fake: &FakeExecutor) -> Vec<&'static str> {
        [
            "identity.publish",
            "identity.recordPut",
            "identity.postRequest",
            "identity.inboxPut",
            "identity.inboxAck",
            "identity.openOffer",
        ]
        .into_iter()
        .filter(|method| !fake.called(method).is_empty())
        .collect()
    }

    /// Asking for the master key posts a request in the store: not to one that is out of date.
    #[tokio::test]
    async fn asking_for_the_master_key_is_refused_by_an_outdated_store() {
        let executor = linked_executor();
        *executor.rpc().store.borrow_mut() = outdated_store();
        executor
            .rpc()
            .answer("identity.postRequest", json!({ "id": "r1" }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screen = ask_master_on(&executor, &vault).await;
        assert_eq!(
            screen,
            Screen::Failed {
                message: OUTDATED_STORE.into()
            }
        );
        assert!(writes_to_store(executor.rpc()).is_empty());
    }

    /// Removing the master key writes the record and acknowledges the inbox before it forgets the
    /// kept key: nothing is sent to a store that is out of date, and the key stays.
    #[tokio::test]
    async fn removing_the_master_key_is_refused_by_an_outdated_store() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        *executor.rpc().rpc().store.borrow_mut() = outdated_store();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        remove_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        assert_eq!(
            first.await.unwrap().unwrap(),
            Screen::Failed {
                message: OUTDATED_STORE.into()
            }
        );
        assert!(vault.holds(&scid).unwrap());
        assert!(writes_to_store(executor.rpc().rpc()).is_empty());
    }

    /// Taking the master key writes the record and acknowledges the message, and repairing the
    /// mark writes the record: neither starts against a store that is out of date.
    #[tokio::test]
    async fn taking_the_master_key_is_refused_by_an_outdated_store() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        let fake = executor.rpc().rpc();
        // This fake answers a canned status.
        let mut status = fake.canned.borrow()["identity.status"].clone();
        status["store"] = outdated_store();
        fake.answer("identity.status", status);
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        assert_eq!(
            first.await.unwrap().unwrap(),
            Screen::Failed {
                message: OUTDATED_STORE.into()
            }
        );
        assert!(!vault.holds(&scid).unwrap());
        assert!(writes_to_store(fake).is_empty());

        // No master key waits: the repair of the mark is the path, and it is refused the same.
        let executor = linked_executor();
        *executor.rpc().store.borrow_mut() = outdated_store();
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        assert_eq!(
            first.await.unwrap().unwrap(),
            Screen::Failed {
                message: OUTDATED_STORE.into()
            }
        );
        assert!(writes_to_store(executor.rpc()).is_empty());
    }

    /// A rename writes the record, and `holder_of` would finish a pending identity first: neither
    /// is done against a store that is out of date.
    #[tokio::test]
    async fn a_rename_is_refused_by_an_outdated_store() {
        let executor = linked_executor();
        *executor.rpc().store.borrow_mut() = outdated_store();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        rename_on(
            &executor,
            &vault,
            &address,
            &mut rx,
            &mut reply,
            "d1".into(),
        )
        .await;
        assert_eq!(
            first.await.unwrap().unwrap(),
            Screen::Failed {
                message: OUTDATED_STORE.into()
            }
        );
        assert_eq!(executor.rpc().publish_attempts.get(), 0);
        assert!(writes_to_store(executor.rpc()).is_empty());
    }

    /// The state read that runs as the app starts brings keys forward and lists a lost one as not
    /// held, which writes the record: against a store that is out of date it says so and writes
    /// nothing.
    #[tokio::test]
    async fn the_state_read_does_not_refresh_against_an_outdated_store() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let (fake, _) = fake_with(&events, &record);
        fake.keep_puts(&events);
        fake.answer("identity.inboxSealed", json!([]));
        *fake.store.borrow_mut() = outdated_store();
        let enc = ad4m_identity_client::SoftEncKey::new(ad4m_identity_core::X25519Secret::from(
            crate::keylog::tests::D1_ENC_SECRET,
        ));
        let executor =
            ViaExecutor::new(WithEncKey::new(fake, Box::new(enc), Box::new(SystemClock)));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let public = public_state_on(Some(&executor), &vault).await;
        assert_eq!(public.blocked.as_deref(), Some(OUTDATED_STORE));
        assert!(writes_to_store(executor.rpc().rpc()).is_empty());
    }

    /// After a publish (a restore that rotated, then failed to link this computer), a refusal keeps
    /// what to do and drops "Nothing was changed": the rotation is published.
    #[test]
    fn a_refusal_after_a_publish_never_says_nothing_changed() {
        for (code, message) in [
            (409, "already-linked: d1"),
            (409, "conflict: head"),
            (400, "invalid: x"),
        ] {
            let e = ClientError::Rpc(RpcError {
                code,
                message: message.into(),
            });
            let after = after_publish(&e);
            assert!(!after.contains("Nothing "), "{after}");
            assert!(!after.is_empty());
        }
    }

    #[test]
    fn the_executors_no_store_refusal_reads_as_the_same_sentence() {
        let refusal = ClientError::Rpc(RpcError {
            code: 503,
            // As the executor answers it (`IdentityService::refuse_without_store_keys`).
            message: "no-store-keys: identity.storeKeys is not set, so this executor accepts no \
                      head from the identity store and cannot bind an agent to a log; set \
                      identity.storeKeys first"
                .into(),
        });
        let expected = Screen::Failed {
            message: NO_STORE.into(),
        };
        assert_eq!(failed(&refusal), expected);
        assert_eq!(unfinished(&refusal), expected);
        // Not a refusal for good: a build with a key finishes the same identity.
        assert!(ad4m_identity_steps::refused_for_good(&refusal, "did:scid:coasys:1:Qm").is_none());
    }

    #[test]
    fn only_refusals_that_retrying_cannot_fix_count_as_for_good() {
        let rpc = |code, message: &str| {
            ClientError::Rpc(RpcError {
                code,
                message: message.into(),
            })
        };
        let did = "did:scid:coasys:1:Qm";
        for transient in [
            rpc(503, "unavailable: the store did not answer"),
            rpc(429, "rate-limited: Ip, retry after 30 s"),
            rpc(502, "bad-head-signature: the store's head is not signed"),
            ClientError::Vault(VaultError::Unavailable("locked".into())),
        ] {
            assert!(
                ad4m_identity_steps::refused_for_good(&transient, did).is_none(),
                "{transient:?}"
            );
        }
        let key =
            ad4m_identity_steps::refused_for_good(&rpc(409, "key-taken: z6Mk sits in a log"), did)
                .unwrap();
        assert!(key.key_taken);
        for permanent in [
            rpc(409, "conflict: the store's head is seq 3 (h)"),
            rpc(400, "invalid: bad proof"),
            rpc(403, "forbidden: \"signer\""),
        ] {
            let refused = ad4m_identity_steps::refused_for_good(&permanent, did).unwrap();
            assert!(
                !refused.key_taken && refused.message.contains(did),
                "{}",
                refused.message
            );
        }
    }

    #[tokio::test]
    async fn a_pending_incept_this_computer_can_never_publish_is_forgotten() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor.rpc().refuse_publish.set(true);
        let _ = confirmed(31)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();

        // Meanwhile this computer came to speak for another identity.
        *executor.rpc().held.borrow_mut() = Some("QmAnotherIdentity".into());
        assert!(finish_pending(&executor, &vault, None)
            .await
            .unwrap()
            .is_none());
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert_eq!(executor.rpc().publishes.get(), 0);
        // Only the incept is forgotten: the master key stays where it rests.
        assert!(vault.holds(&scid).unwrap());
    }

    #[tokio::test]
    async fn a_remembered_refusal_does_not_keep_an_incept_this_computer_can_never_publish() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor.rpc().refuse_publish.set(true);
        let _ = confirmed(35)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        *executor.rpc().refuse_for_good.borrow_mut() =
            Some((409, "conflict: the store's head is seq 2 (h)".into()));
        let first = finish_pending(&executor, &vault, None).await;
        assert!(matches!(first, Err(PublishError::Refused(_))), "{first:?}");
        let tried = executor.rpc().publish_attempts.get();

        // Then this computer came to speak for another identity: the refusal is moot.
        *executor.rpc().held.borrow_mut() = Some("QmAnotherIdentity".into());
        assert!(finish_pending(&executor, &vault, None)
            .await
            .unwrap()
            .is_none());
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert_eq!(vault.publishing().refusal_of(&scid), None);
        assert_eq!(executor.rpc().publish_attempts.get(), tried);
    }

    #[tokio::test]
    async fn a_pending_incept_the_store_refused_for_good_can_be_discarded_for_new_words() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        *executor.rpc().refuse_for_good.borrow_mut() =
            Some((409, "conflict: the store's head is seq 2 (h)".into()));
        let _ = confirmed(32)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        let did = did_of(&scid);

        let screens = run_create_on(&executor, &vault, |window, first| async move {
            let mut seen = vec![first];
            seen.push(window.step(StepInput::Discard).await);
            seen
        })
        .await;
        let Screen::PendingRefused {
            did: refused,
            message,
        } = &screens[0]
        else {
            panic!("{screens:?}");
        };
        assert_eq!(*refused, did);
        assert!(message.contains("different version"), "{message}");
        // Discarded: the create goes on to new words, and nothing is pending.
        assert!(
            matches!(&screens[1], Screen::ShowWords { words } if words.len() == 12),
            "{screens:?}"
        );
        assert!(vault.pending_incepts().unwrap().is_empty());
    }

    #[tokio::test]
    async fn a_refusal_for_good_is_not_discarded_unless_asked() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        *executor.rpc().refuse_for_good.borrow_mut() =
            Some((409, "key-taken: z6Mk sits in a log".into()));
        let _ = confirmed(33)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;

        // Cancelled on the refusal screen: the incept is still kept.
        let screens = run_create_on(&executor, &vault, |_, first| async move { vec![first] }).await;
        assert!(matches!(&screens[0], Screen::PendingRefused { .. }));
        assert_eq!(vault.pending_incepts().unwrap().len(), 1);

        // Discarded where the key is taken: no new words, since they would be refused the same way.
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            vec![first, window.step(StepInput::Discard).await]
        })
        .await;
        let Screen::Failed { message } = &screens[1] else {
            panic!("{screens:?}");
        };
        assert!(
            message.contains("discarded") && message.contains("another identity"),
            "{message}"
        );
        assert!(vault.pending_incepts().unwrap().is_empty());
    }

    #[tokio::test]
    async fn an_incept_the_store_refused_for_good_is_not_published_again_by_each_read() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor.rpc().refuse_publish.set(true);
        let _ = confirmed(34)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        *executor.rpc().refuse_for_good.borrow_mut() =
            Some((409, "conflict: the store's head is seq 2 (h)".into()));
        let before = executor.rpc().publish_attempts.get();

        // The first finish asks the store and is refused for good.
        let first = finish_pending(&executor, &vault, None).await;
        assert!(matches!(first, Err(PublishError::Refused(_))), "{first:?}");
        assert_eq!(executor.rpc().publish_attempts.get(), before + 1);

        // Neither a step nor any number of state reads publish it again.
        let again = finish_pending(&executor, &vault, None).await;
        assert!(matches!(again, Err(PublishError::Refused(_))), "{again:?}");
        for _ in 0..3 {
            let public = public_state_on(Some(&executor), &vault).await;
            assert_eq!(public.pending.as_deref(), Some(did_of(&scid).as_str()));
        }
        assert_eq!(executor.rpc().publish_attempts.get(), before + 1);

        // Discarded, it is forgotten: nothing is pending and the executor is asked nothing.
        vault.forget_pending(&scid).unwrap();
        vault.publishing().forget(&scid);
        assert!(finish_pending(&executor, &vault, None)
            .await
            .unwrap()
            .is_none());
        assert_eq!(executor.rpc().publish_attempts.get(), before + 1);
    }

    /// A co-signed-shape incept of fixed words listing another executor's device key: what another
    /// account on this computer keeps in the shared custody folder.
    fn foreign_incept(entropy: u8) -> Event {
        use ad4m_identity_core::build::incept_human;
        use ad4m_identity_core::{DeviceKey, KeyLife};
        let seed = words::seed(&words::from_entropy(&[entropy; 16]));
        let master = words::master_key(&seed, 0).unwrap();
        let (next, _) = words::next_commitment(&seed, 1).unwrap();
        let device = DeviceKey {
            id: "d1".into(),
            sign: Signer::key(&KeySigner::new(&[7u8; 32], 0)),
            enc: ad4m_identity_core::encode_x25519_multikey(&[8u8; 32]),
            life: KeyLife::Standing,
        };
        incept_human(&master, next, vec![device]).unwrap()
    }

    /// A create retried after its first publish failed finishes the kept incept. It writes no
    /// record, so the screen says the device list is owed while the receipt stays, and says
    /// nothing once the receipt is gone.
    #[tokio::test]
    async fn a_resumed_create_says_the_device_list_is_owed_only_while_it_is() {
        for (entropy, owed) in [(35u8, true), (36u8, false)] {
            let dir = tempfile::tempdir().unwrap();
            let executor = ViaExecutor::new(FakeExecutor::new());
            let vault = open_vault(dir.path());
            executor.rpc().refuse_publish.set(true);
            let _ = confirmed(entropy)
                .finish(
                    &executor,
                    &vault.unlocking(pass()),
                    this_computer(None, true, Some((0, VaultId([1; 16])))),
                    &CLOCK,
                    &RANDOM,
                )
                .await;
            let incept = vault.pending_incepts().unwrap().remove(0);
            let Op::Incept { add, .. } = &incept.op else {
                panic!("not an incept");
            };
            let key_id = add[0].id.clone();
            if !owed {
                let kept = vault
                    .unprompted()
                    .custody_note(&incept.scid, &key_id)
                    .unwrap()
                    .expect("the create kept a receipt");
                assert!(vault
                    .unprompted()
                    .swap_custody_note(&incept.scid, &key_id, Some(&kept), None)
                    .unwrap());
            }

            let screens =
                run_create_on(&executor, &vault, |_, first| async move { vec![first] }).await;
            let Screen::IdentityReady { note, .. } = &screens[0] else {
                panic!("{screens:?}");
            };
            let expected = owed.then(|| MAKE_NOT_LISTED.to_string());
            assert_eq!(*note, expected, "owed: {owed}");
        }
    }

    /// A make whose record write fails still makes the identity, says the device list was not
    /// saved, and leaves the mark owed apart from "Accept master key".
    #[tokio::test]
    async fn a_make_whose_record_write_failed_says_so_and_owes_the_mark() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor
            .rpc()
            .refuse("identity.recordPut", 503, "the store is not answering");
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            vec![write_down(&window, first).await]
        })
        .await;
        let Screen::IdentityReady { note, .. } = &screens[0] else {
            panic!("{screens:?}");
        };
        assert_eq!(note.as_deref(), Some(MAKE_NOT_LISTED));
        let wire = serde_json::to_value(&screens[0]).unwrap();
        assert_eq!(wire["note"], MAKE_NOT_LISTED);
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(public.record_owed, "the mark is owed");
        assert!(!public.master_waiting, "no master key was sent");
    }

    #[tokio::test]
    async fn another_accounts_pending_incept_is_neither_finished_nor_reported() {
        let dir = tempfile::tempdir().unwrap();
        let foreign = foreign_incept(34);
        PendingIncepts::file(dir.path()).keep(&foreign).unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());

        // Not this executor's to publish.
        assert!(finish_pending(&executor, &vault, None)
            .await
            .unwrap()
            .is_none());
        assert_eq!(executor.rpc().publishes.get(), 0);
        assert_eq!(vault.pending_incepts().unwrap(), vec![foreign.clone()]);

        // A create here goes on to words, and a failure before custody is not reported as an
        // identity made here and still being finished.
        executor.rpc().refuse_cosign.set(true);
        let screens = run_create_on(&executor, &vault, |window, first| async move {
            vec![write_down(&window, first).await]
        })
        .await;
        let Screen::Failed { message } = &screens[0] else {
            panic!("{screens:?}");
        };
        assert!(!message.contains("made on this computer"), "{message}");
        assert_eq!(vault.pending_incepts().unwrap(), vec![foreign]);
    }

    /// The identity window's side of a step, sending inputs to the flow as the app does.
    struct Window {
        tx: mpsc::UnboundedSender<Request>,
    }

    impl Window {
        async fn step(&self, input: StepInput) -> Screen {
            let (tx, rx) = oneshot::channel();
            self.tx.send(Request::Step(input, tx)).unwrap();
            rx.await.unwrap().unwrap()
        }
    }

    /// Runs [`create_on`] against `executor`, with `window` driving it from its first screen.
    /// The step ends when the driver returns (the window closes).
    async fn run_create_on<F, Fut>(
        executor: &ViaExecutor<FakeExecutor>,
        vault: &Arc<DesktopVault>,
        window: F,
    ) -> Vec<Screen>
    where
        F: FnOnce(Window, Screen) -> Fut,
        Fut: std::future::Future<Output = Vec<Screen>>,
    {
        let address = ExecutorAddress {
            url: "http://127.0.0.1:9".into(),
            credential: Arc::from("x"),
        };
        let (tx, mut rx) = mpsc::unbounded_channel();
        let (first_tx, first_rx) = oneshot::channel();
        let mut reply = Some(first_tx);
        let ((), screens) = tokio::join!(
            create_on(executor, vault, &address, &mut rx, &mut reply),
            async move {
                let first = first_rx.await.unwrap().unwrap();
                window(Window { tx }, first).await
            }
        );
        screens
    }

    /// From the words to the passphrase, as a person does it: the screen after the passphrase.
    async fn write_down(window: &Window, first: Screen) -> Screen {
        let Screen::ShowWords { words } = first else {
            panic!("{first:?}");
        };
        let Screen::ConfirmWords { positions, .. } = window.step(StepInput::WordsWritten).await
        else {
            panic!("expected the confirm screen");
        };
        let answers = [
            words[positions[0] - 1].clone().into(),
            words[positions[1] - 1].clone().into(),
        ];
        let next = window.step(StepInput::Words { answers }).await;
        assert!(matches!(next, Screen::SetPassphrase { .. }), "{next:?}");
        window
            .step(StepInput::Passphrase {
                passphrase: PASSPHRASE.into(),
                confirm: Some(PASSPHRASE.into()),
            })
            .await
    }

    type FirstScreen = oneshot::Receiver<Result<Screen, CustodyError>>;

    /// A step's channels as the app opens them: an address no executor answers on (each test hands
    /// the flow its fake executor), the flow's ends, the window, and the first screen's slot.
    fn opened() -> (ExecutorAddress, Rx, Reply, Window, FirstScreen) {
        let (tx, rx) = mpsc::unbounded_channel();
        let (first_tx, first_rx) = oneshot::channel();
        let address = ExecutorAddress {
            url: "http://127.0.0.1:9".into(),
            credential: Arc::from("x"),
        };
        (address, rx, Some(first_tx), Window { tx }, first_rx)
    }

    fn memory_vault(kind: crate::store::StoreKind) -> Arc<DesktopVault> {
        Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::as_kind(kind)),
            PendingIncepts::memory(),
        ))
    }

    /// [`show_code_on`] on its own, without the service around it: its state reads its own, every
    /// one answered once the flow ends.
    async fn show_code_alone(
        executor: &ViaExecutor<FakeExecutor>,
        events: broadcast::Receiver<Value>,
        vault: &Arc<DesktopVault>,
        address: &ExecutorAddress,
        rx: &mut Rx,
        reply: &mut Reply,
    ) {
        let mut reads = StateReads::new(vault, address);
        show_code_on(executor, events, &mut reads, rx, reply).await;
        reads.finish().await;
    }

    /// A SCID `ad4m_identity_core::scid_of` reads: a sha2-256 multihash.
    const LINKED_SCID: &str = "QmYwAPJzv5CZsnA625s3Xf2nemtYgPpHdWEz79ojWnPbdG";

    /// An executor that speaks for an identity (`did_of(LINKED_SCID)`, this computer `d1`) whose
    /// master key this vault does not hold: a linked device.
    fn linked_executor() -> ViaExecutor<FakeExecutor> {
        let executor = ViaExecutor::new(FakeExecutor::new());
        *executor.rpc().held.borrow_mut() = Some(LINKED_SCID.into());
        executor
    }

    /// The device `d2` of `keylog::tests::log_with_d2_enc`'s identity, which may keep the master
    /// key, its executor behind the custody enc adapter as [`connect`] puts it. The log lists `d2`
    /// with `listed` (this vault's custody enc key when `None`), and the executor's sealed inbox
    /// holds master #0 sealed to that key, as `m1`. Answers the identity's SCID.
    fn joined_executor(
        vault: &Arc<DesktopVault>,
        listed: Option<String>,
    ) -> (ViaExecutor<WithEncKey<FakeExecutor>>, String) {
        use ad4m_identity_client::EncKey;
        let device_key = Signer::key(&KeySigner::new(&[4u8; 32], 0))
            .as_str()
            .to_string();
        let custody = CustodyEncKey::for_device(vault.shared_store(), &device_key).unwrap();
        let enc = listed.unwrap_or_else(|| custody.enc().as_str().to_string());
        let (fake, scid) = joined_fake(enc);
        let adapter = WithEncKey::new(fake, Box::new(custody), Box::new(SystemClock));
        (ViaExecutor::new(adapter), scid)
    }

    /// [`joined_executor`]'s executor itself, the log listing `d2` with `enc`.
    fn joined_fake(enc: String) -> (FakeExecutor, String) {
        let d2 = KeySigner::new(&[4u8; 32], 0);
        let device_key = Signer::key(&d2);
        let (events, _) = crate::keylog::tests::log_with_d2_enc(true, enc.clone());
        let scid = events[0].scid.clone();
        let fake = FakeExecutor {
            device: d2,
            ..FakeExecutor::new()
        };
        fake.answer(
            "identity.status",
            json!({
                "did": did_of(&scid),
                "deviceKey": device_key,
                // The executor's wallet key: the adapter answers the custody enc key instead.
                "deviceEnc": ad4m_identity_core::encode_x25519_multikey(&[6u8; 32]),
                "keyId": "d2",
                "revoked": null,
                "head": null,
                "fork": null,
                "store": { "url": "https://store.example", "trusted": true },
            }),
        );
        fake.answer("identity.log", log_answer(&events));
        fake.answer("identity.inboxSealed", sealed_master(&events, &enc, 0));
        // An acknowledged message is gone from the store.
        fake.answer("identity.inboxAck", json!({}));
        fake.answer_after("identity.inboxAck", "identity.inboxSealed", json!([]));
        (fake, scid)
    }

    /// A sealed inbox holding master #`index` of the words of `log_with_d2`, as `m1`, sealed to
    /// `d2`'s `enc` key and signed by that master: #0 at the incept, a later one at the head of
    /// `events`.
    fn sealed_master(events: &[Event], enc: &str, index: u32) -> Value {
        use ad4m_identity_core::inbox::{seal, sign_payload, InboxAddress, InboxBody};
        use ad4m_identity_core::link::SignedBy;
        let chain = ad4m_identity_core::fold(events).unwrap();
        let scid = events[0].scid.clone();
        let master =
            words::master_key(&words::seed(&words::from_entropy(&[41u8; 16])), index).unwrap();
        let kel_seq = match index {
            0 => 0,
            _ => events.last().unwrap().seq,
        };
        let payload = sign_payload(
            Signer::key(&KeySigner::new(&[4u8; 32], 0)),
            InboxBody::Master {
                did: did_of(&scid),
                index,
                secret: bs58::encode(master.to_bytes()).into_string().into(),
            },
            CLOCK.now(),
            SignedBy {
                key_id: format!("m{index}").as_str().into(),
                kel_seq,
                kel_hash: chain.hash_at(kel_seq).unwrap().clone(),
            },
            &master,
        )
        .unwrap();
        let address = InboxAddress::Joined {
            scid: scid.clone(),
            key_id: "d2".into(),
        };
        let sealed = seal(
            &ad4m_identity_core::Multikey::from(enc),
            &address,
            None,
            &payload,
            &mut rand_core::OsRng,
        )
        .unwrap();
        json!([{
            "id": "m1", "sealed": sealed, "scid": scid, "keyId": "d2",
            "storedAt": 0, "expires": CLOCK.now() + 300,
        }])
    }

    /// Gives [`joined_executor`]'s identity a private record that lists `d2`, keeping no master
    /// key yet, as the holder that linked it wrote it.
    fn list_d2(executor: &ViaExecutor<WithEncKey<FakeExecutor>>) {
        list_d2_as(executor, named("Laptop"));
    }

    /// [`list_d2`] with `d2` listed as `entry`.
    fn list_d2_as(executor: &ViaExecutor<WithEncKey<FakeExecutor>>, entry: DeviceEntry) {
        let fake = executor.rpc().rpc();
        fake.stores_records.set(true);
        // The executor signs this computer's holder fact, which the record write carries.
        *fake.held.borrow_mut() = Some(
            fake.canned.borrow()["identity.log"]["events"][0]["scid"]
                .as_str()
                .unwrap()
                .to_string(),
        );
        let log = fake.canned.borrow()["identity.log"]["events"].clone();
        let events: Vec<Event> = log
            .as_array()
            .unwrap()
            .iter()
            .map(|e| Event::from_json(e).unwrap())
            .collect();
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d2".into(), entry);
        // `d1` signs the envelope, as in [`executor_with`].
        let d1 = KeySigner::new(&[2u8; 32], 0);
        let sealed =
            ad4m_identity_core::record::seal_record(&chain, 1, &record, None, &d1, &mut Fixed(7))
                .unwrap();
        let receipt = ad4m_identity_core::record::sign_receipt(
            &events[0].scid,
            &sealed,
            &chain.head(),
            CLOCK.now(),
            &KeySigner::new(&[9u8; 32], 0),
        )
        .unwrap();
        fake.answer(
            "identity.record",
            json!({ "record": sealed, "receipt": receipt }),
        );
    }

    /// The record write that says this computer keeps the master key fails: the key is kept, the
    /// person is told the device list lags, and the message stays for the next take, which writes
    /// the record and only then acknowledges it.
    #[tokio::test]
    async fn a_take_whose_record_write_failed_keeps_the_message_until_a_later_take_writes_it() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        let fake = executor.rpc().rpc();
        fake.refuse("identity.recordPut", 503, "the store is down");

        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: Some(note), .. } if note == TAKEN_NOT_LISTED),
            "{screen:?}"
        );
        assert!(vault.holds(&scid).unwrap());
        assert!(fake.called("identity.inboxAck").is_empty());

        fake.refusals.borrow_mut().remove("identity.recordPut");
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: None, .. }),
            "{screen:?}"
        );
        assert_eq!(fake.called("identity.recordPut").len(), 2);
        assert_eq!(
            fake.called("identity.inboxAck"),
            vec![json!({ "id": "m1" })]
        );
    }

    #[tokio::test]
    async fn a_new_device_shows_its_code_and_follows_the_link_to_the_end() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        let expires = CLOCK.now() + 300;
        let did = "did:scid:coasys:1:Qm";
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "sign": "z6Mk", "enc": "z6LS", "device": "coasys:device:1:abc", "expires": expires }),
        );
        executor.rpc().answer(
            "identity.joinStatus",
            json!({ "state": "spent", "did": did, "keyId": "d2", "seq": 1 }),
        );
        let (events_tx, events) = broadcast::channel(8);
        // Another topic's event first: the step waits past it for the ticket.
        events_tx.send(json!({ "type": "inbox-message" })).unwrap();
        events_tx
            .send(json!({ "type": "link-ticket", "did": did, "offerId": "o1", "matchCode": "R7K Q2M" }))
            .unwrap();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async move {
                let first = first.await.unwrap().unwrap();
                let matched = window.step(StepInput::WaitLink).await;
                let joined = window.step(StepInput::WaitJoin).await;
                vec![first, matched, joined]
            }
        );
        let Screen::DeviceCode {
            code,
            qr_svg,
            expires: shown,
        } = &screens[0]
        else {
            panic!("{screens:?}")
        };
        assert_eq!(code, "coasys:device:1:abc");
        assert!(qr_svg.contains("<svg"));
        assert_eq!(*shown, expires);
        assert!(
            matches!(
                &screens[1],
                Screen::DeviceMatch { code, did: d, needs_accept: false, accepted: false, confirmed: false }
                    if code == "R7K Q2M" && d == did
            ),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::Joined { did: d, key_id } if d == did && key_id == "d2"),
            "{screens:?}"
        );
        assert_eq!(
            executor.rpc().called("identity.joinStatus"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    #[tokio::test]
    async fn a_link_that_ends_unconfirmed_says_so_on_the_new_device() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "expired" }));
        let (events_tx, events) = broadcast::channel(8);
        events_tx
            .send(json!({ "type": "link-ticket", "did": "did:scid:x", "offerId": "o1", "matchCode": "AAA BBB" }))
            .unwrap();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), last) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async move {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                window.step(StepInput::WaitJoin).await
            }
        );
        assert!(
            matches!(&last, Screen::Failed { message } if message.contains("wasn't confirmed")),
            "{last:?}"
        );
    }

    /// A new device whose executor claims offer `o1` of `did:scid:x` at once, its `link-ticket`
    /// carrying `needsAccept` when given.
    fn claiming_device(
        needs_accept: Option<bool>,
    ) -> (ViaExecutor<FakeExecutor>, broadcast::Receiver<Value>) {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        let mut ticket = json!({ "type": "link-ticket", "did": "did:scid:x", "offerId": "o1", "matchCode": "AAA BBB" });
        if let Some(needs) = needs_accept {
            ticket["needsAccept"] = json!(needs);
        }
        let (events_tx, events) = broadcast::channel(8);
        events_tx.send(ticket).unwrap();
        (executor, events)
    }

    fn device_match(needs_accept: bool, accepted: bool, confirmed: bool) -> Screen {
        Screen::DeviceMatch {
            code: "AAA BBB".into(),
            did: "did:scid:x".into(),
            needs_accept,
            accepted,
            confirmed,
        }
    }

    /// A first run: the holder confirms before the person accepts here. The window keeps asking
    /// until they do, and the accept lets this computer join at once.
    #[tokio::test]
    async fn a_first_run_device_joins_only_once_the_person_accepts_the_identity() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "awaiting-accept" }));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor.rpc().answer_after(
            "identity.acceptJoin",
            "identity.joinStatus",
            json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                let matched = window.step(StepInput::WaitLink).await;
                // The holder confirmed: the window still asks, and waits again.
                let confirmed = window.step(StepInput::WaitJoin).await;
                let (waiting, joined) = tokio::join!(
                    window.step(StepInput::WaitJoin),
                    window.step(StepInput::Accept)
                );
                vec![matched, confirmed, waiting, joined]
            }
        );
        assert_eq!(screens[0], device_match(true, false, false));
        assert_eq!(screens[1], device_match(true, false, true));
        // The wait the window had out answers with the accept; the accept follows to the end.
        assert_eq!(screens[2], device_match(true, true, true));
        assert!(
            matches!(&screens[3], Screen::Joined { did, key_id } if did == "did:scid:x" && key_id == "d2"),
            "{screens:?}"
        );
        assert_eq!(
            executor.rpc().called("identity.acceptJoin"),
            vec![json!({ "offerId": "o1" })]
        );
        assert!(executor.rpc().called("identity.cancelJoin").is_empty());
    }

    /// Accepted before the holder confirms: the accept itself waits for the join.
    #[tokio::test]
    async fn an_accept_before_the_holder_confirms_waits_for_the_join() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor.rpc().answer(
            "identity.joinStatus",
            json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), joined) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                window.step(StepInput::Accept).await
            }
        );
        assert!(matches!(&joined, Screen::Joined { .. }), "{joined:?}");
        let calls: Vec<String> = executor
            .rpc()
            .seen
            .borrow()
            .iter()
            .map(|(m, _)| m.clone())
            .filter(|m| m.ends_with("Join") || m.ends_with("joinStatus"))
            .collect();
        assert_eq!(calls, ["identity.acceptJoin", "identity.joinStatus"]);
    }

    /// An executor that waits for an accept the `link-ticket` did not announce: the window asks.
    #[tokio::test]
    async fn a_claim_that_awaits_an_accept_asks_for_it_whatever_the_ticket_said() {
        let (executor, events) = claiming_device(None);
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "awaiting-accept" }));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (_, screens) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(5),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            async {
                first.await.unwrap().unwrap();
                let matched = window.step(StepInput::WaitLink).await;
                let asked = window.step(StepInput::WaitJoin).await;
                // Answered without a join: a wait for the step's end is refused.
                let (tx, refused) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitLink, tx))
                    .unwrap();
                let refused = refused.await.unwrap();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                (matched, asked, refused, cancelled)
            }
        );
        assert_eq!(screens.0, device_match(false, false, false));
        assert_eq!(screens.1, device_match(true, false, true));
        assert!(matches!(screens.2, Err(CustodyError::WrongInput)));
        // Cancelled between waits: the claim ends with it, and only then is the cancel answered.
        assert_eq!(screens.3, None);
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// Cancel while the device waits ends the step and the executor's claim.
    #[tokio::test]
    async fn cancelling_a_claimed_link_ends_the_claim() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), waited) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (cancelled.await.unwrap(), waited.await.unwrap())
            }
        );
        let (cancelled, waited) = waited;
        // Confirmed by the executor: the window may close.
        assert_eq!(cancelled, None);
        assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        assert!(executor.rpc().called("identity.acceptJoin").is_empty());
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// An accept the executor refuses (the offer is gone) ends the step, saying so.
    #[tokio::test]
    async fn an_accept_of_an_offer_the_executor_no_longer_knows_says_so() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (waiting, accepted)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                tokio::join!(
                    window.step(StepInput::WaitJoin),
                    window.step(StepInput::Accept)
                )
            }
        );
        // The fake answers an unknown method 404, as the executor answers an unknown offer.
        for screen in [&waiting, &accepted] {
            assert!(
                matches!(screen, Screen::Failed { message } if message.contains("has closed")),
                "{screen:?}"
            );
        }
    }

    /// An accept the executor does not answer leaves the window able to cancel: the cancel ends
    /// the executor's claim and is answered, and the accept with it, without waiting on the accept.
    #[tokio::test]
    async fn a_cancel_while_the_accept_stalls_ends_the_claim() {
        tokio::time::pause();
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_secs(3600));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(7200),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(7200), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let asked = tokio::time::Instant::now();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                (asked.elapsed(), cancelled, accepted.await.unwrap())
            })
        );
        let (took, cancelled, accepted) = answered.expect("the cancel was answered");
        assert!(took < CANCEL_WAIT, "{took:?}");
        assert_eq!(cancelled, None);
        assert!(
            matches!(accepted, Err(CustodyError::NoStep)),
            "{accepted:?}"
        );
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// The same, for an accept sent while a wait for the join is out: the cancel answers both.
    #[tokio::test]
    async fn a_cancel_while_an_accept_beside_a_wait_stalls_answers_both() {
        tokio::time::pause();
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_secs(3600));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(7200),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(7200), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let asked = tokio::time::Instant::now();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                (
                    asked.elapsed(),
                    cancelled,
                    waited.await.unwrap(),
                    accepted.await.unwrap(),
                )
            })
        );
        let (took, cancelled, waited, accepted) = answered.expect("the cancel was answered");
        assert!(took < CANCEL_WAIT, "{took:?}");
        assert_eq!(cancelled, None);
        assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        assert!(
            matches!(accepted, Err(CustodyError::NoStep)),
            "{accepted:?}"
        );
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// An accept that never answers ends with the claim's deadline, saying the link closed.
    #[tokio::test]
    async fn an_accept_that_stalls_ends_at_the_claims_deadline() {
        tokio::time::pause();
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_secs(100_000));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let asked = tokio::time::Instant::now();
        let ((), accepted) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                window.step(StepInput::Accept).await
            }
        );
        let took = asked.elapsed();
        assert!(
            took <= Duration::from_secs(OFFER_TTL_S + CONFIRM_GRACE_S + 1),
            "{took:?}"
        );
        assert!(
            matches!(&accepted, Screen::Failed { message } if message.contains("didn't confirm in time")),
            "{accepted:?}"
        );
    }

    /// The main window asking for the state while a cancel waits on the executor does not hold
    /// the cancel: one whose executor connection stalls is answered once the cancel was.
    #[tokio::test]
    async fn a_state_request_during_a_cancel_does_not_hold_the_cancel() {
        // Accepts connections and never answers the WebSocket handshake.
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", stalled.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        // On the real clock: the stalled handshake is real I/O, which a paused clock does not
        // advance past.
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        executor
            .rpc()
            .delay("identity.cancelJoin", Duration::from_millis(200));
        let claim = Claim {
            offer_id: "o1".into(),
            did: "did:scid:x".into(),
            code: "AAA BBB".into(),
            needs_accept: true,
            deadline: CLOCK.now() + 300,
            accepted: false,
            confirmed: false,
        };
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (tx, mut rx) = mpsc::unbounded_channel();
        let (waiting_tx, waiting) = oneshot::channel();
        let mut reply: Reply = Some(waiting_tx);
        let (public_tx, _public) = oneshot::channel();
        tx.send(Request::Public(public_tx)).unwrap();
        let mut reads = StateReads::new(&vault, &address);
        // The state request is answered after the cancel, so the step itself is cut off here.
        let (_, waited) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                cancel_claim(
                    &executor,
                    "coasys:device:1:abc",
                    Some(&claim),
                    Cancelled::default(),
                    &mut reads,
                    &mut rx,
                    &mut reply,
                )
            ),
            tokio::time::timeout(Duration::from_secs(2), waiting)
        );
        let waited = waited
            .expect("the cancel was answered while the state request stalled")
            .unwrap();
        assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        drop(stalled);
    }

    /// The main window asking for the state while an accept is out does not hold a cancel that
    /// follows: the state, whose executor connection stalls here as an unlock prompt would, is
    /// answered once the accept or the cancel ended. `beside_wait`: the accept arrived beside a
    /// wait for the join (`follow_claim`), else straight after the code.
    async fn a_state_request_during_an_accept_does_not_hold_a_cancel(beside_wait: bool) {
        // Accepts connections and never answers the WebSocket handshake; on the real clock, as
        // the stalled handshake is real I/O.
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", stalled.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_secs(3600));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let waited = beside_wait.then(|| {
                    let (tx, waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitJoin, tx))
                        .unwrap();
                    waited
                });
                let (tx, accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, _public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                tokio::time::sleep(Duration::from_millis(20)).await;
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                let waited = match waited {
                    Some(waited) => Some(waited.await.unwrap()),
                    None => None,
                };
                (cancelled, accepted.await.unwrap(), waited)
            })
        );
        let (cancelled, accepted, waited) =
            answered.expect("the cancel was answered while the state request stalled");
        assert_eq!(cancelled, None);
        assert!(
            matches!(accepted, Err(CustodyError::NoStep)),
            "{accepted:?}"
        );
        if let Some(waited) = waited {
            assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        }
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
        drop(stalled);
    }

    #[tokio::test]
    async fn a_state_request_during_an_accept_does_not_hold_the_cancel() {
        a_state_request_during_an_accept_does_not_hold_a_cancel(false).await;
    }

    #[tokio::test]
    async fn a_state_request_during_an_accept_beside_a_wait_does_not_hold_the_cancel() {
        a_state_request_during_an_accept_does_not_hold_a_cancel(true).await;
    }

    /// A state request put off while an accept was out is answered once the accept is, on both
    /// paths to the accept.
    async fn a_state_request_during_an_accept_is_answered_after_it(beside_wait: bool) {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_millis(200));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        // No executor answers on this address: the state is read without one, at once.
        let (address, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let _waited = beside_wait.then(|| {
                    let (tx, waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitJoin, tx))
                        .unwrap();
                    waited
                });
                let (tx, _accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                let public = public.await;
                // Closed: the flow ends with the window.
                drop(window);
                public
            })
        );
        let public = answered.expect("the state request was answered");
        assert!(public.is_ok(), "the state request was dropped unanswered");
        assert_eq!(executor.rpc().called("identity.acceptJoin").len(), 1);
    }

    #[tokio::test]
    async fn a_state_request_during_an_accept_is_answered_after_the_accept() {
        a_state_request_during_an_accept_is_answered_after_it(false).await;
    }

    #[tokio::test]
    async fn a_state_request_during_an_accept_beside_a_wait_is_answered_after_the_accept() {
        a_state_request_during_an_accept_is_answered_after_it(true).await;
    }

    /// A cancel that arrives with the `link-ticket` already in ends the claim the ticket made:
    /// left unclaimed here, a holder's confirm of a claim that needs no accept would still join
    /// this computer after its window closed. Repeated, as which of the two is seen first was
    /// left to chance.
    #[tokio::test]
    async fn a_cancel_beside_a_ticket_ends_the_claim_the_ticket_made() {
        for _ in 0..32 {
            let (executor, events) = claiming_device(Some(false));
            executor
                .rpc()
                .answer("identity.cancelJoin", json!({ "cancelled": true }));
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), cancelled) = tokio::join!(
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
                async {
                    first.await.unwrap().unwrap();
                    let (tx, _waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitLink, tx))
                        .unwrap();
                    let (tx, cancelled) = oneshot::channel();
                    window.tx.send(Request::Cancel(tx)).unwrap();
                    cancelled.await.unwrap()
                }
            );
            assert_eq!(cancelled, None);
            assert_eq!(
                executor.rpc().called("identity.cancelJoin"),
                vec![json!({ "offerId": "o1" })]
            );
        }
    }

    /// A cancel sent before the window waits for the ticket, with the ticket already in, ends the
    /// claim the ticket made, as one beside the wait does.
    #[tokio::test]
    async fn a_cancel_before_the_wait_ends_the_claim_a_ticket_already_made() {
        let (executor, events) = claiming_device(Some(false));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), cancelled) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                cancelled.await.unwrap()
            }
        );
        assert_eq!(cancelled, None);
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// A cancel with no ticket seen ends the code: the executor stops reading for tickets and cancels
    /// a claim whose `link-ticket` is still on its way (`identity.endPrepared`), so the window closes.
    /// `during_wait`: sent while the window waits for the ticket, else before.
    async fn a_cancel_with_no_ticket_seen_ends_the_code(during_wait: bool) {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        let (_events_tx, events) = broadcast::channel(8);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (cancelled, waited)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                let waited = during_wait.then(|| {
                    let (tx, waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitLink, tx))
                        .unwrap();
                    waited
                });
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                let waited = match waited {
                    Some(waited) => Some(waited.await.unwrap()),
                    None => None,
                };
                (cancelled, waited)
            }
        );
        assert_eq!(cancelled, None);
        if let Some(waited) = waited {
            assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        }
        assert_eq!(
            executor.rpc().called("identity.endPrepared"),
            vec![json!({ "device": "coasys:device:1:abc" })]
        );
        assert!(executor.rpc().called("identity.cancelJoin").is_empty());
    }

    #[tokio::test]
    async fn a_cancel_before_the_wait_with_no_ticket_seen_ends_the_code() {
        a_cancel_with_no_ticket_seen_ends_the_code(false).await;
    }

    #[tokio::test]
    async fn a_cancel_during_the_wait_with_no_ticket_seen_ends_the_code() {
        a_cancel_with_no_ticket_seen_ends_the_code(true).await;
    }

    /// The service around a show-code flow as [`serve`] runs it: the flow, then the idle service
    /// over the same state reads. A `Start` [`idle`] hands back is answered `started`, standing in
    /// for the step [`serve`] would run.
    async fn show_code_served(
        executor: &ViaExecutor<FakeExecutor>,
        events: broadcast::Receiver<Value>,
        vault: &Arc<DesktopVault>,
        address: &ExecutorAddress,
        rx: &mut Rx,
        reply: &mut Reply,
    ) {
        let mut reads = StateReads::new(vault, address);
        show_code_on(executor, events, &mut reads, rx, reply).await;
        while let Some(Next::Step(_, start)) = idle(&mut reads, rx).await {
            let _ = start.send(Ok(Screen::Failed {
                message: "started".into(),
            }));
        }
        reads.finish().await;
    }

    /// A state read a show-code flow took and left stalled when its claim ended holds no request
    /// after it: a retried `Start` and a later cancel are answered at once, and the state request
    /// once its read ends. `by_cancel`: the claim ends with a cancel, else it fails.
    async fn a_state_read_left_stalled_holds_nothing_after_the_claim(by_cancel: bool) {
        // On the real clock: the slow read is real I/O.
        let address = slow_executor(Duration::from_millis(1500));
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        let (events_tx, events) = broadcast::channel::<Value>(8);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let prompt = Duration::from_millis(500);
        let ((), (ended, started, cancelled, early, public)) = tokio::join!(
            show_code_served(&executor, events, &vault, &address, &mut rx, &mut reply),
            async move {
                first.await.unwrap().unwrap();
                let (tx, mut public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let ended = if by_cancel {
                    let (tx, cancelled) = oneshot::channel();
                    window.tx.send(Request::Cancel(tx)).unwrap();
                    tokio::time::timeout(prompt, cancelled)
                        .await
                        .expect("the cancel was answered")
                        .unwrap()
                } else {
                    // The executor's events end: the wait for the ticket fails.
                    drop(events_tx);
                    let (tx, waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitLink, tx))
                        .unwrap();
                    Some(
                        tokio::time::timeout(prompt, waited)
                            .await
                            .expect("the step was answered")
                            .unwrap()
                            .unwrap(),
                    )
                };
                let (tx, started) = oneshot::channel();
                window
                    .tx
                    .send(Request::Start(IdentityStep::ShowCode, tx))
                    .unwrap();
                let started = tokio::time::timeout(prompt, started)
                    .await
                    .expect("a retried start was held by the stalled read")
                    .unwrap();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = tokio::time::timeout(prompt, cancelled)
                    .await
                    .expect("a later cancel was held by the stalled read")
                    .unwrap();
                // The read is still under way: its request is answered when it ends.
                let early = public.try_recv().is_ok();
                let public = tokio::time::timeout(Duration::from_secs(5), public).await;
                drop(window);
                (ended, started, cancelled, early, public)
            }
        );
        if by_cancel {
            // The code ended: the window closes.
            assert_eq!(ended, None);
        } else {
            let ended = ended.expect("the claim's end shows a screen");
            assert!(
                matches!(&ended, Screen::Failed { message } if message.contains("stopped responding")),
                "{ended:?}"
            );
        }
        assert!(
            matches!(&started, Ok(Screen::Failed { message }) if message == "started"),
            "{started:?}"
        );
        assert_eq!(cancelled, None);
        assert!(!early, "the stalled read answered before it ended");
        let public = public.expect("the state request was answered once its read ended");
        assert!(public.is_ok(), "the state request was dropped unanswered");
    }

    #[tokio::test]
    async fn a_state_read_left_stalled_by_a_cancelled_claim_holds_no_later_request() {
        a_state_read_left_stalled_holds_nothing_after_the_claim(true).await;
    }

    #[tokio::test]
    async fn a_state_read_left_stalled_by_a_failed_claim_holds_no_later_request() {
        a_state_read_left_stalled_holds_nothing_after_the_claim(false).await;
    }

    /// With the service idle, a state read that stalls holds no step input and no cancel.
    #[tokio::test]
    async fn an_idle_state_read_that_stalls_holds_no_other_request() {
        let address = slow_executor(Duration::from_millis(1500));
        let handle = spawn(memory_vault(crate::store::StoreKind::Keychain), address);
        let prompt = Duration::from_millis(500);
        let reading = handle.public_state();
        tokio::pin!(reading);
        // Started, so the service has taken it before the requests after it.
        assert!(
            tokio::time::timeout(Duration::from_millis(50), &mut reading)
                .await
                .is_err()
        );
        let step = tokio::time::timeout(prompt, handle.step(StepInput::WaitLink))
            .await
            .expect("a step input was held by the stalled read");
        assert_eq!(step, Err(CustodyError::NoStep));
        let cancelled = tokio::time::timeout(prompt, handle.cancel())
            .await
            .expect("a cancel was held by the stalled read");
        assert_eq!(cancelled, None);
        let public = tokio::time::timeout(Duration::from_secs(5), reading)
            .await
            .expect("the state request was answered once its read ended");
        assert!(public.is_ok(), "{public:?}");
    }

    /// Cancels queued together are one cancel: the code is ended once, and each cancel answers what
    /// that end said. Here the executor refuses it (one without `identity.endPrepared`), so each says
    /// the cancel was not confirmed, rather than the second closing the window from the idle service.
    #[tokio::test]
    async fn queued_cancels_are_one_end_of_the_code_and_answer_alike() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        executor
            .rpc()
            .refuse("identity.endPrepared", 404, "no identity.endPrepared");
        let (_events_tx, events) = broadcast::channel(8);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (a, b)) = tokio::join!(
            show_code_served(&executor, events, &vault, &address, &mut rx, &mut reply),
            async move {
                first.await.unwrap().unwrap();
                // Both sent before the flow runs again, so both are queued when it takes the first.
                let (tx, a) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let (tx, b) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let answered = (a.await.unwrap(), b.await.unwrap());
                drop(window);
                answered
            }
        );
        let unconfirmed = |screen: &Option<Screen>| matches!(screen, Some(Screen::Failed { message }) if message == CANCEL_UNCONFIRMED);
        assert!(unconfirmed(&a), "{a:?}");
        assert!(unconfirmed(&b), "{b:?}");
        assert_eq!(executor.rpc().called("identity.endPrepared").len(), 1);
        assert!(executor.rpc().called("identity.cancelJoin").is_empty());
    }

    /// An executor address whose state reads take `hold`: each connection is accepted, held
    /// unanswered that long, then closed, so the read ends as one with no executor would.
    fn slow_executor(hold: Duration) -> ExecutorAddress {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", listener.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        std::thread::spawn(move || {
            for stream in listener.incoming() {
                let Ok(stream) = stream else { return };
                std::thread::spawn(move || {
                    std::thread::sleep(hold);
                    drop(stream);
                });
            }
        });
        address
    }

    /// A state request taken while the window waits for the ticket is answered even when the
    /// ticket comes in during its read: the read is not dropped with the wait for a cancel.
    #[tokio::test]
    async fn a_state_request_during_the_wait_for_a_ticket_is_answered_when_the_ticket_comes() {
        // On the real clock: the slow read is real I/O.
        let address = slow_executor(Duration::from_millis(300));
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        let (events_tx, events) = broadcast::channel(8);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitLink, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(20)).await;
                let (tx, public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                events_tx
                    .send(json!({ "type": "link-ticket", "did": "did:scid:x", "offerId": "o1", "matchCode": "AAA BBB" }))
                    .unwrap();
                let waited = waited.await.unwrap();
                let public = public.await;
                drop(window);
                (waited, public)
            })
        );
        let (waited, public) = answered.expect("the state request was answered");
        assert_eq!(waited.unwrap(), device_match(false, false, false));
        assert!(public.is_ok(), "the state request was dropped unanswered");
    }

    /// A cancel after an accept went through is not held by a state read that stalls (as a slow
    /// executor would): the read runs beside the wait for the join. `beside_wait`: the accept
    /// arrived beside a wait for the join (`follow_claim`), else straight after the code.
    async fn a_cancel_after_an_accept_is_not_held_by_a_stalled_state_read(beside_wait: bool) {
        // Accepts connections and never answers the WebSocket handshake; on the real clock, as
        // the stalled handshake is real I/O.
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", stalled.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.acceptJoin", json!({ "accepted": true }));
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_millis(200));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let waited = beside_wait.then(|| {
                    let (tx, waited) = oneshot::channel();
                    window
                        .tx
                        .send(Request::Step(StepInput::WaitJoin, tx))
                        .unwrap();
                    waited
                });
                let (tx, accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, _public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                // The accept is through by now, and the state read it put off has started.
                tokio::time::sleep(Duration::from_millis(400)).await;
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                let cancelled = cancelled.await.unwrap();
                let waited = match waited {
                    Some(waited) => Some(waited.await.unwrap()),
                    None => None,
                };
                (cancelled, accepted.await.unwrap(), waited)
            })
        );
        let (cancelled, accepted, waited) =
            answered.expect("the cancel was answered while the state read stalled");
        assert_eq!(cancelled, None);
        assert!(
            matches!(accepted, Err(CustodyError::NoStep)),
            "{accepted:?}"
        );
        if let Some(waited) = waited {
            assert_eq!(waited.unwrap(), device_match(true, true, false));
        }
        assert_eq!(
            executor.rpc().called("identity.acceptJoin"),
            vec![json!({ "offerId": "o1" })]
        );
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
        drop(stalled);
    }

    #[tokio::test]
    async fn a_cancel_after_an_accept_is_not_held_by_a_stalled_state_read_after_it() {
        a_cancel_after_an_accept_is_not_held_by_a_stalled_state_read(false).await;
    }

    #[tokio::test]
    async fn a_cancel_after_an_accept_beside_a_wait_is_not_held_by_a_stalled_state_read() {
        a_cancel_after_an_accept_is_not_held_by_a_stalled_state_read(true).await;
    }

    /// An accept beside a wait for the join that fails answers both at once, though a state read
    /// it put off stalls.
    #[tokio::test]
    async fn a_failed_accept_beside_a_wait_is_answered_while_a_state_read_stalls() {
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", stalled.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .refuse("identity.acceptJoin", 404, "not-found: no claim");
        executor
            .rpc()
            .delay("identity.acceptJoin", Duration::from_millis(200));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, accepted) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::Accept, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, _public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                (waited.await.unwrap(), accepted.await.unwrap())
            })
        );
        let (waited, accepted) =
            answered.expect("the accept was answered while the state read stalled");
        let closed = |screen: &Result<Screen, CustodyError>| matches!(screen, Ok(Screen::Failed { message }) if message.contains("link has closed"));
        assert!(closed(&waited), "{waited:?}");
        assert!(closed(&accepted), "{accepted:?}");
        drop(stalled);
    }

    /// A state request while the window waits for the join does not hold a cancel that follows:
    /// its read, stalled here, runs beside the wait.
    #[tokio::test]
    async fn a_cancel_during_a_wait_for_the_join_is_not_held_by_a_stalled_state_read() {
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let address = ExecutorAddress {
            url: format!("http://{}", stalled.local_addr().unwrap()),
            credential: Arc::from("x"),
        };
        let (executor, events) = claiming_device(Some(false));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (_, mut rx, mut reply, window, first) = opened();
        let (_, answered) = tokio::join!(
            tokio::time::timeout(
                Duration::from_secs(3),
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply)
            ),
            tokio::time::timeout(Duration::from_secs(2), async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, _public) = oneshot::channel();
                window.tx.send(Request::Public(tx)).unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (cancelled.await.unwrap(), waited.await.unwrap())
            })
        );
        let (cancelled, waited) =
            answered.expect("the cancel was answered while the state read stalled");
        assert_eq!(cancelled, None);
        assert!(matches!(waited, Err(CustodyError::NoStep)), "{waited:?}");
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
        drop(stalled);
    }

    /// Cancels already queued when the executor's answer to the first is in are the same cancel:
    /// each shows the join. Left for the idle service, a `None` would close the window over it.
    /// Repeated, as which of the two is seen first was left to chance.
    #[tokio::test]
    async fn cancels_queued_as_the_cancel_ends_show_the_join_too() {
        for _ in 0..32 {
            let executor = ViaExecutor::new(FakeExecutor::new());
            executor.rpc().refuse(
                "identity.cancelJoin",
                409,
                "already-joined: the main agent speaks for this claim's identity",
            );
            executor.rpc().answer(
                "identity.joinStatus",
                json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
            );
            let claim = Claim {
                offer_id: "o1".into(),
                did: "did:scid:x".into(),
                code: "AAA BBB".into(),
                needs_accept: false,
                deadline: CLOCK.now() + 300,
                accepted: false,
                confirmed: false,
            };
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, mut waited) = opened();
            let (tx, mut first) = oneshot::channel();
            let (queued_tx, mut queued) = oneshot::channel();
            window.tx.send(Request::Cancel(queued_tx)).unwrap();
            cancel_claim(
                &executor,
                "coasys:device:1:abc",
                Some(&claim),
                Cancelled {
                    cancel: Some(tx),
                    ..Default::default()
                },
                &mut StateReads::new(&vault, &address),
                &mut rx,
                &mut reply,
            )
            .await;
            let joined = |screen: Option<&Screen>| matches!(screen, Some(Screen::Joined { did, key_id }) if did == "did:scid:x" && key_id == "d2");
            let first = first.try_recv().expect("the first cancel was answered");
            let queued = queued.try_recv().expect("the queued cancel was answered");
            let waited = waited.try_recv().expect("the step was answered");
            assert!(joined(first.as_ref()), "{first:?}");
            assert!(joined(queued.as_ref()), "{queued:?}");
            assert!(joined(waited.as_ref().ok()), "{waited:?}");
        }
    }

    /// A cancel that reaches the executor after the claim bound (409 `already-joined`) does not
    /// undo the join: the step shows this computer joined, not cancelled. The cancel is answered
    /// only once the executor has: the holder's add lands while `identity.cancelJoin` is on its
    /// way, and the cancel answers `Joined`, so the window shows it rather than closing.
    #[tokio::test]
    async fn a_cancel_that_comes_after_the_join_shows_the_join() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor.rpc().refuse(
            "identity.cancelJoin",
            409,
            "already-joined: the main agent speaks for this claim's identity",
        );
        executor
            .rpc()
            .delay("identity.cancelJoin", Duration::from_millis(300));
        executor.rpc().answer_after(
            "identity.cancelJoin",
            "identity.joinStatus",
            json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (cancelled, waited)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, mut cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                // Not answered while the executor has yet to say how the claim ended.
                let cancelled =
                    match tokio::time::timeout(Duration::from_millis(100), &mut cancelled).await {
                        Ok(early) => {
                            panic!("the cancel was answered before the executor's: {early:?}")
                        }
                        Err(_) => cancelled.await.unwrap(),
                    };
                (cancelled, waited.await.unwrap())
            }
        );
        let joined = |screen: Option<&Screen>| matches!(screen, Some(Screen::Joined { did, key_id }) if did == "did:scid:x" && key_id == "d2");
        assert!(joined(cancelled.as_ref()), "{cancelled:?}");
        assert!(joined(waited.as_ref().ok()), "{waited:?}");
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// A second cancel sent while the first waits on the executor (a double click, two hosts) is
    /// the same cancel: both show the join. Left for the idle service, the second's `None` would
    /// close the window before the person saw that this computer joined.
    #[tokio::test]
    async fn two_overlapping_cancels_both_show_the_join() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor.rpc().refuse(
            "identity.cancelJoin",
            409,
            "already-joined: the main agent speaks for this claim's identity",
        );
        executor
            .rpc()
            .delay("identity.cancelJoin", Duration::from_millis(300));
        executor.rpc().answer_after(
            "identity.cancelJoin",
            "identity.joinStatus",
            json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (first_cancel, second_cancel)) = tokio::join!(
            async {
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply).await;
                // The step is over: what is still queued meets the idle service, as `serve` does.
                while let Ok(request) = rx.try_recv() {
                    if let Request::Cancel(r) = request {
                        let _ = r.send(None);
                    }
                }
            },
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, _waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, first_cancel) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                tokio::time::sleep(Duration::from_millis(50)).await;
                let (tx, second_cancel) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (first_cancel.await.unwrap(), second_cancel.await.unwrap())
            }
        );
        let joined = |screen: Option<&Screen>| matches!(screen, Some(Screen::Joined { did, key_id }) if did == "did:scid:x" && key_id == "d2");
        assert!(joined(first_cancel.as_ref()), "{first_cancel:?}");
        assert!(joined(second_cancel.as_ref()), "{second_cancel:?}");
        // One cancel reached the executor.
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// A join lookup that does not answer leaves the cancel inside the same [`CANCEL_WAIT`]: the
    /// claim had joined, said in words, and custody is free for the next request.
    #[tokio::test]
    async fn a_late_cancel_whose_join_lookup_stalls_answers_within_the_wait() {
        tokio::time::pause();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().refuse(
            "identity.cancelJoin",
            409,
            "already-joined: the main agent speaks for this claim's identity",
        );
        executor
            .rpc()
            .delay("identity.cancelJoin", CANCEL_WAIT - Duration::from_secs(1));
        executor.rpc().answer(
            "identity.joinStatus",
            json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
        );
        executor
            .rpc()
            .delay("identity.joinStatus", Duration::from_secs(3600));
        let asked = tokio::time::Instant::now();
        let screen = cancel_join(&executor, "o1", tokio::time::Instant::now() + CANCEL_WAIT).await;
        assert!(
            matches!(&screen, Some(Screen::Failed { message }) if message == ALREADY_JOINED),
            "{screen:?}"
        );
        // The timer's millisecond tick aside, the lookup had only what the cancel left of the wait.
        let took = asked.elapsed();
        assert!(took < CANCEL_WAIT + Duration::from_millis(10), "{took:?}");
        assert_eq!(
            executor.rpc().called("identity.joinStatus"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// A late cancel whose join status does not name the key still says the join completed.
    #[tokio::test]
    async fn a_late_cancel_without_the_joined_key_says_the_join_completed() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().refuse(
            "identity.cancelJoin",
            409,
            "already-joined: the main agent speaks for this claim's identity",
        );
        let screen = cancel_join(&executor, "o1", tokio::time::Instant::now() + CANCEL_WAIT).await;
        assert!(
            matches!(&screen, Some(Screen::Failed { message }) if message == ALREADY_JOINED),
            "{screen:?}"
        );
        // A claim already cancelled is as good as this cancel.
        executor.rpc().refuse(
            "identity.cancelJoin",
            409,
            "cancelled: the claim of this offer is cancelled",
        );
        assert!(
            cancel_join(&executor, "o1", tokio::time::Instant::now() + CANCEL_WAIT)
                .await
                .is_none()
        );
    }

    /// A cancel the executor refuses, or does not answer, leaves the claim standing: the step says
    /// the cancel was not confirmed, and the window stays.
    #[tokio::test]
    async fn a_cancel_the_executor_does_not_confirm_says_so() {
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor
            .rpc()
            .refuse("identity.cancelJoin", 503, "the executor is busy");
        assert_eq!(
            cancel_join(&executor, "o1", tokio::time::Instant::now() + CANCEL_WAIT).await,
            Some(cancel_unconfirmed())
        );

        tokio::time::pause();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        executor
            .rpc()
            .delay("identity.cancelJoin", CANCEL_WAIT + Duration::from_secs(1));
        assert_eq!(
            cancel_join(&executor, "o1", tokio::time::Instant::now() + CANCEL_WAIT).await,
            Some(cancel_unconfirmed())
        );
    }

    /// A cancel with a claim seen, whose end of the code cancelled that claim: the window closes, and
    /// no `identity.cancelJoin` follows.
    #[tokio::test]
    async fn a_cancel_whose_end_of_the_code_cancelled_the_claim_closes_the_window() {
        let (executor, events) = claiming_device(Some(true));
        executor.rpc().answer(
            "identity.endPrepared",
            json!({ "state": "ended", "cancelled": ["o1"] }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (matched, cancelled)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                let matched = window.step(StepInput::WaitLink).await;
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (matched, cancelled.await.unwrap())
            }
        );
        assert_eq!(matched, device_match(true, false, false));
        assert_eq!(cancelled, None);
        assert_eq!(
            executor.rpc().called("identity.endPrepared"),
            vec![json!({ "device": "coasys:device:1:abc" })]
        );
        assert!(executor.rpc().called("identity.cancelJoin").is_empty());
    }

    /// A cancel whose code had a claim bind already, its `link-ticket` not seen here: the executor
    /// answers `already-joined`, and the step shows the join, as a late `identity.cancelJoin` does;
    /// in words when the join's key is not known.
    #[tokio::test]
    async fn a_cancel_whose_code_already_joined_shows_the_join() {
        for knows_key in [true, false] {
            let executor = ViaExecutor::new(FakeExecutor::new());
            executor.rpc().answer(
                "identity.prepareDevice",
                json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
            );
            executor.rpc().answer(
                "identity.endPrepared",
                json!({ "state": "already-joined", "offerId": "o1", "did": "did:scid:x" }),
            );
            if knows_key {
                executor.rpc().answer(
                    "identity.joinStatus",
                    json!({ "state": "spent", "did": "did:scid:x", "keyId": "d2", "seq": 1 }),
                );
            }
            let (_events_tx, events) = broadcast::channel(8);
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), cancelled) = tokio::join!(
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
                async {
                    first.await.unwrap().unwrap();
                    let (tx, cancelled) = oneshot::channel();
                    window.tx.send(Request::Cancel(tx)).unwrap();
                    cancelled.await.unwrap()
                }
            );
            if knows_key {
                assert!(
                    matches!(&cancelled, Some(Screen::Joined { did, key_id }) if did == "did:scid:x" && key_id == "d2"),
                    "{cancelled:?}"
                );
            } else {
                assert!(
                    matches!(&cancelled, Some(Screen::Failed { message }) if message == ALREADY_JOINED),
                    "{cancelled:?}"
                );
            }
            assert_eq!(
                executor.rpc().called("identity.joinStatus"),
                vec![json!({ "offerId": "o1" })]
            );
            assert!(executor.rpc().called("identity.cancelJoin").is_empty());
        }
    }

    /// An executor that refuses the end of the code (one without `identity.endPrepared`, or one
    /// restarted since it made the code) still has the claim seen here cancelled by its offer.
    #[tokio::test]
    async fn a_refused_end_of_the_code_cancels_the_claim_seen_here() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .refuse("identity.endPrepared", 404, "no identity.endPrepared");
        executor
            .rpc()
            .answer("identity.cancelJoin", json!({ "cancelled": true }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), cancelled) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                cancelled.await.unwrap()
            }
        );
        assert_eq!(cancelled, None);
        assert_eq!(
            executor.rpc().called("identity.cancelJoin"),
            vec![json!({ "offerId": "o1" })]
        );
    }

    /// An end of the code the executor does not answer within [`CANCEL_WAIT`] is not confirmed: the
    /// step says so, and custody is free again inside the wait.
    #[tokio::test]
    async fn an_end_of_the_code_the_executor_does_not_answer_says_the_cancel_is_unconfirmed() {
        tokio::time::pause();
        let executor = ViaExecutor::new(FakeExecutor::new());
        executor.rpc().answer(
            "identity.prepareDevice",
            json!({ "device": "coasys:device:1:abc", "expires": CLOCK.now() + 300 }),
        );
        executor
            .rpc()
            .delay("identity.endPrepared", CANCEL_WAIT + Duration::from_secs(1));
        let (_events_tx, events) = broadcast::channel(8);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (cancelled, took)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                let asked = tokio::time::Instant::now();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (cancelled.await.unwrap(), asked.elapsed())
            }
        );
        assert_eq!(cancelled, Some(cancel_unconfirmed()));
        assert!(took < CANCEL_WAIT + Duration::from_millis(10), "{took:?}");
    }

    /// An end of the code that did not list the claim seen here (it was cancelled before, or the
    /// answer is odd) leaves that claim to `identity.cancelJoin`; an answer this custody does not
    /// read does too.
    #[tokio::test]
    async fn an_end_that_does_not_list_the_claim_seen_here_cancels_it_by_its_offer() {
        for ended in [
            json!({ "state": "ended", "cancelled": ["o2"] }),
            json!({ "state": "something-else" }),
        ] {
            let (executor, events) = claiming_device(Some(true));
            executor.rpc().answer("identity.endPrepared", ended);
            executor
                .rpc()
                .answer("identity.cancelJoin", json!({ "cancelled": true }));
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), cancelled) = tokio::join!(
                show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
                async {
                    first.await.unwrap().unwrap();
                    window.step(StepInput::WaitLink).await;
                    let (tx, cancelled) = oneshot::channel();
                    window.tx.send(Request::Cancel(tx)).unwrap();
                    cancelled.await.unwrap()
                }
            );
            assert_eq!(cancelled, None);
            assert_eq!(
                executor.rpc().called("identity.cancelJoin"),
                vec![json!({ "offerId": "o1" })]
            );
        }
    }

    /// A cancel the executor does not confirm, through the flow: answered with the screen that
    /// says so, as is the wait it ended.
    #[tokio::test]
    async fn a_cancelled_wait_whose_cancel_is_unconfirmed_keeps_the_window() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor
            .rpc()
            .refuse("identity.cancelJoin", 503, "the executor is busy");
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (cancelled, waited)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                let (tx, waited) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitJoin, tx))
                    .unwrap();
                let (tx, cancelled) = oneshot::channel();
                window.tx.send(Request::Cancel(tx)).unwrap();
                (cancelled.await.unwrap(), waited.await.unwrap())
            }
        );
        assert_eq!(cancelled, Some(cancel_unconfirmed()));
        assert_eq!(waited, Ok(cancel_unconfirmed()));
    }

    /// An accept the executor refuses because the claim was cancelled here ends the step, saying so.
    #[tokio::test]
    async fn an_accept_of_a_cancelled_claim_says_it_was_cancelled() {
        let (executor, events) = claiming_device(Some(true));
        executor
            .rpc()
            .answer("identity.joinStatus", json!({ "state": "claimed" }));
        executor.rpc().refuse(
            "identity.acceptJoin",
            409,
            "cancelled: the claim of this offer is cancelled",
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (waiting, accepted)) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                tokio::join!(
                    window.step(StepInput::WaitJoin),
                    window.step(StepInput::Accept)
                )
            }
        );
        for screen in [&waiting, &accepted] {
            assert_eq!(*screen, cancelled_here(), "{screen:?}");
        }
    }

    /// A claim whose status turns `cancelled` while the device follows it ends the step, saying so.
    #[tokio::test]
    async fn a_claim_cancelled_while_followed_says_it_was_cancelled() {
        let (executor, events) = claiming_device(Some(true));
        executor.rpc().answer(
            "identity.joinStatus",
            json!({ "state": "cancelled", "did": "did:scid:x" }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), last) = tokio::join!(
            show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitLink).await;
                window.step(StepInput::WaitJoin).await
            }
        );
        assert!(
            matches!(&last, Screen::Failed { message } if message == "This link was cancelled. Show a new code to try again."),
            "{last:?}"
        );
    }

    #[tokio::test]
    async fn a_computer_that_speaks_for_an_identity_shows_no_code() {
        let executor = linked_executor();
        let (_events_tx, events) = broadcast::channel(1);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, _window, first) = opened();
        show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message.contains("already has an identity")),
            "{screen:?}"
        );
        assert!(executor.rpc().called("identity.prepareDevice").is_empty());
    }

    #[tokio::test]
    async fn with_no_master_key_waiting_nothing_is_taken() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        executor
            .rpc()
            .rpc()
            .answer("identity.inboxSealed", json!([]));
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message == NO_MASTER_WAITING),
            "{screen:?}"
        );
        assert!(!vault.holds(&scid).unwrap());
    }

    /// A take whose holder mark cannot be written keeps the mark owed and the message. A state
    /// read writes neither; a later step writes the mark, and taking again acknowledges.
    #[tokio::test]
    async fn a_holder_mark_that_failed_is_written_by_a_later_step_not_a_state_read() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        let fake = executor.rpc().rpc();
        let did = did_of(&scid);

        fake.refuse("identity.recordPut", 503, "the store is not answering");
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: Some(note), .. } if note == TAKEN_NOT_LISTED),
            "{screen:?}"
        );
        assert!(vault.holds(&scid).unwrap(), "the key was taken");
        assert!(vault.mark_owed(&scid).unwrap());
        let tried = fake.called("identity.recordPut").len();
        assert!(tried > 0, "the take tried to mark this computer");

        fake.refusals.borrow_mut().remove("identity.recordPut");
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(
            public.record_owed,
            "the mark is owed, apart from an inbox key"
        );
        assert_eq!(fake.called("identity.recordPut").len(), tried);
        assert!(vault.mark_owed(&scid).unwrap());

        finish_owed(&executor, &vault, &vault.unlocking(None), &did).await;
        assert!(!vault.mark_owed(&scid).unwrap());
        let written = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        let own = &written.record.devices["d2"];
        assert_eq!((own.holds_master, own.master_index), (Holds::Yes, Some(0)));
        assert!(fake.called("identity.inboxAck").is_empty());

        let (address, mut rx, mut reply, _window, again) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = again.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: None, .. }),
            "{screen:?}"
        );
        assert_eq!(fake.called("identity.inboxAck").len(), 1);
        assert!(
            !public_state_on(Some(&executor), &vault)
                .await
                .master_waiting
        );
    }

    /// A rotation's staged key sends the state read to bring the kept key up to the log; a master
    /// key that waits in the inbox still stays there.
    #[tokio::test]
    async fn a_state_read_with_a_staged_key_takes_no_waiting_master_key() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        Vault::stage_master(
            &vault.unlocking(None),
            &scid,
            1,
            Secret::new([7u8; 32]),
            &ad4m_identity_client::StageToken([0xa; 16]),
        )
        .unwrap();

        let public = public_state_on(Some(&executor), &vault).await;

        assert!(public.master_waiting);
        assert!(!vault.holds(&scid).unwrap());
        assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
        assert!(executor.rpc().rpc().called("identity.inboxAck").is_empty());
    }

    #[tokio::test]
    async fn a_master_key_taken_into_a_sealed_store_gets_a_passphrase_first() {
        let dir = tempfile::tempdir().unwrap();
        let vault = open_vault(dir.path());
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        assert!(vault.needs_passphrase());
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            take_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async move {
                let first = first.await.unwrap().unwrap();
                // Any other first screen ends the step, and a step sent after it would wait forever.
                if !matches!(first, Screen::SetPassphrase { error: None }) {
                    return vec![first];
                }
                // A passphrase `seal::check_new` refuses asks again, before any take.
                let weak = window
                    .step(StepInput::Passphrase {
                        passphrase: "short".into(),
                        confirm: Some("short".into()),
                    })
                    .await;
                let taken = window
                    .step(StepInput::Passphrase {
                        passphrase: PASSPHRASE.into(),
                        confirm: Some(PASSPHRASE.into()),
                    })
                    .await;
                vec![first, weak, taken]
            }
        );
        assert!(matches!(screens[0], Screen::SetPassphrase { error: None }));
        assert!(
            matches!(screens[1], Screen::SetPassphrase { error: Some(_) }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::MasterTaken { did, .. } if *did == did_of(&scid)),
            "{screens:?}"
        );
        // Taken once the passphrase is set, and kept under it.
        assert_eq!(held_sealed(&vault, &scid).unwrap(), Some(true));
        assert_eq!(
            executor.rpc().rpc().called("identity.inboxAck"),
            vec![json!({ "id": "m1" })]
        );
    }

    #[tokio::test]
    async fn a_linked_device_without_the_master_key_asks_for_it() {
        let executor = linked_executor();
        executor
            .rpc()
            .answer("identity.postRequest", json!({ "id": "r1" }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let screen = ask_master_on(&executor, &vault).await;
        // The asking screen shows this device's key and the request's code, as the card does.
        let key = Signer::key(&executor.rpc().device);
        let Screen::Asked {
            key_id,
            fingerprint,
            code,
        } = &screen
        else {
            panic!("{screen:?}");
        };
        assert_eq!(key_id, "d1");
        assert_eq!(*fingerprint, crate::keylog::fingerprint(key.as_str()));
        assert_eq!(
            *code,
            ad4m_identity_core::link::match_code(LINKED_SCID, "r1", key.as_str(), None)
        );
        assert_eq!(
            executor.rpc().called("identity.postRequest"),
            vec![json!({ "body": { "kind": "send-master" } })]
        );

        // Not linked yet: nothing to ask, nothing posted.
        let unlinked = ViaExecutor::new(FakeExecutor::new());
        let screen = ask_master_on(&unlinked, &vault).await;
        assert!(matches!(screen, Screen::Failed { .. }), "{screen:?}");
        assert!(unlinked.rpc().called("identity.postRequest").is_empty());
    }

    /// An answered request whose removal failed ends on the same screen, the send or the revoke
    /// done, with a note that the request may still show.
    #[test]
    fn an_answered_request_that_was_not_removed_is_said_to_maybe_still_show() {
        use ad4m_identity_client::flows::master::Sent;
        use ad4m_identity_client::flows::revoke::Revoked;

        const RECORD: &str = "Your device list shows this after its next change.";
        const KEPT: &str = "The request wasn't removed and may still show in Requests.";
        let outcome = |ok: bool| match ok {
            true => Ok(()),
            false => Err(ClientError::Rpc(RpcError {
                code: 503,
                message: "the store did not answer".into(),
            })),
        };
        for (recorded, deleted, note) in [
            (true, true, None),
            (true, false, Some(KEPT.to_string())),
            (false, true, Some(RECORD.to_string())),
            (false, false, Some(format!("{RECORD} {KEPT}"))),
        ] {
            let sent = Answered::MasterSent {
                sent: Sent {
                    message_id: "m1".into(),
                    record: outcome(recorded).map(|()| 2),
                },
                deleted: outcome(deleted),
            };
            let head = serde_json::from_value(json!({
                "scid": LINKED_SCID, "seq": 2, "hash": "h", "time": 0,
                "store": "did:key:zStore", "sig": "s",
            }))
            .unwrap();
            let revoked = Answered::Revoked {
                revoked: Revoked {
                    head,
                    record: outcome(recorded).map(|()| 2),
                },
                deleted: outcome(deleted),
            };
            for (kind, answered) in [("send-master", sent), ("confirm-revoke", revoked)] {
                assert_eq!(
                    request_answered(kind, "Phone".into(), answered, Vec::new(), false).0,
                    Screen::RequestAnswered {
                        kind,
                        device: "Phone".into(),
                        note: note.clone(),
                    }
                );
            }
        }
    }

    #[tokio::test]
    async fn a_request_no_longer_waiting_is_said_so() {
        let executor = linked_executor();
        executor.rpc().answer("identity.requests", json!([]));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, _window, first) = opened();
        answer_on(
            &executor,
            &vault,
            &address,
            &mut rx,
            &mut reply,
            "r9".into(),
        )
        .await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message.contains("no longer open")),
            "{screen:?}"
        );
    }

    /// The card names who asks from the key log, whatever the record says: with no record entry
    /// (no name, no kind; a renamed one is no different) the poster still shows its own key id,
    /// fingerprint and the request's code. Whether it may get the master key is its claim's, in
    /// the log, never the record's kind: the same key that joined saying no is refused.
    #[tokio::test]
    async fn a_request_card_shows_the_key_logs_device_whatever_the_record_says() {
        for may_keep in [true, false] {
            let (events, d2) = crate::keylog::tests::log_with_d2(may_keep);
            let scid = events[0].scid.clone();
            let executor = ViaExecutor::new(FakeExecutor::new());
            *executor.rpc().held.borrow_mut() = Some(scid.clone());
            let events: Vec<Value> = events
                .iter()
                .map(|e| serde_json::to_value(e).unwrap())
                .collect();
            executor.rpc().answer(
                "identity.log",
                json!({ "did": did_of(&scid), "events": events, "head": null, "fork": null }),
            );
            executor.rpc().answer(
                "identity.requests",
                json!([{
                    "id": "r1", "body": { "kind": "send-master" },
                    "by": "d2", "created": 0, "expires": 99,
                    "signed": { "req": {
                        "did": did_of(&scid), "store": "did:key:zStore", "keyId": "d2",
                        "kelSeq": 1, "kelHash": "h", "method": "POST", "path": "/requests",
                        "bodyHash": "b", "nonce": "n", "expires": 99,
                    }, "sig": "s" },
                }]),
            );
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            // No answer comes: the step ends after its first screen.
            drop(window);
            answer_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "r1".into(),
            )
            .await;
            let screen = first.await.unwrap().unwrap();
            let key = Signer::key(&d2);
            if may_keep {
                let Screen::Request {
                    key_id,
                    fingerprint,
                    code,
                    device,
                    ..
                } = &screen
                else {
                    panic!("{screen:?}");
                };
                assert_eq!(key_id, "d2");
                assert_eq!(*fingerprint, crate::keylog::fingerprint(key.as_str()));
                assert_eq!(
                    *code,
                    ad4m_identity_core::link::match_code(&scid, "r1", key.as_str(), None)
                );
                assert_eq!(device, "Device d2");
            } else {
                assert!(
                    matches!(&screen, Screen::Failed { message }
                        if message.contains("can't have the master key")),
                    "{screen:?}"
                );
            }
        }
    }

    /// An RNG that draws `self.0` for every byte, so a test knows the record key
    /// `seal_record` drew (its first 32 bytes).
    struct Fixed(u8);

    impl rand_core::RngCore for Fixed {
        fn next_u32(&mut self) -> u32 {
            u32::from_le_bytes([self.0; 4])
        }
        fn next_u64(&mut self) -> u64 {
            u64::from_le_bytes([self.0; 8])
        }
        fn fill_bytes(&mut self, dest: &mut [u8]) {
            dest.fill(self.0);
        }
        fn try_fill_bytes(&mut self, dest: &mut [u8]) -> Result<(), rand_core::Error> {
            dest.fill(self.0);
            Ok(())
        }
    }

    impl rand_core::CryptoRng for Fixed {}

    /// The store's head key in [`log_answer`], which signs the record's receipts.
    fn store_key() -> KeySigner {
        KeySigner::new(&[9u8; 32], 0)
    }

    /// `identity.log`'s answer for the identity `events` make, its head signed by
    /// [`store_key`]: the reader trusts it for the record's receipt as for the head.
    fn log_answer(events: &[Event]) -> Value {
        let scid = &events[0].scid;
        let json_events: Vec<Value> = events
            .iter()
            .map(|e| serde_json::to_value(e).unwrap())
            .collect();
        let seq = ad4m_identity_core::fold(events).unwrap().head().seq;
        let store = store_key();
        json!({
            "did": did_of(scid), "events": json_events, "fork": null,
            "head": {
                "scid": scid, "seq": seq, "hash": "h", "time": 0,
                "store": format!("did:key:{}", Signer::key(&store)), "sig": "s",
            },
        })
    }

    /// An executor that is device `d1` of the identity `events` make (a log of
    /// [`crate::keylog::tests::log_with_d2`]), answering its log with the store's signed head and
    /// `record` sealed to the log's readers and signed by `d1`, with the store's receipt, as the
    /// store would.
    fn executor_with(
        events: &[Event],
        record: &ad4m_identity_core::record::PrivateRecord,
    ) -> (ViaExecutor<FakeExecutor>, String) {
        let (fake, did) = fake_with(events, record);
        (ViaExecutor::new(fake), did)
    }

    /// [`executor_with`]'s executor itself.
    fn fake_with(
        events: &[Event],
        record: &ad4m_identity_core::record::PrivateRecord,
    ) -> (FakeExecutor, String) {
        let scid = events[0].scid.clone();
        let fake = FakeExecutor::new();
        *fake.held.borrow_mut() = Some(scid.clone());
        let chain = ad4m_identity_core::fold(events).unwrap();
        let store = store_key();
        fake.answer("identity.log", log_answer(events));
        // `d1`, the executor's device key in `log_with_d2`, signs the envelope.
        let d1 = KeySigner::new(&[2u8; 32], 0);
        let sealed =
            ad4m_identity_core::record::seal_record(&chain, 1, record, None, &d1, &mut Fixed(7))
                .unwrap();
        let receipt = ad4m_identity_core::record::sign_receipt(
            &scid,
            &sealed,
            &chain.head(),
            CLOCK.now(),
            &store,
        )
        .unwrap();
        fake.answer(
            "identity.record",
            json!({ "record": sealed, "receipt": receipt }),
        );
        fake.answer(
            "identity.unwrapRecordKey",
            json!({ "key": bs58::encode([7u8; 32]).into_string() }),
        );
        // Nothing waits in this computer's inbox, which a removal reads.
        fake.answer("identity.inbox", json!([]));
        (fake, did_of(&scid))
    }

    /// A record entry that names a device and says it keeps no master key.
    fn named(name: &str) -> DeviceEntry {
        DeviceEntry {
            name: name.into(),
            kind: DeviceKind::DesktopApp,
            place: None,
            address: None,
            runs_executor: true,
            holds_master: Holds::No,
            master_index: None,
            vault: None,
            operator: None,
            holder_fact: None,
        }
    }

    /// The private half of master `index` of the words of `log_with_d2`.
    fn test_master_secret(index: u32) -> [u8; 32] {
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        words::master_key(&seed, index).unwrap().to_bytes()
    }

    /// The holder fact device `key_id` (signing key `[seed; 32]`) wrote of `scid`, proven by master
    /// `index` it keeps: its `n`th word.
    fn proven_fact(
        scid: &str,
        key_id: &str,
        seed: u8,
        index: u32,
        n: u64,
    ) -> ad4m_identity_core::record::HolderFact {
        let kept = Some((index, VaultId([2; 16])));
        let mut fact = ad4m_identity_core::record::HolderFact::unsigned(scid, key_id, kept, n);
        let sig = Signer::sign(
            &KeySigner::new(&[seed; 32], 0),
            &fact.signing_bytes().unwrap(),
        );
        fact.sig = format!("z{}", bs58::encode(sig).into_string());
        fact.prove(&KeySigner::new(&test_master_secret(index), index))
            .unwrap();
        fact
    }

    /// `entry` with the holder fact device `key_id` (signing key `[seed; 32]`) wrote of `scid`: it
    /// keeps master `index`, in a vault that is not this computer's.
    fn by_own_word(
        mut entry: DeviceEntry,
        scid: &str,
        key_id: &str,
        seed: u8,
        index: u32,
    ) -> DeviceEntry {
        entry.holds_master = Holds::Yes;
        entry.master_index = Some(index);
        entry.vault = Some(VaultId([2; 16]));
        entry.holder_fact = Some(proven_fact(scid, key_id, seed, index, 1));
        entry
    }

    /// A record that lies about `d3`: it calls it "Printer", a device without the master key.
    fn lying_record() -> ad4m_identity_core::record::PrivateRecord {
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d2".into(), named("Laptop"));
        record.devices.insert("d3".into(), named("Printer"));
        record
    }

    /// `d2`'s `confirm-revoke` request for `key_ids`, as the request box lists it.
    fn revoke_request(did: &str, key_ids: &[&str]) -> Value {
        json!([{
            "id": "r1", "body": { "kind": "confirm-revoke", "keyIds": key_ids, "rotate": false },
            "by": "d2", "created": 0, "expires": 99,
            "signed": { "req": {
                "did": did, "store": "did:key:zStore", "keyId": "d2",
                "kelSeq": 2, "kelHash": "h", "method": "POST", "path": "/requests",
                "bodyHash": "b", "nonce": "n", "expires": 99,
            }, "sig": "s" },
        }])
    }

    /// The first screen of answering request `r1` on `executor`.
    async fn first_answer_screen(executor: &ViaExecutor<FakeExecutor>) -> Screen {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        answer_on(executor, &vault, &address, &mut rx, &mut reply, "r1".into()).await;
        first.await.unwrap().unwrap()
    }

    /// A revoke request's card names each key it would revoke as the key log lists it — key id and
    /// fingerprint — with the record's name only beside it, so a record that renamed the device
    /// cannot hide which key goes. Whether each may still hold a valid master key is the log's
    /// too: the record saying `holdsMaster: false` does not hide a claim that said it may keep it.
    #[tokio::test]
    async fn a_revoke_request_card_shows_each_target_from_the_key_log() {
        for d3_may_keep in [true, false] {
            let (mut events, _) = crate::keylog::tests::log_with_d2(true);
            let d3 = crate::keylog::tests::add_d3(&mut events, d3_may_keep);
            let (executor, did) = executor_with(&events, &lying_record());
            executor
                .rpc()
                .answer("identity.requests", revoke_request(&did, &["d3", "d2"]));
            let screen = first_answer_screen(&executor).await;
            let Screen::Request {
                kind,
                key_id,
                device,
                targets,
                ..
            } = &screen
            else {
                panic!("{screen:?}");
            };
            assert_eq!((*kind, key_id.as_str()), ("confirm-revoke", "d2"));
            assert_eq!(device, "Laptop");
            let d2_sign = Signer::key(&KeySigner::new(&[4u8; 32], 0));
            assert_eq!(
                *targets,
                vec![
                    RevokeTarget {
                        key_id: "d3".into(),
                        fingerprint: crate::keylog::fingerprint(Signer::key(&d3).as_str()),
                        record_name: Some("Printer".into()),
                        may_hold_master: d3_may_keep,
                    },
                    // The device asking may revoke itself.
                    RevokeTarget {
                        key_id: "d2".into(),
                        fingerprint: crate::keylog::fingerprint(d2_sign.as_str()),
                        record_name: Some("Laptop".into()),
                        may_hold_master: true,
                    },
                ]
            );
            let wire = serde_json::to_value(&screen).unwrap();
            assert_eq!(wire["targets"][0]["keyId"], "d3");
            assert_eq!(wire["targets"][0]["recordName"], "Printer");
            assert_eq!(wire["targets"][0]["mayHoldMaster"], d3_may_keep);
        }
    }

    /// Another copy of the master key, for the unlink confirm, counts only a device that proves it
    /// holds the current key: its record entry, its own holder fact and the key log. A record entry
    /// that says `holdsMaster: true` with no holder fact is any linked device's to write, so a device
    /// in the wrong hands cannot hide that unlinking this computer deletes the only copy.
    #[tokio::test]
    async fn another_copy_counts_only_a_device_that_proves_it_holds_the_master_key() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let proven = by_own_word(named("Phone"), &scid, "d2", 4, 0);
        let mut claimed = named("Phone");
        claimed.holds_master = Holds::Yes;
        claimed.master_index = Some(0);
        let mut behind = proven.clone();
        behind.master_index = None;
        for (case, d2, counted) in [
            ("proven", proven, true),
            ("only claimed", claimed, false),
            ("no index", behind, false),
        ] {
            let mut record = ad4m_identity_core::record::PrivateRecord::default();
            record.devices.insert(
                "d1".into(),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
            );
            record.devices.insert("d2".into(), d2);
            let (executor, _) = executor_with(&events, &record);
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            keep_master(&vault, &scid, 0);
            let public = public_state_on(Some(&executor), &vault).await;
            assert_eq!(public.another_copy, counted, "{case}");
        }
        // This computer's own entry is never another copy.
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record
            .devices
            .insert("d1".into(), by_own_word(named("Laptop"), &scid, "d1", 2, 0));
        assert!(!crate::keylog::another_copy(&record, &events, "d1"));
        assert!(crate::keylog::another_copy(&record, &events, "d2"));
    }

    /// A revoke request that names this computer's own key (`d1`) is refused, as a revoke started
    /// here is: a device in the wrong hands cannot have this computer revoke itself by asking.
    #[tokio::test]
    async fn a_revoke_request_for_this_computers_own_key_is_refused() {
        let (mut events, _) = crate::keylog::tests::log_with_d2(true);
        crate::keylog::tests::add_d3(&mut events, true);
        let (executor, did) = executor_with(&events, &lying_record());
        executor
            .rpc()
            .answer("identity.requests", revoke_request(&did, &["d3", "d1"]));
        let screen = first_answer_screen(&executor).await;
        assert!(
            matches!(&screen, Screen::Failed { message } if message == OWN_KEY_IN_REQUEST),
            "{screen:?}"
        );
    }

    /// A revoke request for a key the log does not list is refused rather than drawn by a name.
    #[tokio::test]
    async fn a_revoke_request_for_a_key_outside_the_log_is_refused() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let (executor, did) = executor_with(&events, &lying_record());
        executor
            .rpc()
            .answer("identity.requests", revoke_request(&did, &["d3"]));
        let screen = first_answer_screen(&executor).await;
        assert!(
            matches!(&screen, Screen::Failed { message } if message.contains("d3")
                && message.contains("isn't one of your devices")),
            "{screen:?}"
        );
    }

    /// Revoking a device from this computer warns that it may still hold a valid master key when
    /// the log let it keep one, whatever the record says; a device whose claim said no is not
    /// warned about, even where the record claims it keeps one.
    #[tokio::test]
    async fn the_revoke_screen_takes_the_master_key_warning_from_the_key_log() {
        for (d3_may_keep, record_says) in [
            (true, Holds::No),
            (false, Holds::Yes),
            (true, Holds::Yes),
            (false, Holds::No),
        ] {
            let (mut events, _) = crate::keylog::tests::log_with_d2(true);
            crate::keylog::tests::add_d3(&mut events, d3_may_keep);
            let mut record = lying_record();
            record.devices.get_mut("d3").unwrap().holds_master = record_says;
            let (executor, _) = executor_with(&events, &record);
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            drop(window);
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d3".into(),
            )
            .await;
            let screen = first.await.unwrap().unwrap();
            assert!(
                matches!(&screen, Screen::RevokeConfirm { key_id, may_hold_master, .. }
                    if key_id == "d3" && *may_hold_master == d3_may_keep),
                "{d3_may_keep} {record_says:?}: {screen:?}"
            );
        }
    }

    /// The revoke confirmation takes from the key log whether the device may still hold a valid
    /// master key; with no log to read, it warns.
    #[tokio::test]
    async fn a_revoke_confirmation_knows_a_device_that_may_keep_the_master_key() {
        for may_keep in [true, false] {
            let (events, _) = crate::keylog::tests::log_with_d2(may_keep);
            let scid = events[0].scid.clone();
            let executor = ViaExecutor::new(FakeExecutor::new());
            let events: Vec<Value> = events
                .iter()
                .map(|e| serde_json::to_value(e).unwrap())
                .collect();
            executor.rpc().answer(
                "identity.log",
                json!({ "did": did_of(&scid), "events": events, "head": null, "fork": null }),
            );
            assert_eq!(
                may_hold_master(&executor, &did_of(&scid), "d2").await,
                may_keep
            );
        }
        let executor = ViaExecutor::new(FakeExecutor::new());
        assert!(may_hold_master(&executor, "did:scid:coasys:1:Qm", "d2").await);
        let confirm = serde_json::to_value(Screen::RevokeConfirm {
            key_id: "d2".into(),
            name: Some("Test laptop".into()),
            may_hold_master: true,
            rotate: true,
            passphrase: false,
            error: None,
        })
        .unwrap();
        assert_eq!(confirm["mayHoldMaster"], true);
        assert_eq!(confirm["rotate"], true);
        assert_eq!(confirm["name"], "Test laptop");
    }

    #[test]
    fn a_refused_revoke_is_said_in_words_never_as_the_executors_error() {
        let refused = |code: u16, message: &str| {
            ClientError::Rpc(RpcError {
                code,
                message: message.into(),
            })
        };
        let raw = refused(400, "invalid: since");
        let said = not_revoked_reason(&raw);
        assert_eq!(
            said,
            "That time wasn't accepted. Pick a time after the device was linked."
        );
        assert!(said.ends_with('.') && !said.contains("executor"), "{said}");
        assert_eq!(
            not_revoked_reason(&refused(503, "busy")),
            "The lock-out wasn't accepted. Try again."
        );
        // A plain 409 is not "another device changed it" here.
        assert_eq!(
            not_revoked_reason(&refused(409, "conflict: x")),
            "The lock-out wasn't accepted. Try again."
        );
        assert_eq!(
            not_revoked_reason(&refused(400, "since is later than now")),
            "That time is in the future. Pick a time that has passed."
        );
        assert_eq!(
            not_revoked_reason(&ClientError::NewerFormat {
                detail: "event 5 uses coasys/2".into()
            }),
            ad4m_identity_steps::NEWER_FORMAT
        );
    }

    #[test]
    fn a_later_format_is_said_with_its_reason_and_the_rotation_that_stands() {
        let newer = || ClientError::NewerFormat {
            detail: "event 5 uses coasys/2".into(),
        };
        let Screen::Failed { message } = failed(&newer()) else {
            panic!("expected a failure");
        };
        assert_eq!(message, ad4m_identity_steps::NEWER_FORMAT);
        assert!(!message.contains("Nothing was changed"));

        let pending = PendingRevoke {
            did: "did:scid:coasys:1:Qm".into(),
            index: 2,
            key_ids: vec!["d2".into()],
        };
        let rotated = |cause: ClientError| {
            let Screen::Failed { message } = failed(&ClientError::RotatedNotRevoked {
                pending: pending.clone(),
                cause: Box::new(cause),
            }) else {
                panic!("expected a failure");
            };
            message
        };
        let upgrade = rotated(newer());
        assert!(upgrade.contains("replaced (master #2)"), "{upgrade}");
        assert!(
            upgrade.contains(ad4m_identity_steps::NEWER_FORMAT),
            "{upgrade}"
        );
        // A plain 409 as the cause says the rotation stands, and nothing of another device.
        let plain = rotated(ClientError::Rpc(RpcError {
            code: 409,
            message: "conflict: x".into(),
        }));
        assert!(plain.contains("replaced (master #2)"), "{plain}");
        assert!(!plain.contains("another device"), "{plain}");
        assert!(
            !plain.contains(ad4m_identity_steps::NEWER_FORMAT),
            "{plain}"
        );
    }

    #[test]
    fn a_device_is_named_by_the_record_when_it_names_one() {
        let names = vec![
            ("d1".to_string(), "Test laptop".to_string()),
            ("d2".to_string(), "  ".to_string()),
        ];
        assert_eq!(name_in(&names, "d1").as_deref(), Some("Test laptop"));
        assert_eq!(name_in(&names, "d2"), None);
        assert_eq!(name_in(&names, "d3"), None);
    }

    /// An unlink opens on its own confirm screen, and this computer cannot unlink its own key.
    #[tokio::test]
    async fn an_unlink_confirms_another_device_and_refuses_this_computers_own_key() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let (executor, _) = executor_with(&events, &lying_record());
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        for (key, own) in [("d2", false), ("d1", true)] {
            let (address, mut rx, mut reply, window, first) = opened();
            drop(window);
            unlink_on(&executor, &vault, &address, &mut rx, &mut reply, key.into()).await;
            let screen = first.await.unwrap().unwrap();
            if own {
                assert_eq!(
                    screen,
                    Screen::Failed {
                        message:
                            "This computer can't remove itself. Remove it from another device."
                                .into()
                    }
                );
            } else {
                assert!(
                    matches!(&screen, Screen::UnlinkConfirm { key_id, error: None, .. } if key_id == key),
                    "{screen:?}"
                );
            }
        }
    }

    /// A revoke unlocked with the passphrase pushes again a master key whose delivery failed: no
    /// state read does, so this unlock is the retry's.
    #[tokio::test]
    async fn a_revoke_under_the_passphrase_retries_a_master_key_push() {
        let (mut events, _) = crate::keylog::tests::log_with_d2(true);
        crate::keylog::tests::add_d3(&mut events, false);
        let scid = events[0].scid.clone();
        let (executor, _) = executor_with(&events, &lying_record());
        let dir = tempfile::tempdir().unwrap();
        let vault = open_vault(dir.path());
        let master = words::master_key(&words::seed(&words::from_entropy(&[41u8; 16])), 0).unwrap();
        vault
            .unlocking(pass())
            .store_master(&scid, 0, Secret::new(master.to_bytes()))
            .unwrap();
        // The push to `d2` failed earlier: it waits on the retry list.
        vault
            .unlocking(None)
            .keep_push(&ad4m_identity_client::PendingPush {
                scid: scid.clone(),
                key_id: "d2".into(),
            })
            .unwrap();
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), revoked) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d3".into()
            ),
            async {
                let confirm = first.await.unwrap().unwrap();
                assert!(
                    matches!(
                        &confirm,
                        Screen::RevokeConfirm {
                            passphrase: true,
                            ..
                        }
                    ),
                    "{confirm:?}"
                );
                window
                    .step(StepInput::Revoke {
                        passphrase: Some(PASSPHRASE.into()),
                        rotate: false,
                        since: None,
                    })
                    .await
            }
        );
        assert!(
            matches!(&revoked, Screen::Revoked { key_id, .. } if key_id == "d3"),
            "{revoked:?}"
        );
        let put = executor.rpc().called("identity.inboxPut");
        assert_eq!(put.len(), 1, "the push to d2 was not tried again");
        assert_eq!(put[0]["address"]["keyId"], "d2");
    }

    /// A device without the master key names only itself; naming another device is refused.
    #[tokio::test]
    async fn a_device_without_the_master_key_renames_only_itself() {
        let executor = linked_executor();
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        rename_on(
            &executor,
            &vault,
            &address,
            &mut rx,
            &mut reply,
            "d2".into(),
        )
        .await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message.contains("Only a device with the master key")),
            "{screen:?}"
        );

        // Its own key (`d1`): not refused for that.
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        rename_on(
            &executor,
            &vault,
            &address,
            &mut rx,
            &mut reply,
            "d1".into(),
        )
        .await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            !matches!(&screen, Screen::Failed { message } if message.contains("Only a device with the master key")),
            "{screen:?}"
        );
    }

    #[test]
    fn a_device_code_is_checked_before_any_unlock() {
        let mut device = DeviceString {
            kind: ShownBy::Device,
            sign: Signer::key(&KeySigner::new(&[7u8; 32], 0)),
            enc: ad4m_identity_core::encode_x25519_multikey(&[8u8; 32]),
            r: bs58::encode([1u8; ad4m_identity_core::link::DEVICE_R_LEN]).into_string(),
            commit: ad4m_identity_core::link::CodeChain::new([1u8; 32]).commit(),
            exp: 1_000,
            hint: None,
            store: "https://store.example/".into(),
        };
        let code = device.encode();
        // The same store with or without its trailing slash, and the code pasted with spaces.
        let checked = check_code(&format!("  {code}\n"), "https://store.example", 999).unwrap();
        assert_eq!(checked, device);
        // An app shows no link.
        let link = |code: &str| format!("https://id.coasys.example/link#{code}");
        assert!(check_code(&link(&code), "https://store.example", 999).is_err());
        // A browser says so inside the string: it is one as a link and as the bare string.
        device.kind = ShownBy::SignIn;
        let code = device.encode();
        let link = link(&code);
        for shown in [&code, &link] {
            let checked = check_code(shown, "https://store.example", 999).unwrap();
            assert_eq!(checked.kind.offer_kind(), OfferKind::SignIn);
        }
        assert!(check_code(&format!("{link}x"), "https://store.example", 999).is_err());
        assert!(check_code(&format!("ftp://x/#{code}"), "https://store.example", 999).is_err());
        assert!(check_code(&code, "https://store.example", 1_000)
            .unwrap_err()
            .contains("expired"));
        assert!(check_code(&code, "https://other.example", 999)
            .unwrap_err()
            .contains("different identity store"));
        assert!(
            check_code("coasys:offer:1:zzz", "https://store.example", 999)
                .unwrap_err()
                .contains("isn't a device code")
        );
    }

    #[tokio::test]
    async fn the_public_state_lists_requests_and_a_waiting_master_key() {
        let requests = json!([{
            "id": "r1",
            "body": { "kind": "confirm-revoke", "keyIds": ["d3"], "rotate": false },
            "by": "d2", "created": 0, "expires": 99, "signed": {},
        }]);
        // A sealed store: the waiting key is shown, never taken without the passphrase.
        let dir = tempfile::tempdir().unwrap();
        let vault = open_vault(dir.path());
        let (executor, scid) = joined_executor(&vault, None);
        executor.rpc().rpc().answer("identity.requests", requests);
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(public.master_waiting);
        assert!(!public.enc_mismatch);
        assert!(!vault.holds(&scid).unwrap());
        assert!(executor.rpc().rpc().called("identity.inboxAck").is_empty());
        assert_eq!(public.requests.len(), 1);
        let request = &public.requests[0];
        assert_eq!(
            (
                request.id.as_str(),
                request.kind.as_str(),
                request.by.as_str(),
                request.expires
            ),
            ("r1", "confirm-revoke", "d2", 99)
        );
        assert_eq!(request.key_ids, vec!["d3".to_string()]);
        // The record cannot be read here: no devices, rather than a failed state.
        assert!(public.devices.is_empty());
    }

    /// The state read only reads, also where the operating system would unlock without asking: a
    /// waiting master key stays in the inbox until the person accepts it.
    #[tokio::test]
    async fn a_state_read_takes_no_waiting_master_key() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(public.master_waiting);
        assert_eq!(public.holds_master, None);
        assert!(!vault.holds(&scid).unwrap());
        let fake = executor.rpc().rpc();
        assert!(fake.called("identity.inboxAck").is_empty());
        assert!(fake.called("identity.recordPut").is_empty());
    }

    /// An inbox read that fails is not "no master key waits": the state read takes nothing and
    /// forgets nothing, though the log lists a master after the one kept here and the inbox,
    /// asked again, would hand it over.
    #[tokio::test]
    async fn a_state_read_whose_inbox_read_fails_takes_no_master_key() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        let fake = executor.rpc().rpc();
        let events: Vec<Event> = fake.canned.borrow()["identity.log"]["events"]
            .as_array()
            .unwrap()
            .iter()
            .map(|e| Event::from_json(e).unwrap())
            .collect();
        let rotated = rotated_unlinking(&events, &[]);
        let enc = {
            use ad4m_identity_client::EncKey;
            let d2 = Signer::key(&KeySigner::new(&[4u8; 32], 0));
            CustodyEncKey::for_device(vault.shared_store(), d2.as_str())
                .unwrap()
                .enc()
                .as_str()
                .to_string()
        };
        fake.answer("identity.log", log_answer(&rotated));
        fake.answer("identity.inboxSealed", sealed_master(&rotated, &enc, 1));
        fake.keep_puts(&rotated);
        keep_master(&vault, &scid, 0);
        fake.refuse_once("identity.inboxSealed", 503, "the store is down");

        let public = public_state_on(Some(&executor), &vault).await;

        assert!(!public.master_waiting);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
        assert_eq!(fake.called("identity.inboxSealed").len(), 1);
        assert!(fake.called("identity.inboxAck").is_empty());
        assert!(fake.called("identity.postRequest").is_empty());
    }

    #[tokio::test]
    async fn a_state_read_pushes_no_master_key_left_on_the_retry_list() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let (executor, _) = executor_with(&events, &lying_record());
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master_and_a_waiting_push(&vault, &scid);
        public_state_on(Some(&executor), &vault).await;
        assert!(executor.rpc().called("identity.inboxPut").is_empty());
        assert!(executor.rpc().called("identity.recordPut").is_empty());
        assert_eq!(vault.unlocking(None).pending_pushes().unwrap().len(), 1);
    }

    /// The state read names a pending identity and leaves it; the step the person takes publishes
    /// it.
    #[tokio::test]
    async fn a_state_read_publishes_no_pending_identity() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor.rpc().refuse_publish.set(true);
        let _ = confirmed(61)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let scid = vault.pending_incepts().unwrap()[0].scid.clone();
        let publishes = executor.rpc().called("identity.publish").len();

        let public = public_state_on(Some(&executor), &vault).await;
        assert_eq!(public.pending, Some(did_of(&scid)));
        assert_eq!(public.did, None);
        assert_eq!(executor.rpc().called("identity.publish").len(), publishes);
        assert_eq!(vault.pending_incepts().unwrap().len(), 1);

        let screens = run_create_on(&executor, &vault, |_, first| async move { vec![first] }).await;
        assert!(
            matches!(&screens[0], Screen::IdentityReady { did, .. } if *did == did_of(&scid)),
            "{screens:?}"
        );
        assert_eq!(public_state_on(Some(&executor), &vault).await.pending, None);
    }

    #[tokio::test]
    async fn showing_a_code_finishes_a_pending_identity_rather_than_linking_over_it() {
        let dir = tempfile::tempdir().unwrap();
        let executor = ViaExecutor::new(FakeExecutor::new());
        let vault = open_vault(dir.path());
        executor.rpc().refuse_publish.set(true);
        let _ = confirmed(62)
            .finish(
                &executor,
                &vault.unlocking(pass()),
                this_computer(None, true, Some((0, VaultId([1; 16])))),
                &CLOCK,
                &RANDOM,
            )
            .await;
        let (_events_tx, events) = broadcast::channel(8);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        show_code_alone(&executor, events, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message.contains("already has an identity")),
            "{screen:?}"
        );
        assert!(vault.pending_incepts().unwrap().is_empty());
        assert!(executor.rpc().called("identity.prepareDevice").is_empty());
    }

    /// Where the operating system unlocks without asking, "Accept master key" takes it at once.
    #[tokio::test]
    async fn accepting_the_master_key_where_the_os_unlocks_takes_it_without_asking() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        list_d2(&executor);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: None, .. }),
            "{screen:?}"
        );
        assert_eq!(held_sealed(&vault, &scid).unwrap(), Some(false));
        // Opened here: the executor was asked only for the sealed text, and to forget it.
        let fake = executor.rpc().rpc();
        assert!(fake.called("identity.takeMaster").is_empty());
        assert!(!fake.called("identity.inboxSealed").is_empty());
        assert_eq!(
            fake.called("identity.inboxAck"),
            vec![json!({ "id": "m1" })]
        );
    }

    #[tokio::test]
    async fn sending_again_pushes_the_waiting_master_key_after_the_passphrase() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let (executor, _) = executor_with(&events, &lying_record());
        executor
            .rpc()
            .answer("identity.inboxPut", json!({ "id": "m9", "expires": 99 }));
        let dir = tempfile::tempdir().unwrap();
        let vault = open_vault(dir.path());
        keep_master_and_a_waiting_push(&vault, &scid);
        assert!(public_state_on(Some(&executor), &vault).await.unsent);

        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            retry_send_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let asked = first.await.unwrap().unwrap();
                let wrong = window
                    .step(StepInput::Passphrase {
                        passphrase: "not it at all".into(),
                        confirm: None,
                    })
                    .await;
                let sent = window
                    .step(StepInput::Passphrase {
                        passphrase: PASSPHRASE.into(),
                        confirm: None,
                    })
                    .await;
                [asked, wrong, sent]
            }
        );
        assert_eq!(screens[0], Screen::EnterPassphrase { error: None });
        assert_eq!(screens[1], wrong_passphrase());
        assert_eq!(screens[2], Screen::MasterSent);
        let put = executor.rpc().called("identity.inboxPut");
        assert_eq!(put.len(), 1);
        assert_eq!(put[0]["address"]["keyId"], "d2");
        assert!(!public_state_on(Some(&executor), &vault).await.unsent);
    }

    #[tokio::test]
    async fn sending_again_says_so_when_the_master_key_still_does_not_go() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let (executor, _) = executor_with(&events, &lying_record());
        executor
            .rpc()
            .refuse("identity.inboxPut", 503, "the store is down");
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master_and_a_waiting_push(&vault, &scid);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        retry_send_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        assert_eq!(
            first.await.unwrap().unwrap(),
            Screen::Failed {
                message: STILL_UNSENT.into()
            }
        );
        assert!(public_state_on(Some(&executor), &vault).await.unsent);
    }

    /// Master #0 of `keylog::tests`'s identity kept here, and its push to `d2` on the retry list.
    fn keep_master_and_a_waiting_push(vault: &Arc<DesktopVault>, scid: &str) {
        let master = words::master_key(&words::seed(&words::from_entropy(&[41u8; 16])), 0).unwrap();
        vault
            .unlocking(pass())
            .store_master(scid, 0, Secret::new(master.to_bytes()))
            .unwrap();
        vault
            .unlocking(None)
            .keep_push(&ad4m_identity_client::PendingPush {
                scid: scid.to_string(),
                key_id: "d2".into(),
            })
            .unwrap();
    }

    /// A memory store whose deletes fail while `refusing` is set.
    /// A Secret Service whose keyring is locked once `locked` is set: a read that would unlock
    /// it (and put up the keyring's prompt) fails the test; a read that must not ask answers
    /// that the keyring is locked, as the real store does.
    struct LockedKeyring {
        items: crate::store::MemoryStore,
        locked: Arc<std::sync::atomic::AtomicBool>,
    }

    impl crate::store::SecretStore for LockedKeyring {
        fn kind(&self) -> crate::store::StoreKind {
            crate::store::StoreKind::SecretService
        }
        fn kind_of(&self, _name: &str) -> Result<crate::store::StoreKind, VaultError> {
            Ok(self.kind())
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.items.put(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            assert!(
                !self.locked.load(std::sync::atomic::Ordering::SeqCst),
                "{name} was read with the keyring locked: the person would be asked to unlock it"
            );
            self.items.get(name)
        }
        fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            match self.locked.load(std::sync::atomic::Ordering::SeqCst) {
                true => Err(VaultError::Unavailable("the keyring is locked".into())),
                false => self.items.get(name),
            }
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.items.contains(name)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.items.claim_public(name, bytes)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.items.delete(name)
        }
        fn claim_secret(
            &self,
            name: &str,
            bytes: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.items.claim_secret(name, bytes)
        }
    }

    /// A state read on Linux with the keyring locked: the index reads of the kept and the staged
    /// key ask nobody to unlock it (each runs with the custody folder's lock held), and read as
    /// unknown, so nothing is promoted, taken or forgotten.
    #[tokio::test]
    async fn a_state_read_never_unlocks_a_locked_keyring() {
        let locked = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(LockedKeyring {
                items: crate::store::MemoryStore::as_kind(crate::store::StoreKind::SecretService),
                locked: locked.clone(),
            }),
            PendingIncepts::memory(),
            CHEAP,
        ));
        let events = rotated_log();
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        Vault::store_master(
            &vault.unlocking(pass()),
            &scid,
            0,
            Secret::new(test_master_secret(0)),
        )
        .unwrap();
        Vault::stage_master(
            &vault.unlocking(pass()),
            &scid,
            1,
            Secret::new(test_master_secret(1)),
            &ad4m_identity_client::StageToken([0xc; 16]),
        )
        .unwrap();
        locked.store(true, std::sync::atomic::Ordering::SeqCst);

        let public = public_state_on(Some(&executor), &vault).await;

        assert_eq!(public.holds_master, Some(HoldsMaster { index: None }));
        locked.store(false, std::sync::atomic::Ordering::SeqCst);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
        assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
    }

    struct RefusingDelete {
        items: crate::store::MemoryStore,
        refusing: Arc<std::sync::atomic::AtomicBool>,
    }

    impl crate::store::SecretStore for RefusingDelete {
        fn kind(&self) -> crate::store::StoreKind {
            crate::store::StoreKind::Keychain
        }
        fn kind_of(&self, _name: &str) -> Result<crate::store::StoreKind, VaultError> {
            Ok(self.kind())
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.items.put(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.items.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.items.contains(name)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            if self.refusing.load(std::sync::atomic::Ordering::SeqCst) {
                return Err(VaultError::Unavailable("the keychain is locked".into()));
            }
            self.items.delete(name)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.items.claim_public(name, bytes)
        }
        fn claim_secret(
            &self,
            name: &str,
            bytes: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.items.claim_secret(name, bytes)
        }
        fn put_tagged(
            &self,
            name: &str,
            bytes: &[u8],
            tag: &crate::store::ItemTag,
        ) -> Result<(), VaultError> {
            self.items.put_tagged(name, bytes, tag)
        }
        fn tag_of(&self, name: &str) -> Result<Option<crate::store::ItemTag>, VaultError> {
            self.items.tag_of(name)
        }
        fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
            self.items.rename(from, to)
        }
    }

    /// `identity.status` from now on: speaking for `scid` or for no identity, as `device`.
    fn speaks_as(executor: &ViaExecutor<FakeExecutor>, scid: Option<&str>, device: &str) {
        executor.rpc().answer(
            "identity.status",
            json!({
                "did": scid.map(did_of),
                "deviceKey": device,
                "deviceEnc": ad4m_identity_core::encode_x25519_multikey(&[6u8; 32]),
                "keyId": scid.map(|_| "d1"),
                "revoked": null,
                "head": null,
                "fork": null,
                "store": { "url": "https://store.example", "trusted": true },
            }),
        );
    }

    /// A computer that is `d1` of `log_with_d2`'s identity and keeps its master key, its enc key
    /// and a push still to send. Answers the executor, the identity's SCID, `d1`'s signing key and
    /// the log.
    fn keeper_about_to_leave(
        vault: &Arc<DesktopVault>,
    ) -> (ViaExecutor<FakeExecutor>, String, String, Vec<Event>) {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let (executor, _) = executor_with(&events, &lying_record());
        let scid = events[0].scid.clone();
        let d1 = Signer::key(&KeySigner::new(&[2u8; 32], 0))
            .as_str()
            .to_string();
        speaks_as(&executor, Some(&scid), &d1);
        keep_master_and_a_waiting_push(vault, &scid);
        CustodyEncKey::for_device(vault.shared_store(), &d1).unwrap();
        (executor, scid, d1, events)
    }

    /// `d1` unlinks itself: the log shows it, and the executor speaks for no identity under a new
    /// key.
    fn unlink_lands(executor: &ViaExecutor<FakeExecutor>, mut events: Vec<Event>) {
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let d1 = KeySigner::new(&[2u8; 32], 0);
        events.push(ad4m_identity_core::build::unlink_self(&chain, &"d1".into(), &d1).unwrap());
        executor.rpc().answer("identity.log", log_answer(&events));
        let new_key = Signer::key(&KeySigner::new(&[12u8; 32], 0));
        speaks_as(executor, None, new_key.as_str());
    }

    /// What `vault` holds of the identity: its master key, `d1`'s enc key, pushes to send.
    fn held_of(vault: &Arc<DesktopVault>, scid: &str, d1: &str) -> (bool, bool, usize) {
        (
            vault.holds(scid).unwrap(),
            vault
                .store()
                .contains(&crate::store::enc_item_name(d1).unwrap())
                .unwrap(),
            vault.unlocking(None).pending_pushes().unwrap().len(),
        )
    }

    #[tokio::test]
    async fn a_self_unlink_deletes_the_master_key_once_it_has_landed() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid, d1, events) = keeper_about_to_leave(&vault);
        // Before the unlink: the key leaving is noted and everything stays, as it does when the
        // unlink then fails.
        forget_unlinked_on(&executor, &vault).await.unwrap();
        forget_unlinked_on(&executor, &vault).await.unwrap();
        assert_eq!(held_of(&vault, &scid, &d1), (true, true, 1));
        assert!(!public_state_on(Some(&executor), &vault).await.master_left);

        unlink_lands(&executor, events);
        // The state says the key is still here, and deletes nothing.
        assert!(public_state_on(Some(&executor), &vault).await.master_left);
        assert_eq!(held_of(&vault, &scid, &d1), (true, true, 1));

        forget_unlinked_on(&executor, &vault).await.unwrap();
        assert_eq!(held_of(&vault, &scid, &d1), (false, false, 0));
        assert!(vault.leaving().unwrap().is_empty());
        assert!(!public_state_on(Some(&executor), &vault).await.master_left);
    }

    /// A rotation here staged a key and did not promote it (its promote failed) before the
    /// unlink: the staged key goes with the kept one.
    #[tokio::test]
    async fn a_self_unlink_deletes_a_staged_master_key_too() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid, d1, events) = keeper_about_to_leave(&vault);
        Vault::stage_master(
            &vault.unlocking(None),
            &scid,
            1,
            Secret::new(test_master_secret(1)),
            &ad4m_identity_client::StageToken([0xb; 16]),
        )
        .unwrap();
        forget_unlinked_on(&executor, &vault).await.unwrap();
        unlink_lands(&executor, events);

        forget_unlinked_on(&executor, &vault).await.unwrap();
        assert_eq!(held_of(&vault, &scid, &d1), (false, false, 0));
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
        assert!(!vault
            .store()
            .contains(&crate::store::staged_name(&scid))
            .unwrap());
    }

    #[tokio::test]
    async fn a_master_key_that_cannot_be_deleted_stays_offered_for_deleting() {
        let refusing = Arc::new(std::sync::atomic::AtomicBool::new(true));
        let vault = Arc::new(DesktopVault::new(
            Box::new(RefusingDelete {
                items: crate::store::MemoryStore::as_kind(crate::store::StoreKind::Keychain),
                refusing: refusing.clone(),
            }),
            PendingIncepts::memory(),
        ));
        let (executor, scid, d1, events) = keeper_about_to_leave(&vault);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        unlink_lands(&executor, events);

        let failed = forget_unlinked_on(&executor, &vault).await.unwrap_err();
        assert!(failed.contains("the keychain is locked"), "{failed}");
        assert!(vault.holds(&scid).unwrap());
        assert!(public_state_on(Some(&executor), &vault).await.master_left);

        refusing.store(false, std::sync::atomic::Ordering::SeqCst);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        assert_eq!(held_of(&vault, &scid, &d1), (false, false, 0));
        assert!(!public_state_on(Some(&executor), &vault).await.master_left);
    }

    /// The custody folder is shared by every account on the computer: a note whose key the log
    /// still lists as standing is not a reason to delete, whoever asks.
    #[tokio::test]
    async fn a_noted_key_the_log_still_lists_keeps_its_master_key() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid, d1, _events) = keeper_about_to_leave(&vault);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        // Another account's executor, which speaks for no identity.
        speaks_as(&executor, None, &d1);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        assert_eq!(held_of(&vault, &scid, &d1), (true, true, 1));
        assert!(!public_state_on(Some(&executor), &vault).await.master_left);
    }

    /// Noting the key before an unlink is not held up by an older identity's key that cannot be
    /// deleted; that one stays listed to delete.
    #[tokio::test]
    async fn a_failing_old_delete_does_not_hold_up_noting_the_next_unlink() {
        let refusing = Arc::new(std::sync::atomic::AtomicBool::new(true));
        let vault = Arc::new(DesktopVault::new(
            Box::new(RefusingDelete {
                items: crate::store::MemoryStore::as_kind(crate::store::StoreKind::Keychain),
                refusing,
            }),
            PendingIncepts::memory(),
        ));
        let (executor, scid, d1, events) = keeper_about_to_leave(&vault);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        unlink_lands(&executor, events);
        forget_unlinked_on(&executor, &vault).await.unwrap_err();

        // Linked to another identity since.
        speaks_as(&executor, Some(LINKED_SCID), &d1);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        let noted: Vec<String> = vault
            .leaving()
            .unwrap()
            .into_iter()
            .map(|l| l.scid)
            .collect();
        assert_eq!(noted, vec![scid.clone(), LINKED_SCID.to_string()]);
        assert!(public_state_on(Some(&executor), &vault).await.master_left);
    }

    /// A leaving note covers the master key kept when it was written. The custody folder is shared:
    /// where another account links the identity again and keeps its master key before a failed
    /// delete is tried again, that key is not the note's to delete.
    #[tokio::test]
    async fn a_master_key_stored_after_the_leaving_note_is_not_deleted() {
        let refusing = Arc::new(std::sync::atomic::AtomicBool::new(true));
        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(RefusingDelete {
                items: crate::store::MemoryStore::as_kind(crate::store::StoreKind::Keychain),
                refusing: refusing.clone(),
            }),
            PendingIncepts::memory(),
            CHEAP,
        ));
        let (executor, scid, d1, events) = keeper_about_to_leave(&vault);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        unlink_lands(&executor, events);
        forget_unlinked_on(&executor, &vault).await.unwrap_err();

        vault
            .unlocking(Some(Secret::new("a passphrase of length".to_string())))
            .store_master(&scid, 0, Secret::new([41u8; 32]))
            .unwrap();
        refusing.store(false, std::sync::atomic::Ordering::SeqCst);
        assert!(!public_state_on(Some(&executor), &vault).await.master_left);
        forget_unlinked_on(&executor, &vault).await.unwrap();
        // The old key's own enc key goes; the master key and what waits to be sent of it stay.
        assert_eq!(held_of(&vault, &scid, &d1), (true, false, 1));
        assert!(vault.leaving().unwrap().is_empty());
    }

    /// The read looks this computer's enc key up and never makes one: on a new or re-keyed
    /// executor, opening Settings puts nothing in the store. A step makes it.
    #[tokio::test]
    async fn a_state_read_makes_no_enc_key() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let fake = FakeExecutor::new();
        let device_key = Signer::key(&fake.device).as_str().to_string();
        let item = crate::store::enc_item_name(&device_key).unwrap();
        let public = public_state_reached(fake, &device_key, &vault).await;
        assert_eq!(public.blocked, None);
        assert!(!vault.store().contains(&item).unwrap());

        with_enc_key(FakeExecutor::new(), &device_key, &vault)
            .await
            .unwrap();
        assert!(vault.store().contains(&item).unwrap());
    }

    /// A key the log lists and the store no longer keeps is still reported lost by a read, which
    /// does not make another in its place.
    #[tokio::test]
    async fn a_state_read_reports_a_lost_enc_key_without_making_another() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let lost = ad4m_identity_core::encode_x25519_multikey(&[5u8; 32]);
        let (fake, scid) = joined_fake(lost);
        let device_key = Signer::key(&fake.device).as_str().to_string();
        let public = public_state_reached(fake, &device_key, &vault).await;
        assert_eq!(public.did, Some(did_of(&scid)));
        assert!(public.enc_mismatch);
        assert!(!public.master_waiting);
        assert!(public.devices.is_empty());
        assert!(!vault
            .store()
            .contains(&crate::store::enc_item_name(&device_key).unwrap())
            .unwrap());
    }

    #[tokio::test]
    async fn a_log_listing_an_enc_key_this_computer_lost_says_to_revoke_and_link_again() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let lost = ad4m_identity_core::encode_x25519_multikey(&[5u8; 32]);
        let (executor, scid) = joined_executor(&vault, Some(lost));
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(public.enc_mismatch);
        // The key sealed to the lost enc key does not open here, so it is not shown as waiting.
        assert!(!public.master_waiting);
        assert_eq!(public.holds_master, None);

        // Taking it, or asking for it again, says what to do instead.
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message == ENC_MISMATCH),
            "{screen:?}"
        );
        let screen = ask_master_on(&executor, &vault).await;
        assert!(
            matches!(&screen, Screen::Failed { message } if message == ENC_MISMATCH),
            "{screen:?}"
        );
        assert!(executor
            .rpc()
            .rpc()
            .called("identity.postRequest")
            .is_empty());
        assert!(!vault.holds(&scid).unwrap());
    }

    /// A computer that lost its enc key and also owes the record a mark for the key it keeps: a
    /// mark it makes cannot help a computer that cannot open its record, so "Take the master key"
    /// says to revoke and link again rather than repair the mark ([`repair_mark_on`]).
    #[tokio::test]
    async fn a_lost_enc_key_is_said_before_an_owed_mark_is_repaired() {
        use ad4m_identity_client::{CustodyNote, NoteToken};
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let lost = ad4m_identity_core::encode_x25519_multikey(&[5u8; 32]);
        let (executor, scid) = joined_executor(&vault, Some(lost));
        let flow = vault.unlocking(None);
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        flow.store_master(
            &scid,
            0,
            Secret::new(words::master_key(&seed, 0).unwrap().to_bytes()),
        )
        .unwrap();
        let owed = CustodyNote::MarkOwed {
            index: 0,
            epoch: flow.custody_epoch(&scid).unwrap(),
            token: NoteToken([7; 16]),
            acquired: true,
            recovery: None,
            restores: None,
        };
        assert!(flow
            .swap_custody_note(&scid, "d2", None, Some(&owed))
            .unwrap());
        drop(flow);
        assert!(receipt_owed(&vault, &scid, Some("d2")));

        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message == ENC_MISMATCH),
            "{screen:?}"
        );
        let fake = executor.rpc().rpc();
        assert!(fake.called("identity.recordPut").is_empty());
        assert!(receipt_owed(&vault, &scid, Some("d2")));
    }

    #[test]
    fn the_new_steps_and_inputs_cross_ipc_in_their_wire_form() {
        for (text, step) in [
            (r#"{"kind":"scan-device"}"#, IdentityStep::ScanDevice),
            (r#"{"kind":"show-code"}"#, IdentityStep::ShowCode),
            (r#"{"kind":"take-master"}"#, IdentityStep::TakeMaster),
            (r#"{"kind":"ask-master"}"#, IdentityStep::AskMaster),
            (
                r#"{"kind":"answer-request","id":"r1"}"#,
                IdentityStep::AnswerRequest { id: "r1".into() },
            ),
            (
                r#"{"kind":"rename","keyId":"d2"}"#,
                IdentityStep::Rename {
                    key_id: "d2".into(),
                },
            ),
        ] {
            assert_eq!(serde_json::from_str::<IdentityStep>(text).unwrap(), step);
        }
        // A bare confirm (a node offer) keeps nothing and names nothing.
        let input: StepInput = serde_json::from_str(r#"{"kind":"confirm"}"#).unwrap();
        assert!(matches!(
            input,
            StepInput::Confirm {
                name: None,
                keep_master: false,
                this_name: None
            }
        ));
        let input: StepInput = serde_json::from_str(
            r#"{"kind":"confirm","name":"Desk","keepMaster":true,"thisName":"Laptop"}"#,
        )
        .unwrap();
        assert!(matches!(
            input,
            StepInput::Confirm { keep_master: true, ref name, ref this_name }
                if name.as_deref() == Some("Desk") && this_name.as_deref() == Some("Laptop")
        ));
        for (text, debug) in [
            (r#"{"kind":"code","code":"coasys:device:1:x"}"#, "code"),
            (r#"{"kind":"wait-link"}"#, "wait-link"),
            (r#"{"kind":"wait-join"}"#, "wait-join"),
            (r#"{"kind":"accept"}"#, "accept"),
            (r#"{"kind":"answer","passphrase":"secret words"}"#, "answer"),
            (r#"{"kind":"name","name":"Desk"}"#, "name"),
        ] {
            let input: StepInput = serde_json::from_str(text).unwrap();
            assert_eq!(format!("{input:?}"), debug);
        }
        let screen = serde_json::to_value(Screen::Match {
            code: "R7K Q2M".into(),
            hint: None,
            can_keep: true,
            own_name: true,
            bot: false,
            browser: false,
        })
        .unwrap();
        assert_eq!(
            (&screen["screen"], &screen["canKeep"], &screen["ownName"]),
            (&json!("match"), &json!(true), &json!(true))
        );
        assert_eq!(screen["browser"], false);
        let screen = serde_json::to_value(Screen::Request {
            id: "r1".into(),
            kind: "send-master",
            key_id: "d2".into(),
            fingerprint: "ABCD EFGH".into(),
            code: "R7K Q2M".into(),
            device: "Phone".into(),
            targets: vec![],
            passphrase: true,
            error: None,
        })
        .unwrap();
        assert_eq!(screen["screen"], "request");
        assert_eq!(screen["kind"], "send-master");
        assert_eq!(
            (&screen["keyId"], &screen["fingerprint"], &screen["code"]),
            (&json!("d2"), &json!("ABCD EFGH"), &json!("R7K Q2M"))
        );
        let screen = serde_json::to_value(Screen::DeviceCode {
            code: "c".into(),
            qr_svg: "<svg/>".into(),
            expires: 5,
        })
        .unwrap();
        assert_eq!(
            (&screen["screen"], &screen["qrSvg"]),
            (&json!("device-code"), &json!("<svg/>"))
        );
        let screen = serde_json::to_value(Screen::DeviceMatch {
            code: "R7K Q2M".into(),
            did: "did:scid:x".into(),
            needs_accept: true,
            accepted: false,
            confirmed: true,
        })
        .unwrap();
        assert_eq!(
            screen,
            json!({
                "screen": "device-match", "code": "R7K Q2M", "did": "did:scid:x",
                "needsAccept": true, "accepted": false, "confirmed": true,
            })
        );
    }

    #[test]
    fn the_word_steps_cross_ipc_in_their_wire_form_and_never_print_the_words() {
        for (text, step) in [
            (r#"{"kind":"rotate-master"}"#, IdentityStep::RotateMaster),
            (r#"{"kind":"restore"}"#, IdentityStep::Restore),
            (r#"{"kind":"remove-master"}"#, IdentityStep::RemoveMaster),
        ] {
            assert_eq!(serde_json::from_str::<IdentityStep>(text).unwrap(), step);
        }
        let phrase = phrase_of(41);
        for (text, debug) in [
            (
                json!({ "kind": "twelve-words", "words": phrase }).to_string(),
                "twelve-words",
            ),
            (
                r#"{"kind":"lock-out","keyIds":["d2"],"name":"Laptop"}"#.into(),
                "lock-out",
            ),
            (r#"{"kind":"remove"}"#.into(), "remove"),
        ] {
            let input: StepInput = serde_json::from_str(&text).unwrap();
            let printed = format!("{input:?}");
            assert!(printed.contains(debug), "{printed}");
            for word in phrase.split(' ') {
                assert!(!printed.contains(word), "{printed}");
            }
        }
        let StepInput::LockOut {
            key_ids,
            name,
            since,
        } = serde_json::from_str(r#"{"kind":"lock-out","keyIds":["d2"],"name":"Laptop"}"#).unwrap()
        else {
            panic!("expected lock-out");
        };
        assert_eq!(
            (key_ids, name, since),
            (vec!["d2".to_string()], Some("Laptop".into()), None)
        );
        // The time the locked-out devices stopped being trusted, and the retry's.
        let StepInput::LockOut { since, .. } =
            serde_json::from_str(r#"{"kind":"lock-out","keyIds":["d2"],"since":1700000000000}"#)
                .unwrap()
        else {
            panic!("expected lock-out");
        };
        assert_eq!(since, Some(1_700_000_000_000));
        let retry: StepInput =
            serde_json::from_str(r#"{"kind":"retry-revoke","since":1700000000000}"#).unwrap();
        assert!(matches!(
            retry,
            StepInput::RetryRevoke {
                since: Some(1_700_000_000_000)
            }
        ));
        let retry: StepInput = serde_json::from_str(r#"{"kind":"retry-revoke"}"#).unwrap();
        assert!(matches!(retry, StepInput::RetryRevoke { since: None }));
        // A revoke from a window that offers no choice rotates nothing.
        let input: StepInput = serde_json::from_str(r#"{"kind":"revoke"}"#).unwrap();
        assert!(matches!(input, StepInput::Revoke { rotate: false, .. }));
        let input: StepInput = serde_json::from_str(r#"{"kind":"revoke","rotate":true}"#).unwrap();
        assert!(matches!(input, StepInput::Revoke { rotate: true, .. }));
        let screen = serde_json::to_value(Screen::RestoreDevices {
            did: "did:scid:x".into(),
            devices: vec![RestoreDevice {
                key_id: "d2".into(),
                name: Some("Phone".into()),
                kind: None,
                lock_out: true,
            }],
            note: None,
        })
        .unwrap();
        assert_eq!(screen["screen"], "restore-devices");
        assert_eq!(
            (
                &screen["devices"][0]["keyId"],
                &screen["devices"][0]["lockOut"]
            ),
            (&json!("d2"), &json!(true))
        );
        let screen = serde_json::to_value(Screen::EnterWords {
            purpose: "rotate",
            error: None,
            position: None,
        })
        .unwrap();
        assert_eq!(
            (&screen["screen"], &screen["purpose"]),
            (&json!("enter-words"), &json!("rotate"))
        );
        let restored = Screen::Restored {
            did: "did:scid:x".into(),
            name: "Laptop".into(),
            key_id: "d3".into(),
            revoked: vec!["d1".into()],
            note: None,
        };
        let screen = serde_json::to_value(&restored).unwrap();
        assert_eq!(
            (&screen["screen"], &screen["keyId"]),
            (&json!("restored"), &json!("d3"))
        );
        assert_eq!(
            serde_json::to_value(Screen::MasterRemoved).unwrap()["screen"],
            "master-removed"
        );
        let rotated = Screen::MasterRotated {
            index: 1,
            revoked: vec![],
            note: None,
        };
        assert_eq!(
            serde_json::to_value(&rotated).unwrap()["screen"],
            "master-rotated"
        );
        for done in [rotated, restored, Screen::MasterRemoved] {
            assert_eq!(done.outcome(), Some(StepOutcome::Done), "{done:?}");
        }
        for open in [
            Screen::EnterWords {
                purpose: "rotate",
                error: None,
                position: None,
            },
            Screen::RemoveMaster { error: None },
        ] {
            assert_eq!(open.outcome(), None, "{open:?}");
        }
    }

    #[test]
    fn a_refused_word_is_named_by_its_place_and_never_by_what_was_typed() {
        let phrase = phrase_of(41);
        let mut typed: Vec<String> = phrase.split(' ').map(str::to_string).collect();
        let real = typed[2].clone();
        // One letter off: the word list's nearest word is the real one.
        typed[2] = format!("{}q", &real[..real.len() - 1]);
        let e = words::parse(&typed.join(" ")).unwrap_err();
        let (message, position) = words_refused(&e);
        assert_eq!(position, Some(3));
        assert!(message.contains("Word 3"), "{message}");
        assert!(
            !message.contains(&typed[2]) && !message.contains(&real),
            "{message}"
        );
        let Screen::Failed { message } = failed(&ClientError::Words(e)) else {
            panic!("expected a failure");
        };
        assert!(
            !message.contains(&typed[2]) && !message.contains(&real),
            "{message}"
        );
        let short = words::parse("abandon ability").unwrap_err();
        assert!(words_refused(&short).0.contains("2 words"));
    }

    #[test]
    fn a_foreign_answer_ends_its_sentence_before_the_next_one() {
        // As the executor answers an agent language with no identity log (seen on a real computer).
        let answer = ClientError::Rpc(RpcError {
            code: 503,
            message: "unavailable: the agent language does not serve identity-append".into(),
        });
        let Screen::Failed { message } = unfinished(&answer) else {
            unreachable!()
        };
        // The executor's words stay in the log: the screen says what to do, in sentences.
        assert!(
            message.contains("isn't answering. Try again in a moment. Trying again finishes"),
            "{message}"
        );
        assert!(!message.contains("identity-append"), "{message}");
        let Screen::Failed { message } = failed(&answer) else {
            unreachable!()
        };
        assert_eq!(
            message,
            "The identity service isn't answering. Try again in a moment."
        );

        // A message that ends its own sentence still shows none of its words.
        let stopped = ClientError::Rpc(RpcError {
            code: 500,
            message: "The log is full!".into(),
        });
        let Screen::Failed { message } = failed(&stopped) else {
            unreachable!()
        };
        assert!(!message.contains("log is full"), "{message}");
    }

    #[test]
    fn a_count_refusal_says_word_for_one_and_words_for_more() {
        let count = |typed: &str| words_refused(&words::parse(typed).unwrap_err()).0;
        assert_eq!(
            count("abandon"),
            "That's 1 word. Enter all 12 words in order."
        );
        assert_eq!(
            count("abandon ability"),
            "That's 2 words. Enter all 12 words in order."
        );
        assert_eq!(
            count(&["abandon"; 13].join(" ")),
            "That's 13 words. Enter all 12 words in order."
        );
    }

    /// The 12 words of `entropy`, as a person types them.
    fn phrase_of(entropy: u8) -> String {
        words::from_entropy(&[entropy; 16]).words().join(" ")
    }

    /// A fake executor behind the custody enc adapter, as [`connect`] puts it.
    type Adapted = ViaExecutor<WithEncKey<FakeExecutor>>;

    /// `fake` behind the custody enc adapter, with an enc key of its own and nothing in its
    /// sealed inbox: the adapter answers the master key waiting and the inbox from that.
    fn adapted(fake: FakeExecutor) -> Adapted {
        fake.answer("identity.inboxSealed", json!([]));
        let enc = ad4m_identity_client::SoftEncKey::new(ad4m_identity_core::X25519Secret::from(
            [8u8; 32],
        ));
        ViaExecutor::new(WithEncKey::new(fake, Box::new(enc), Box::new(SystemClock)))
    }

    /// An executor that speaks for the identity `events` make (this computer its `d1`) and serves
    /// that log, with no record, no request and nothing in the inbox.
    fn executor_of(events: &[Event]) -> Adapted {
        let fake = FakeExecutor::new();
        let scid = events[0].scid.clone();
        fake.answer(
            "identity.log",
            json!({ "did": did_of(&scid), "events": events, "head": null, "fork": null }),
        );
        fake.answer("identity.record", Value::Null);
        fake.answer("identity.requests", json!([]));
        *fake.held.borrow_mut() = Some(scid);
        adapted(fake)
    }

    /// Master `index` of the words of `log_with_d2`, kept in `vault`.
    fn keep_master(vault: &DesktopVault, scid: &str, index: u32) {
        Vault::store_master(
            &vault.unlocking(None),
            scid,
            index,
            Secret::new(test_master_secret(index)),
        )
        .unwrap();
    }

    /// The receipt a take leaves on this computer's custody note (`d1`'s) for master `index`: only
    /// one for the kept index lets a holder mark say this computer holds it.
    fn keep_receipt(vault: &DesktopVault, scid: &str, index: u32) {
        let flow = vault.unlocking(None);
        let receipt = ad4m_identity_client::CustodyNote::MarkOwed {
            index,
            epoch: flow.custody_epoch(scid).unwrap(),
            token: ad4m_identity_client::NoteToken([5; 16]),
            acquired: true,
            recovery: None,
            restores: None,
        };
        assert!(flow
            .swap_custody_note(scid, "d1", None, Some(&receipt))
            .unwrap());
    }

    /// A take after a rotation, with the record's recovery key still attested by the rotated-out
    /// master ([`Taken::record_pending`]): the master just taken re-attests it and writes the
    /// mark, and only then is the message acknowledged. While that write fails, the message stays.
    #[tokio::test]
    async fn a_take_whose_record_mark_is_owed_is_completed_by_the_master() {
        use ad4m_identity_client::EncKey;
        use ad4m_identity_core::record as core_record;
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        let fake = executor.rpc().rpc();
        let events: Vec<Event> = fake.canned.borrow()["identity.log"]["events"]
            .as_array()
            .unwrap()
            .iter()
            .map(|e| Event::from_json(e).unwrap())
            .collect();
        // The record as written before the rotation: its recovery key attested by master #0.
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let first_master = KeySigner::new(&words::master_key(&seed, 0).unwrap().to_bytes(), 0);
        let recovery = core_record::attest_recovery_key(
            &chain,
            ad4m_identity_core::x25519_multikey_of(&ad4m_identity_core::X25519Secret::from(
                [9u8; 32],
            )),
            &core_record::Seen::default(),
            &first_master,
        )
        .unwrap();
        let mut record = core_record::PrivateRecord::default();
        record.devices.insert("d2".into(), named("Laptop"));
        let sealed = core_record::seal_record(
            &chain,
            1,
            &record,
            Some(recovery),
            &KeySigner::new(&[2u8; 32], 0),
            &mut Fixed(7),
        )
        .unwrap();
        let receipt =
            core_record::sign_receipt(&scid, &sealed, &chain.head(), CLOCK.now(), &store_key())
                .unwrap();

        let rotated = rotated_unlinking(&events, &[]);
        let d2 = Signer::key(&KeySigner::new(&[4u8; 32], 0));
        let enc = CustodyEncKey::for_device(vault.shared_store(), d2.as_str())
            .unwrap()
            .enc();
        fake.answer("identity.log", log_answer(&rotated));
        fake.answer(
            "identity.record",
            json!({ "record": sealed, "receipt": receipt }),
        );
        fake.keep_puts(&rotated);
        fake.answer(
            "identity.inboxSealed",
            sealed_master(&rotated, enc.as_str(), 1),
        );
        // The executor signs this computer's holder fact.
        *fake.held.borrow_mut() = Some(scid.clone());
        fake.refuse("identity.recordPut", 503, "the store is down");

        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: Some(note), .. } if note == TAKEN_NOT_LISTED),
            "{screen:?}"
        );
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        assert!(fake.called("identity.inboxAck").is_empty());

        fake.refusals.borrow_mut().remove("identity.recordPut");
        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: None, .. }),
            "{screen:?}"
        );
        assert_eq!(
            fake.called("identity.inboxAck"),
            vec![json!({ "id": "m1" })]
        );
        let opened_record = record::read(&executor, &vault.unlocking(None), &did_of(&scid))
            .await
            .unwrap()
            .unwrap();
        let own = &opened_record.record.devices["d2"];
        assert_eq!((own.holds_master, own.master_index), (Holds::Yes, Some(1)));
        assert!(opened_record.recovery.is_some());
    }

    /// Keeping a key owes its mark before anything is written, so a run that stops between the
    /// two loses nothing: a later run writes the mark from the key the vault keeps, with no
    /// unlock of the master, and owes it no more.
    #[tokio::test]
    async fn an_owed_holder_mark_is_written_by_a_later_run_and_owed_no_more() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d1".into(), named("This computer"));
        let (executor, did) = executor_with(&events, &record);
        executor.rpc().keep_puts(&events);
        let dir = tempfile::tempdir().unwrap();
        let keychain = Arc::new(crate::store::MemoryStore::as_kind(
            crate::store::StoreKind::Keychain,
        ));
        let run = || {
            Arc::new(DesktopVault::with_kdf(
                Box::new(keychain.clone()),
                PendingIncepts::file(dir.path()),
                CHEAP,
            ))
        };
        // The first run keeps the key, notes its receipt and stops.
        let first = run();
        keep_master(&first, &scid, 0);
        keep_receipt(&first, &scid, 0);
        drop(first);

        let later = run();
        assert!(later.mark_owed(&scid).unwrap());
        write_owed_mark(&executor, &later, &later.unlocking(None), &did).await;
        assert!(!later.mark_owed(&scid).unwrap());
        let opened = record::read(&executor, &later.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        let own = &opened.record.devices["d1"];
        assert_eq!((own.holds_master, own.master_index), (Holds::Yes, Some(0)));
        // Nothing owed: nothing written.
        let puts = executor.rpc().called("identity.recordPut").len();
        write_owed_mark(&executor, &later, &later.unlocking(None), &did).await;
        assert_eq!(executor.rpc().called("identity.recordPut").len(), puts);
    }

    /// A key kept with no receipt on this computer's custody note can be another device's on a
    /// shared vault: the owed write says nothing about this computer holding it.
    #[tokio::test]
    async fn an_owed_mark_with_no_receipt_does_not_say_this_computer_holds_the_key() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d1".into(), named("This computer"));
        let (executor, did) = executor_with(&events, &record);
        executor.rpc().keep_puts(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);

        write_owed_mark(&executor, &vault, &vault.unlocking(None), &did).await;
        let opened = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(opened.record.devices["d1"].holds_master, Holds::No);
    }

    /// A sealed key whose mark needs the master's signature (a rotation left the recovery key to
    /// attest again) stays owed where no passphrase is at hand, and is written by the next step
    /// that takes it.
    #[tokio::test]
    async fn a_sealed_keys_owed_reattestation_is_written_once_a_step_has_the_passphrase() {
        use ad4m_identity_core::record as core_record;
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let chain = ad4m_identity_core::fold(&events).unwrap();
        // The record as written before the rotation: its recovery key attested by master #0.
        let first_master = KeySigner::new(&words::master_key(&seed, 0).unwrap().to_bytes(), 0);
        let recovery = core_record::attest_recovery_key(
            &chain,
            ad4m_identity_core::x25519_multikey_of(&ad4m_identity_core::X25519Secret::from(
                [9u8; 32],
            )),
            &core_record::Seen::default(),
            &first_master,
        )
        .unwrap();
        let mut record = core_record::PrivateRecord::default();
        record.devices.insert("d1".into(), named("This computer"));
        let sealed = core_record::seal_record(
            &chain,
            1,
            &record,
            Some(recovery),
            &KeySigner::new(&[2u8; 32], 0),
            &mut Fixed(7),
        )
        .unwrap();
        let receipt =
            core_record::sign_receipt(&scid, &sealed, &chain.head(), CLOCK.now(), &store_key())
                .unwrap();
        let rotated = rotated_unlinking(&events, &["d2"]);
        let (executor, did) = executor_with(&rotated, &core_record::PrivateRecord::default());
        executor.rpc().answer(
            "identity.record",
            json!({ "record": sealed, "receipt": receipt }),
        );
        executor.rpc().keep_puts(&rotated);

        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(crate::store::MemoryStore::as_kind(
                crate::store::StoreKind::File,
            )),
            PendingIncepts::memory(),
            CHEAP,
        ));
        let passphrase = || Some(Secret::new("a passphrase of length".to_string()));
        Vault::store_master(
            &vault.unlocking(passphrase()),
            &scid,
            1,
            Secret::new(words::master_key(&seed, 1).unwrap().to_bytes()),
        )
        .unwrap();
        keep_receipt(&vault, &scid, 1);

        write_owed_mark(&executor, &vault, &vault.unlocking(None), &did).await;
        assert!(vault.mark_owed(&scid).unwrap());
        assert!(executor.rpc().called("identity.recordPut").is_empty());

        write_owed_mark(&executor, &vault, &vault.unlocking(passphrase()), &did).await;
        assert!(!vault.mark_owed(&scid).unwrap());
        let opened = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        let own = &opened.record.devices["d1"];
        assert_eq!((own.holds_master, own.master_index), (Holds::Yes, Some(1)));
        assert!(opened.recovery.is_some());
    }

    /// The event each `identity.publish` carried.
    fn published(executor: &Adapted) -> Vec<Event> {
        executor
            .rpc()
            .rpc()
            .called("identity.publish")
            .iter()
            .map(|p| Event::from_json(&p["events"][0]).unwrap())
            .collect()
    }

    /// Every string a screen carries, keys left out.
    fn strings_of(value: &Value, into: &mut Vec<String>) {
        match value {
            Value::String(s) => into.push(s.clone()),
            Value::Array(items) => items.iter().for_each(|v| strings_of(v, into)),
            Value::Object(fields) => fields.values().for_each(|v| strings_of(v, into)),
            _ => {}
        }
    }

    /// No screen carries a word of the phrase, two of its words together, or what was `typed` in
    /// a word's place.
    fn shows_no_word(screens: &[Screen], phrase: &str, typed: &[&str]) {
        let words: Vec<&str> = phrase.split(' ').collect();
        for screen in screens {
            let mut strings = Vec::new();
            strings_of(&serde_json::to_value(screen).unwrap(), &mut strings);
            for s in strings {
                assert!(!words.contains(&s.as_str()), "{s}");
                for pair in words.windows(2) {
                    assert!(!s.contains(&pair.join(" ")), "{s}");
                }
                for t in typed {
                    assert!(!s.contains(t), "{s}");
                }
            }
        }
    }

    #[tokio::test]
    async fn rotating_the_master_key_asks_again_for_words_that_are_not_the_identitys() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let mut typo: Vec<String> = phrase.split(' ').map(str::to_string).collect();
        typo[2] = "zzzq".into();
        let typo = typo.join(" ");
        let other = phrase_of(9);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                for words in [&typo, &other] {
                    shown.push(
                        window
                            .step(StepInput::TwelveWords {
                                words: words.clone().into(),
                            })
                            .await,
                    );
                }
                // Nothing is published for words that are not the identity's.
                assert_eq!(ex.rpc().rpc().publishes.get(), 0);
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(
                &screens[0],
                Screen::EnterWords {
                    purpose: "rotate",
                    error: None,
                    ..
                }
            ),
            "{:?}",
            screens[0]
        );
        assert!(
            matches!(&screens[1], Screen::EnterWords { position: Some(3), error: Some(m), .. } if m.contains("Word 3")),
            "{:?}",
            screens[1]
        );
        assert!(
            matches!(&screens[2], Screen::EnterWords { position: None, error: Some(m), .. } if m == NOT_THESE_WORDS),
            "{:?}",
            screens[2]
        );
        assert!(
            matches!(&screens[3], Screen::MasterRotated { index: 1, revoked, .. } if revoked.is_empty()),
            "{:?}",
            screens[3]
        );
        // One rotation, to master #1, which this computer keeps now.
        let rotations = published(&executor);
        assert_eq!(rotations.len(), 1);
        assert!(matches!(rotations[0].op, Op::Rotate { .. }));
        let mut log = events.clone();
        log.extend(rotations);
        ad4m_identity_core::fold(&log).unwrap();
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        shows_no_word(&screens, &phrase, &["zzzq"]);
    }

    /// An executor that speaks for the identity of `log_with_d2`, whose master key this vault
    /// keeps, with a head from its store: one that can open an offer.
    fn holder_with_head() -> (Adapted, Arc<DesktopVault>) {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        executor.rpc().rpc().answer(
            "identity.log",
            json!({
                "did": did_of(&scid),
                "events": events,
                "head": { "scid": scid, "seq": events.len() - 1, "hash": "h", "time": 0, "store": "did:key:zStore", "sig": "s" },
                "fork": null,
            }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        (executor, vault)
    }

    #[tokio::test]
    async fn adding_a_bot_opens_a_bot_offer_through_the_link_of_a_device() {
        let step: IdentityStep = serde_json::from_value(json!({ "kind": "add-bot" })).unwrap();
        assert!(matches!(step, IdentityStep::AddBot));
        let (executor, vault) = holder_with_head();
        // The store lists no offer: the wait ends as the offer did.
        executor.rpc().rpc().answer("identity.offers", json!([]));
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (offer, ended)) = tokio::join!(
            link_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Bot
            ),
            async {
                let offer = first.await.unwrap().unwrap();
                (offer, window.step(StepInput::WaitClaim).await)
            }
        );
        assert!(
            matches!(&offer, Screen::Offer { bot: true, link, .. } if link.contains("coasys:offer:1:")),
            "{offer:?}"
        );
        let opened = executor.rpc().rpc().called("identity.openOffer");
        assert_eq!(opened.len(), 1);
        assert_eq!(opened[0]["signedOffer"]["offer"]["kind"], "bot");
        assert!(matches!(&ended, Screen::Failed { .. }), "{ended:?}");
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    #[test]
    fn the_add_hosted_device_step_and_its_screens_cross_ipc_in_the_windows_shapes() {
        let step: IdentityStep = serde_json::from_value(
            json!({ "kind": "add-hosted-device", "host": { "kind": "address", "url": "h.example.org" } }),
        )
        .unwrap();
        assert!(matches!(
            &step,
            IdentityStep::AddHostedDevice { host: crate::hosted::HostChoice::Address { url }, invite: None } if url == "h.example.org"
        ));
        let coasys: IdentityStep = serde_json::from_value(
            json!({ "kind": "add-hosted-device", "host": { "kind": "coasys" } }),
        )
        .unwrap();
        assert!(matches!(
            coasys,
            IdentityStep::AddHostedDevice {
                host: crate::hosted::HostChoice::Coasys,
                invite: None
            }
        ));
        let input: StepInput =
            serde_json::from_value(json!({ "kind": "invite", "code": "https://x#abc" })).unwrap();
        assert!(matches!(&input, StepInput::Invite { code } if code == "https://x#abc"));
        // The invite is a credential: the debug form never prints it.
        assert_eq!(format!("{input:?}"), "invite");
        assert_eq!(
            serde_json::to_value(Screen::HostInvite {
                host: "Coasys".into(),
                address: "https://cloud.coasys.app".into(),
                error: None
            })
            .unwrap(),
            json!({ "screen": "host-invite", "host": "Coasys",
                    "address": "https://cloud.coasys.app", "error": null })
        );
        assert_eq!(
            serde_json::to_value(Screen::HostJoining {
                host: "H".into(),
                address: "https://h.example".into()
            })
            .unwrap(),
            json!({ "screen": "host-joining", "host": "H", "address": "https://h.example" })
        );
        assert_eq!(
            serde_json::to_value(Screen::HostMatch {
                code: "R7K Q2M".into(),
                host: "H".into(),
                address: "https://h.example".into()
            })
            .unwrap(),
            json!({ "screen": "host-match", "code": "R7K Q2M", "host": "H",
                    "address": "https://h.example" })
        );
        let added = Screen::HostedAdded {
            host: "H".into(),
            active: true,
            note: None,
        };
        assert_eq!(
            serde_json::to_value(&added).unwrap(),
            json!({ "screen": "hosted-added", "host": "H", "active": true })
        );
        assert_eq!(
            serde_json::to_value(Screen::HostedAdded {
                host: "H".into(),
                active: false,
                note: Some("n".into())
            })
            .unwrap(),
            json!({ "screen": "hosted-added", "host": "H", "active": false, "note": "n" })
        );
        assert_eq!(added.outcome(), Some(StepOutcome::Done));
        for open in [
            Screen::HostInvite {
                host: "H".into(),
                address: "https://h.example".into(),
                error: None,
            },
            Screen::HostJoining {
                host: "H".into(),
                address: "https://h.example".into(),
            },
            Screen::HostMatch {
                code: "c".into(),
                host: "H".into(),
                address: "https://h.example".into(),
            },
        ] {
            assert_eq!(open.outcome(), None, "{open:?}");
        }
    }

    /// A host the test keeps a hand on while the flow holds it.
    struct SharedHost(Rc<FakeExecutor>);

    #[async_trait::async_trait(?Send)]
    impl ExecutorRpc for SharedHost {
        fn keys(&self) -> &dyn KeyCalls {
            self.0.keys()
        }

        async fn call(&self, method: &str, p: Value) -> Result<Value, RpcError> {
            self.0.call(method, p).await
        }
    }

    /// A host that answers `host.info` as `signup` says.
    fn host_with(signup: &'static str, full: bool) -> (HostTarget<SharedHost>, Rc<FakeExecutor>) {
        let host = Rc::new(FakeExecutor::new());
        host.answer(
            "host.info",
            json!({ "multiUser": true, "signup": signup, "name": "Garden host",
                    "runByCoasys": false, "full": full }),
        );
        let target = HostTarget {
            rpc: SharedHost(host.clone()),
            url: "https://garden.example".into(),
            coasys: false,
            invite: None,
        };
        (target, host)
    }

    #[tokio::test]
    async fn a_full_host_is_asked_to_join_and_its_refusal_is_shown() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", true);
        host.refuse("host.join", 403, "host-full: no room");
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), shown) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitClaim).await
            }
        );
        assert!(
            matches!(&shown, Screen::Failed { message } if message.contains("is full")),
            "{shown:?}"
        );
        assert_eq!(host.called("host.join").len(), 1);
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    #[tokio::test]
    async fn a_host_that_wants_an_invite_asks_for_it_and_asks_again_when_it_does_not_work() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("by_invite", false);
        host.refuse("host.join", 403, "invite-invalid: no such invite");
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Invite {
                            code: "not an invite".into(),
                        })
                        .await,
                );
                assert!(host.called("host.join").is_empty());
                // A link for another host is refused on the screen, and no secret goes anywhere.
                let other = window
                    .step(StepInput::Invite {
                        code:
                            "https://coasys.id/invite#host=https%3A%2F%2Fother.example&secret=zzz"
                                .into(),
                    })
                    .await;
                assert!(
                    matches!(&other, Screen::HostInvite { error: Some(m), .. }
                        if m == "This invite link is for another host."),
                    "{other:?}"
                );
                assert!(host.called("host.join").is_empty());
                // The link the CLI prints, for this host.
                shown.push(
                    window
                        .step(StepInput::Invite {
                            code: "https://coasys.id/invite#host=https%3A%2F%2Fgarden.example&secret=abc-123"
                                .into(),
                        })
                        .await,
                );
                shown.push(window.step(StepInput::WaitClaim).await);
                // A refusal other than the invite ends the step.
                host.refuse("host.join", 403, "host-full: no room");
                shown.push(
                    window
                        .step(StepInput::Invite {
                            code: "abc-123".into(),
                        })
                        .await,
                );
                shown.push(window.step(StepInput::WaitClaim).await);
                shown
            }
        );
        assert!(
            matches!(&screens[0], Screen::HostInvite { host, address, error: None }
                if host == "Garden host" && address == "https://garden.example"),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[1], Screen::HostInvite { error: Some(m), .. } if m.contains("isn't an invite")),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::HostJoining { .. }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[3], Screen::HostInvite { error: Some(m), .. } if m.contains("doesn't work")),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[4], Screen::HostJoining { .. }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[5], Screen::Failed { message } if message.contains("full")),
            "{screens:?}"
        );
        let joins = host.called("host.join");
        assert_eq!(joins.len(), 2);
        assert_eq!(joins[0]["inviteSecret"], "abc-123");
        assert!(
            joins[0]["offer"]
                .as_str()
                .unwrap()
                .starts_with("coasys:offer:1:"),
            "{}",
            joins[0]
        );
        assert!(joins[0]["didScid"]
            .as_str()
            .unwrap()
            .starts_with("did:scid:"));
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    /// A pasted invite link: the join carries its secret with no invite screen first, and the
    /// screen comes only when the host refuses that secret.
    #[tokio::test]
    async fn a_pasted_invite_is_sent_with_the_join_and_asked_again_only_when_refused() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("by_invite", false);
        let target = HostTarget {
            invite: Some("abc-123".into()),
            ..target
        };
        host.refuse("host.join", 403, "invite-invalid: used");
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::WaitClaim).await);
                // The person types another invite; a refusal other than the invite ends the step.
                shown.push(
                    window
                        .step(StepInput::Invite {
                            code: "typed-456".into(),
                        })
                        .await,
                );
                host.refuse("host.join", 403, "host-full: no room");
                shown.push(window.step(StepInput::WaitClaim).await);
                shown
            }
        );
        assert!(
            matches!(&screens[0], Screen::HostJoining { host, .. } if host == "Garden host"),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[1], Screen::HostInvite { error: Some(m), .. } if m.contains("doesn't work")),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[3], Screen::Failed { message } if message.contains("full")),
            "{screens:?}"
        );
        let joins = host.called("host.join");
        assert_eq!(joins.len(), 2);
        assert_eq!(joins[0]["inviteSecret"], "abc-123");
        assert_eq!(joins[1]["inviteSecret"], "typed-456");
    }

    /// A host that takes anyone gets no secret, even when a link was pasted.
    #[tokio::test]
    async fn a_pasted_invite_is_not_sent_to_a_host_that_takes_anyone() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", true);
        let target = HostTarget {
            invite: Some("abc-123".into()),
            ..target
        };
        host.refuse("host.join", 403, "host-full: no room");
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), _) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitClaim).await
            }
        );
        assert_eq!(host.called("host.join")[0]["inviteSecret"], Value::Null);
    }

    #[tokio::test]
    async fn a_secret_that_is_not_one_ends_the_add_a_hosted_device_step() {
        for bad in ["", "a b", "abc!", "https://coasys.id/invite?secret=abc"] {
            let vault = holder_with_head().1;
            let (address, mut rx, mut reply, _window, first) = opened();
            let ((), shown) = tokio::join!(
                run_host_link(
                    &vault,
                    &address,
                    &mut rx,
                    &mut reply,
                    &crate::hosted::HostChoice::Coasys,
                    Some(bad.into()),
                ),
                async { first.await.unwrap().unwrap() }
            );
            assert!(
                matches!(&shown, Screen::Failed { message }
                    if message == "That invite link doesn't work. Ask the host for a new one."),
                "{bad:?}: {shown:?}"
            );
        }
    }

    #[test]
    fn the_add_hosted_device_step_takes_an_invite_and_still_reads_the_old_form() {
        let old: IdentityStep =
            serde_json::from_str(r#"{"kind":"add-hosted-device","host":{"kind":"coasys"}}"#)
                .unwrap();
        assert_eq!(
            old,
            IdentityStep::AddHostedDevice {
                host: crate::hosted::HostChoice::Coasys,
                invite: None
            }
        );
        // WE sends the host's address and the secret it read from the pasted link.
        let with: IdentityStep = serde_json::from_str(
            r#"{"kind":"add-hosted-device","host":{"kind":"address","url":"https://h.example"},"invite":"abc-123"}"#,
        )
        .unwrap();
        assert_eq!(
            with,
            IdentityStep::AddHostedDevice {
                host: crate::hosted::HostChoice::Address {
                    url: "https://h.example".into()
                },
                invite: Some("abc-123".into())
            }
        );
    }

    /// A host that took anyone and now wants an invite: its refusal shows the invite screen, and
    /// the invite the person types is taken.
    #[tokio::test]
    async fn a_host_that_starts_to_want_an_invite_takes_the_invite_the_person_then_types() {
        let (executor, vault) = holder_with_head();
        executor.rpc().rpc().answer("identity.offers", json!([]));
        let (target, host) = host_with("anyone", false);
        host.refuse_once(
            "host.join",
            403,
            "invite-invalid: this host wants an invite",
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::WaitClaim).await);
                shown.push(
                    window
                        .step(StepInput::Invite {
                            code: "abc-123".into(),
                        })
                        .await,
                );
                host.answer(
                    "host.join",
                    json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
                );
                shown.push(window.step(StepInput::WaitClaim).await);
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::HostInvite { error: Some(m), .. } if m.contains("doesn't work")),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::HostJoining { .. }),
            "{screens:?}"
        );
        assert_eq!(host.called("host.join")[1]["inviteSecret"], "abc-123");
    }

    /// A host that kept the person's data serves them again as `host.join` returns, and claims no
    /// offer: the step ends with the host active, with no code to confirm.
    #[tokio::test]
    async fn a_host_that_reactivates_a_held_tenant_ends_the_step_without_a_claim() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", false);
        host.answer(
            "host.join",
            json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
        );
        host.answer(
            "host.joinStatus",
            json!({ "state": "active", "reason": null }),
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), last) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitClaim).await
            }
        );
        assert!(
            matches!(
                &last,
                Screen::HostedAdded {
                    active: true,
                    note: None,
                    ..
                }
            ),
            "{last:?}"
        );
        assert_eq!(host.called("host.joinStatus").len(), 1);
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    /// A host that holds `host.info` open: the window's cancel ends the step at once.
    #[tokio::test]
    async fn a_cancel_ends_the_wait_for_a_host_that_does_not_answer_host_info() {
        let (target, host) = host_with("anyone", false);
        host.delay("host.info", Duration::from_secs(3600));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel)).unwrap();
        let joining = host_prelude(target, &vault, &address, &mut rx, &mut reply).await;
        assert!(joining.is_none());
        assert_eq!(first.await.unwrap(), Err(CustodyError::NoStep));
        assert_eq!(cancelled.await.unwrap(), None);
    }

    /// A host that holds `host.join` open: the window's cancel ends the step at once, not after
    /// the call's own timeout.
    #[tokio::test]
    async fn a_cancel_ends_the_wait_for_a_host_that_does_not_answer_host_join() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", false);
        host.delay("host.join", Duration::from_secs(3600));
        let (address, mut rx, mut reply, window, first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        let ((), (step, cancelled)) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                let (step_tx, step_rx) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitClaim, step_tx))
                    .unwrap();
                window.tx.send(Request::Cancel(cancel)).unwrap();
                (step_rx.await.unwrap(), cancelled.await.unwrap())
            }
        );
        assert_eq!(step, Err(CustodyError::NoStep));
        assert_eq!(cancelled, None);
    }

    /// A join the window cancelled after the host took it stays pending at the host, which
    /// replaces it only for the call that holds its handle: the retry sends the handle the first
    /// call got, and the host screens carry the address the person opened.
    #[tokio::test]
    async fn a_retry_of_a_cancelled_join_sends_the_handle_of_the_first_and_screens_show_the_address(
    ) {
        let (executor, vault) = holder_with_head();
        let (mut target, host) = host_with("anyone", false);
        target.url = "https://retry.example".into();
        host.answer(
            "host.join",
            json!({ "joinHandle": "h-cancel", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
        );
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        // No claim comes: the wait for one holds, and does not spin the thread the test runs on.
        executor
            .rpc()
            .rpc()
            .hold_offers
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let (address, mut rx, mut reply, window, first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        let ((), (shown, step, cancelled)) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                let shown = first.await.unwrap().unwrap();
                let (step_tx, step_rx) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitClaim, step_tx))
                    .unwrap();
                // The join is made and followed once; the claim never comes, and the cancel ends
                // the wait.
                while host.called("host.joinStatus").is_empty() {
                    tokio::task::yield_now().await;
                }
                window.tx.send(Request::Cancel(cancel)).unwrap();
                let out = (shown, step_rx.await.unwrap(), cancelled.await.unwrap());
                // The service waits for its window: closing it ends the flow.
                drop(window);
                out
            }
        );
        assert!(
            matches!(&shown, Screen::HostJoining { address, .. } if address == "https://retry.example"),
            "{shown:?}"
        );
        assert_eq!(step, Err(CustodyError::NoStep));
        assert_eq!(cancelled, None);
        assert_eq!(host.called("host.join")[0]["joinHandle"], Value::Null);

        // The retry, in a window of its own, to the same host.
        let (mut target, _) = host_with("anyone", false);
        target.url = "https://retry.example".into();
        target.rpc = SharedHost(host.clone());
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), _) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                let (step_tx, step_rx) = oneshot::channel();
                let (cancel, cancelled) = oneshot::channel();
                window
                    .tx
                    .send(Request::Step(StepInput::WaitClaim, step_tx))
                    .unwrap();
                while host.called("host.join").len() < 2 {
                    tokio::task::yield_now().await;
                }
                window.tx.send(Request::Cancel(cancel)).unwrap();
                let _ = (step_rx.await, cancelled.await);
                drop(window);
            }
        );
        assert_eq!(host.called("host.join")[1]["joinHandle"], "h-cancel");
        crate::hosted::forget_join(
            host.called("host.join")[1]["didScid"].as_str().unwrap(),
            "https://retry.example",
        );
    }

    /// The first look at a join that fails is asked again: a host that reactivated a held tenant
    /// claims no offer, so a flow that waited for one would end on "Nothing was added".
    #[tokio::test(start_paused = true)]
    async fn a_failed_first_status_look_is_asked_again_before_the_claim_is_waited_for() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", false);
        host.answer(
            "host.join",
            json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
        );
        host.refuse_once("host.joinStatus", 503, "down");
        host.answer(
            "host.joinStatus",
            json!({ "state": "active", "reason": null }),
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), last) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitClaim).await
            }
        );
        assert!(
            matches!(&last, Screen::HostedAdded { active: true, .. }),
            "{last:?}"
        );
        assert_eq!(host.called("host.joinStatus").len(), 2);
    }

    /// A host whose status cannot be read at all ends the step on a screen that says so, not in
    /// the wait for a claim.
    #[tokio::test(start_paused = true)]
    async fn a_status_that_cannot_be_read_ends_the_step_without_waiting_for_a_claim() {
        let (executor, vault) = holder_with_head();
        let (target, host) = host_with("anyone", false);
        host.answer(
            "host.join",
            json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
        );
        host.refuse("host.joinStatus", 503, "down");
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), last) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                window.step(StepInput::WaitClaim).await
            }
        );
        assert!(
            matches!(&last, Screen::Failed { message } if message.contains("Can't reach")),
            "{last:?}"
        );
        assert_eq!(host.called("host.joinStatus").len(), FIRST_STATUS_LOOKS);
    }

    /// Cancels queued when the add ends are all answered with its screen: one left to the idle
    /// service would be answered with none, and the window would close over the note.
    #[tokio::test]
    async fn every_cancel_queued_after_the_confirm_gets_the_published_add() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (one, one_reply) = oneshot::channel();
        let (two, two_reply) = oneshot::channel();
        window.tx.send(Request::Cancel(one)).unwrap();
        window.tx.send(Request::Cancel(two)).unwrap();
        finish_hosted_add(
            &SharedHost(host.clone()),
            "h1",
            "Garden host".into(),
            Some(HOST_NOT_LISTED.into()),
            std::future::ready(()),
            &vault,
            &address,
            &mut rx,
            &mut reply,
        )
        .await;
        let added = Screen::HostedAdded {
            host: "Garden host".into(),
            active: false,
            note: Some(HOST_NOT_LISTED.into()),
        };
        assert_eq!(first.await.unwrap().unwrap(), added);
        assert_eq!(one_reply.await.unwrap(), Some(added.clone()));
        assert_eq!(two_reply.await.unwrap(), Some(added));
    }

    /// A host that took the join and never answers `host.joinStatus`: the window's cancel ends
    /// the step at once, not after the call's own timeout.
    #[tokio::test]
    async fn a_cancel_ends_the_first_status_look_of_a_host_that_does_not_answer() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "active", "reason": null }),
        );
        host.delay("host.joinStatus", Duration::from_secs(3600));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, _reply, window, _first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel)).unwrap();
        let ended =
            status_unless_cancelled(&SharedHost(host.clone()), "h1", &vault, &address, &mut rx)
                .await;
        assert!(ended.is_none());
        assert_eq!(cancelled.await.unwrap(), None);

        // A host that answers is read as before.
        host.delay("host.joinStatus", Duration::ZERO);
        let read =
            status_unless_cancelled(&SharedHost(host.clone()), "h1", &vault, &address, &mut rx)
                .await;
        assert!(
            matches!(read, Some(Ok(crate::hosted::JoinState::Active))),
            "{read:?}"
        );
    }

    /// The add is published once the holder confirmed: a cancel while the host is still setting up
    /// ends on `hosted-added` with its note, not on a step that shows nothing.
    #[tokio::test]
    async fn a_cancel_while_the_host_sets_up_ends_on_hosted_added_with_its_note() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel)).unwrap();
        finish_hosted_add(
            &SharedHost(host.clone()),
            "h1",
            "Garden host".into(),
            Some(HOST_NOT_LISTED.into()),
            std::future::ready(()),
            &vault,
            &address,
            &mut rx,
            &mut reply,
        )
        .await;
        let added = Screen::HostedAdded {
            host: "Garden host".into(),
            active: false,
            note: Some(HOST_NOT_LISTED.into()),
        };
        assert_eq!(first.await.unwrap().unwrap(), added);
        // The cancel gets the screen too: a host may close the window on its reply.
        assert_eq!(cancelled.await.unwrap(), Some(added));
    }

    /// Pending master-key pushes that wait for an unlock do not hold the add's reply: the host
    /// serves the person, so the window gets `hosted-added` while the pushes are still waiting.
    #[tokio::test(start_paused = true)]
    async fn the_hosted_added_reply_does_not_wait_for_pending_pushes() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "active", "reason": null }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, _window, first) = opened();
        let shared = SharedHost(host.clone());
        let add = finish_hosted_add(
            &shared,
            "h1",
            "Garden host".into(),
            None,
            std::future::pending::<()>(),
            &vault,
            &address,
            &mut rx,
            &mut reply,
        );
        let screen = tokio::select! {
            () = add => panic!("the add ends only with its retry"),
            screen = first => screen.unwrap().unwrap(),
        };
        assert_eq!(
            screen,
            Screen::HostedAdded {
                host: "Garden host".into(),
                active: true,
                note: None,
            }
        );
    }

    /// The window's cancel is answered while the pending pushes still wait.
    #[tokio::test(start_paused = true)]
    async fn a_cancel_is_answered_while_pending_pushes_wait() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let (cancel, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel)).unwrap();
        let shared = SharedHost(host.clone());
        let add = finish_hosted_add(
            &shared,
            "h1",
            "Garden host".into(),
            None,
            std::future::pending::<()>(),
            &vault,
            &address,
            &mut rx,
            &mut reply,
        );
        let screen = tokio::select! {
            () = add => panic!("the add ends only with its retry"),
            screen = first => screen.unwrap().unwrap(),
        };
        let added = Screen::HostedAdded {
            host: "Garden host".into(),
            active: false,
            note: None,
        };
        assert_eq!(screen, added);
        assert_eq!(cancelled.await.unwrap(), Some(added));
    }

    /// A retry that delivered a key is not dropped before it marks the record, whether the host
    /// finished first or the window cancelled: the pending entry is gone by then, so no later
    /// retry would write the mark.
    #[tokio::test(start_paused = true)]
    async fn a_retry_in_flight_finishes_after_the_reply_of_the_add() {
        for state in ["active", "pending"] {
            let (_target, host) = host_with("anyone", false);
            host.answer("host.joinStatus", json!({ "state": state, "reason": null }));
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (address, mut rx, mut reply, window, first) = opened();
            let (cancel, _cancelled) = oneshot::channel();
            if state == "pending" {
                window.tx.send(Request::Cancel(cancel)).unwrap();
            }
            let marked = std::cell::Cell::new(false);
            let retry = async {
                // The key was sent; the record write that marks it takes a few turns.
                tokio::time::sleep(Duration::from_secs(1)).await;
                marked.set(true);
            };
            finish_hosted_add(
                &SharedHost(host.clone()),
                "h1",
                "Garden host".into(),
                None,
                retry,
                &vault,
                &address,
                &mut rx,
                &mut reply,
            )
            .await;
            assert!(marked.get(), "the retry was dropped half way ({state})");
            first.await.unwrap().unwrap();
        }
    }

    /// A cancel that comes after the reply of the add is answered while the retry still runs, and
    /// the retry still ends with its mark: the sidecar's shutdown waits for that answer.
    #[tokio::test(start_paused = true)]
    async fn a_cancel_after_the_reply_is_answered_while_the_retry_runs() {
        let (_target, host) = host_with("anyone", false);
        host.answer(
            "host.joinStatus",
            json!({ "state": "active", "reason": null }),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let marked = std::cell::Cell::new(false);
        let retry = async {
            tokio::time::sleep(Duration::from_secs(3600)).await;
            marked.set(true);
        };
        let shared = SharedHost(host.clone());
        let add = finish_hosted_add(
            &shared,
            "h1",
            "Garden host".into(),
            None,
            retry,
            &vault,
            &address,
            &mut rx,
            &mut reply,
        );
        let window_side = async {
            first.await.unwrap().unwrap();
            let (cancel, cancelled) = oneshot::channel();
            window.tx.send(Request::Cancel(cancel)).unwrap();
            let answer = cancelled.await.unwrap();
            assert!(!marked.get(), "the cancel waited for the retry");
            answer
        };
        let ((), answer) = tokio::join!(add, window_side);
        assert_eq!(answer, None);
        assert!(marked.get(), "the retry was dropped half way");
    }

    #[test]
    fn a_host_added_with_no_record_write_says_so() {
        assert_eq!(host_listed_note(&Ok(3)), None);
        let note = host_listed_note(&Err(ClientError::Rpc(RpcError {
            code: 500,
            message: "down".into(),
        })));
        assert_eq!(note.as_deref(), Some(HOST_NOT_LISTED));
    }

    /// A host that accepts the connection and never finishes the handshake: the step gives up
    /// after the wait, and the window's cancel ends it sooner.
    #[tokio::test]
    async fn a_host_that_never_finishes_connecting_is_given_up_on_or_cancelled() {
        let stalled = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let host = crate::hosted::HostChoice::Address {
            url: format!("http://{}", stalled.local_addr().unwrap()),
        };
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, _reply, window, _first) = opened();
        let gave_up =
            reach_host(&host, Duration::from_millis(100), &vault, &address, &mut rx).await;
        assert!(
            matches!(&gave_up, Some(Err(m)) if m == crate::hosted::UNREACHABLE),
            "{:?}",
            gave_up.map(|r| r.err())
        );

        let (cancel, cancelled) = oneshot::channel();
        window.tx.send(Request::Cancel(cancel)).unwrap();
        let ended = reach_host(&host, Duration::from_secs(300), &vault, &address, &mut rx).await;
        assert!(ended.is_none());
        assert_eq!(cancelled.await.unwrap(), None);
        drop(stalled);
    }

    #[tokio::test]
    async fn a_host_that_asks_for_no_invite_is_asked_to_claim_the_offer_with_none() {
        let (executor, vault) = holder_with_head();
        // No claim ever reaches the store: the wait ends as the offer did.
        executor.rpc().rpc().answer("identity.offers", json!([]));
        let (target, host) = host_with("anyone", false);
        host.answer(
            "host.join",
            json!({ "joinHandle": "h1", "tenantId": "t1", "deviceDid": "did:key:zD", "rejoin": false }),
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), (first_screen, last)) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                (
                    first.await.unwrap().unwrap(),
                    window.step(StepInput::WaitClaim).await,
                )
            }
        );
        assert!(
            matches!(&first_screen, Screen::HostJoining { host, address }
                if host == "Garden host" && address == "https://garden.example"),
            "{first_screen:?}"
        );
        assert!(matches!(last, Screen::Failed { .. }), "{last:?}");
        assert_eq!(host.called("host.join")[0]["inviteSecret"], Value::Null);
        assert_eq!(executor.rpc().rpc().called("identity.openOffer").len(), 1);
    }

    /// What the store lists for the signed `offer` once the key of `seed` claimed it: the claim's
    /// view, co-signed by that key, as any key whose owner saw the offer can make it.
    fn claim_listing(offer: &Value, seed: u8) -> Value {
        let claim = ad4m_identity_core::link::make_claim(
            offer["offer"]["scid"].as_str().unwrap(),
            offer["offer"]["offerId"].as_str().unwrap(),
            [seed; 32],
            &KeySigner::new(&[seed; 32], 0),
            ad4m_identity_core::encode_x25519_multikey(&[seed; 32]),
            false,
            None,
        )
        .unwrap();
        let view = ad4m_identity_core::link::claim_view(&claim, CLOCK.now());
        json!([{ "offer": offer, "state": { "state": "claimed", "claim": view } }])
    }

    /// A host add whose host's join answers the device key of `host_seed` and whose store lists
    /// the offer claimed by the key of `claim_seed`: the screens the window gets, confirming any
    /// match code shown, and the executor that published or not.
    async fn host_add_claimed_by(host_seed: u8, claim_seed: u8) -> (Vec<Screen>, Adapted) {
        let (executor, vault) = holder_with_head();
        executor.rpc().rpc().claimed_by.set(Some(claim_seed));
        let (target, host) = host_with("anyone", false);
        let host_key = Signer::key(&KeySigner::new(&[host_seed; 32], 0));
        host.answer(
            "host.join",
            json!({ "joinHandle": "h-own", "tenantId": "t1",
                    "deviceDid": format!("did:key:{host_key}"), "rejoin": false }),
        );
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::WaitClaim).await);
                if matches!(shown.last(), Some(Screen::HostMatch { .. })) {
                    shown.push(
                        window
                            .step(StepInput::Confirm {
                                name: None,
                                keep_master: false,
                                this_name: None,
                            })
                            .await,
                    );
                }
                // The service waits for its window: closing it ends the flow.
                drop(window);
                shown
            }
        );
        // The handle this join kept, which a later test's join to the same address would send.
        let did = host.called("host.join")[0]["didScid"]
            .as_str()
            .unwrap()
            .to_string();
        crate::hosted::forget_join(&did, "https://garden.example");
        (screens, executor)
    }

    /// The store sees the offer's secret in the host's claim, so it can answer the list with a
    /// claim by a key of its own. The host's `host.join` named the key it claims with: a claim by
    /// any other key is refused before the master key signs, and nothing is added.
    #[tokio::test]
    async fn a_claim_by_another_key_than_the_hosts_adds_nothing() {
        let (screens, executor) = host_add_claimed_by(7, 8).await;
        assert_eq!(
            screens.last(),
            Some(&Screen::Failed {
                message: crate::hosted::NOT_THE_HOSTS_CLAIM.into()
            }),
            "{screens:?}"
        );
        assert_eq!(executor.rpc().rpc().publish_attempts.get(), 0);
        assert!(executor.rpc().rpc().called("identity.publish").is_empty());
    }

    /// The host's own claim, by the key its `host.join` named, is shown to confirm.
    #[tokio::test]
    async fn the_hosts_own_claim_is_shown_to_confirm() {
        let (executor, vault) = holder_with_head();
        executor.rpc().rpc().claimed_by.set(Some(7));
        let (target, host) = host_with("anyone", false);
        let host_key = Signer::key(&KeySigner::new(&[7; 32], 0));
        host.answer(
            "host.join",
            json!({ "joinHandle": "h-host", "tenantId": "t1",
                    "deviceDid": format!("did:key:{host_key}"), "rejoin": false }),
        );
        host.answer(
            "host.joinStatus",
            json!({ "state": "pending", "reason": null }),
        );
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), shown) = tokio::join!(
            link_with(
                &executor,
                Some(target),
                &vault,
                &address,
                &mut rx,
                &mut reply,
                &CLOCK,
                OfferKind::Node
            ),
            async {
                first.await.unwrap().unwrap();
                let shown = window.step(StepInput::WaitClaim).await;
                drop(window);
                shown
            }
        );
        assert!(
            matches!(&shown, Screen::HostMatch { host, .. } if host == "Garden host"),
            "{shown:?}"
        );
        assert_eq!(executor.rpc().rpc().publish_attempts.get(), 0);
        let did = host.called("host.join")[0]["didScid"]
            .as_str()
            .unwrap()
            .to_string();
        crate::hosted::forget_join(&did, "https://garden.example");
    }

    /// A vault in the keychain (no passphrase) with its custody lists in `dir`, where a file can
    /// go missing as it does on a disk.
    fn keychain_vault_in(dir: &std::path::Path) -> Arc<DesktopVault> {
        Arc::new(DesktopVault::new(
            Box::new(crate::store::MemoryStore::as_kind(
                crate::store::StoreKind::Keychain,
            )),
            PendingIncepts::file(dir),
        ))
    }

    /// A custody folder that lost its epochs file refuses to change the kept key, and "Rotate
    /// master key" is the way back. The words are checked against the log's current master first;
    /// then the identity's epoch is recovered, and the rotation goes on.
    #[tokio::test]
    async fn rotating_the_master_key_recovers_a_lost_custody_epoch_with_the_right_words() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let dir = tempfile::tempdir().unwrap();
        let vault = keychain_vault_in(dir.path());
        keep_master(&vault, &scid, 0);
        let read = vault.custody_epoch(&scid).unwrap();
        std::fs::remove_file(dir.path().join(crate::pending::EPOCHS_FILE_NAME)).unwrap();
        assert!(vault.custody_epoch(&scid).is_err());

        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ((), screens) = tokio::join!(
            rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::MasterRotated { index: 1, .. }),
            "{:?}",
            screens[1]
        );
        assert_eq!(published(&executor).len(), 1);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        let now = vault.custody_epoch(&scid).unwrap();
        assert_ne!(now, read);
        // A removal paused across the loss keeps the key.
        assert_eq!(
            Vault::forget_master_at(&vault.unlocking(None), &scid, read).unwrap(),
            ad4m_identity_client::vault::Forgot::Kept(1)
        );
    }

    /// The same with words that are not the identity's: nothing is recovered, nothing published,
    /// and the epoch read is still the error it was.
    #[tokio::test]
    async fn words_that_are_not_the_identitys_recover_no_lost_custody_epoch() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let dir = tempfile::tempdir().unwrap();
        let vault = keychain_vault_in(dir.path());
        keep_master(&vault, &scid, 0);
        std::fs::remove_file(dir.path().join(crate::pending::EPOCHS_FILE_NAME)).unwrap();

        let (address, mut rx, mut reply, window, first) = opened();
        let other = phrase_of(9);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: other.clone().into(),
                        })
                        .await,
                );
                assert_eq!(ex.rpc().rpc().publishes.get(), 0);
                // The window closes: the step ends.
                drop(window);
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::EnterWords { error: Some(m), .. } if m == NOT_THESE_WORDS),
            "{:?}",
            screens[1]
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
        assert!(!dir.path().join(crate::pending::EPOCHS_FILE_NAME).exists());
        let still = vault.custody_epoch(&scid);
        assert!(
            still.as_ref().is_err_and(crate::pending::is_lost_epoch),
            "{still:?}"
        );
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    }

    /// A step that stops on a lost custody epoch says what happened and which step goes on.
    #[test]
    fn a_lost_custody_epoch_names_the_step_that_recovers_it() {
        let dir = tempfile::tempdir().unwrap();
        let vault = keychain_vault_in(dir.path());
        Vault::store_master(
            &vault.unlocking(None),
            LINKED_SCID,
            0,
            Secret::new([3u8; 32]),
        )
        .unwrap();
        std::fs::remove_file(dir.path().join(crate::pending::EPOCHS_FILE_NAME)).unwrap();
        let lost = vault.custody_epoch(LINKED_SCID).unwrap_err();
        for message in [
            match failed(&ClientError::Vault(lost.clone())) {
                Screen::Failed { message } => message,
                other => panic!("{other:?}"),
            },
            after_publish(&ClientError::Vault(lost)),
        ] {
            assert_eq!(message, LOST_EPOCH);
            assert!(message.contains("Replace master key"), "{message}");
        }
    }

    /// A store that refuses its next rename, as a keychain that refuses an update: the vault
    /// cannot promote the key a rotation staged, once (or every time, [`Self::always`]).
    struct RefusesRename {
        items: crate::store::MemoryStore,
        refuse: std::sync::atomic::AtomicBool,
        every_time: bool,
    }

    impl RefusesRename {
        fn once() -> Arc<DesktopVault> {
            Self::refusing(false)
        }

        /// A vault whose store refuses every rename.
        fn always() -> Arc<DesktopVault> {
            Self::refusing(true)
        }

        fn refusing(every_time: bool) -> Arc<DesktopVault> {
            Arc::new(DesktopVault::new(
                Box::new(RefusesRename {
                    items: crate::store::MemoryStore::as_kind(crate::store::StoreKind::Keychain),
                    refuse: std::sync::atomic::AtomicBool::new(true),
                    every_time,
                }),
                PendingIncepts::memory(),
            ))
        }
    }

    impl crate::store::SecretStore for RefusesRename {
        fn kind(&self) -> crate::store::StoreKind {
            self.items.kind()
        }
        fn kind_of(&self, name: &str) -> Result<crate::store::StoreKind, VaultError> {
            self.items.kind_of(name)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.items.put(name, bytes)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.items.claim_public(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.items.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.items.contains(name)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.items.delete(name)
        }
        fn put_tagged(
            &self,
            name: &str,
            bytes: &[u8],
            tag: &crate::store::ItemTag,
        ) -> Result<(), VaultError> {
            self.items.put_tagged(name, bytes, tag)
        }
        fn tag_of(&self, name: &str) -> Result<Option<crate::store::ItemTag>, VaultError> {
            self.items.tag_of(name)
        }
        fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
            let refused = if self.every_time {
                self.refuse.load(std::sync::atomic::Ordering::SeqCst)
            } else {
                self.refuse.swap(false, std::sync::atomic::Ordering::SeqCst)
            };
            if refused {
                return Err(VaultError::Unavailable(
                    "the keychain refused the update".into(),
                ));
            }
            self.items.rename(from, to)
        }
        fn claim_secret(
            &self,
            name: &str,
            bytes: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.items.claim_secret(name, bytes)
        }
    }

    /// No string of `screens` says that nothing changed: each follows a published rotation.
    fn says_nothing_changed(screens: &[Screen]) -> Option<String> {
        let mut strings = Vec::new();
        for screen in screens {
            strings_of(&serde_json::to_value(screen).unwrap(), &mut strings);
        }
        strings
            .into_iter()
            .find(|s| s.contains("Nothing") || s.contains("nothing changed"))
    }

    /// The log `events` serves, as `executor_of` answers it.
    fn serve_log(executor: &Adapted, events: &[Event]) {
        executor.rpc().rpc().answer(
            "identity.log",
            json!({ "did": did_of(&events[0].scid), "events": events, "head": null, "fork": null }),
        );
    }

    #[tokio::test]
    async fn a_rotation_this_computer_could_not_keep_says_the_key_was_rotated_and_tries_again() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let vault = RefusesRename::once();
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let log = events.clone();
        let ((), screens) = tokio::join!(
            rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                // The store serves the rotation that landed.
                let mut log = log.clone();
                log.extend(published(ex));
                serve_log(ex, &log);
                shown.push(window.step(StepInput::TryAgain).await);
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::MasterNotKept { index: 1, reason, .. }
                if reason.contains("the keychain refused the update")),
            "{:?}",
            screens[1]
        );
        assert!(
            matches!(
                &screens[2],
                Screen::EnterWords {
                    purpose: "rotate",
                    error: None,
                    ..
                }
            ),
            "{:?}",
            screens[2]
        );
        assert!(
            matches!(&screens[3], Screen::MasterRotated { index: 2, .. }),
            "{:?}",
            screens[3]
        );
        assert_eq!(says_nothing_changed(&screens[1..]), None);
        // Two rotations landed; this computer keeps the second, and nothing is left staged.
        let mut log = events.clone();
        log.extend(published(&executor));
        assert_eq!(log.len(), 4);
        ad4m_identity_core::fold(&log).unwrap();
        assert_eq!(vault.master_index(&scid).unwrap(), Some(2));
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
        shows_no_word(&screens, &phrase, &[]);
    }

    #[tokio::test]
    async fn a_restore_whose_enrolment_failed_is_restored_and_links_this_computer_on_try_again() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let did = did_of(&scid);
        // The executor whose device key is d1's: a computer the identity listed before.
        let executor = unlinked_executor(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let log = events.clone();
        // Once the revoke is published the log served moves on to a rotation this restore did
        // not make, so the enrolment after it fails.
        ex.rpc().rpc().log_from.replace(Some((
            2,
            log_answer(&rotated_again(&rotated_unlinking(&events, &["d2"]))),
        )));
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::LockOut {
                            key_ids: vec!["d2".into()],
                            name: Some("Desk".into()),
                            since: None,
                        })
                        .await,
                );
                if matches!(shown.last(), Some(Screen::RestoreNotLinked { .. })) {
                    let mut log = log.clone();
                    log.extend(published(ex));
                    serve_log(ex, &log);
                    shown.push(window.step(StepInput::TryAgain).await);
                }
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::RestoreDevices { .. }),
            "{:?}",
            screens[1]
        );
        assert!(
            matches!(&screens[2], Screen::RestoreNotLinked { did: d, revoked, .. }
                if d == &did && revoked == &["d2".to_string()]),
            "{:?}",
            screens[2]
        );
        assert!(
            matches!(&screens[3], Screen::Restored { key_id, name, revoked, .. }
                if key_id == "d1" && name == "Desk" && revoked == &["d2".to_string()]),
            "{:?}",
            screens[3]
        );
        assert_eq!(says_nothing_changed(&screens[2..]), None);
        // One rotation and its revoke: "Try again" published nothing and asked for no words;
        // the vault keeps the key the rotation staged.
        assert_eq!(executor.rpc().rpc().publishes.get(), 2);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
        shows_no_word(&screens, &phrase, &[]);
    }

    /// A computer that joined another identity while the person chose the devices to lock out (a
    /// link finished in another window, or in another app of this executor) is not restored onto:
    /// nothing is signed, so no device is locked out and no master key is rotated or staged.
    #[tokio::test]
    async fn a_restore_does_not_rotate_once_this_computer_joined_while_it_waited() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        // A device key the restored identity's log does not list, speaking for no identity yet.
        let executor = executor_of(&events);
        let fake = executor.rpc().rpc();
        *fake.held.borrow_mut() = None;
        fake.answer(
            "identity.keyOwner",
            json!({ "did": did_of(&scid), "keyId": "m0", "added": 0, "revoked": null }),
        );
        fake.answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(&events, &["d2"])),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.into(),
                        })
                        .await,
                );
                // While the device list is up, this computer joins another identity.
                *ex.rpc().rpc().held.borrow_mut() = Some(LINKED_SCID.into());
                shown.push(
                    window
                        .step(StepInput::LockOut {
                            key_ids: vec!["d2".into()],
                            name: Some("Desk".into()),
                            since: None,
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::RestoreDevices { .. }),
            "{:?}",
            screens[1]
        );
        let refused = format!("This computer already speaks for {}.", did_of(LINKED_SCID));
        assert!(
            matches!(&screens[2], Screen::Failed { message } if message == &refused),
            "{:?}",
            screens[2]
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
        assert_eq!(vault.master_index(&scid).unwrap(), None);
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
    }

    /// A restore whose lock-out the store refuses after the rotation: the screen says the master key
    /// is rotated and the devices are not revoked, asks no words (the flow holds them), and a retry
    /// with a corrected time revokes and links this computer, without a second rotation.
    #[tokio::test]
    async fn a_restore_whose_lock_out_the_store_refused_is_retried_with_a_corrected_time() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = unlinked_executor(&events);
        executor
            .rpc()
            .rpc()
            .refuse_after
            .replace(Some((1, 422, "since is later than now".into())));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::LockOut {
                            key_ids: vec!["d2".into()],
                            name: Some("Desk".into()),
                            since: Some(1_000),
                        })
                        .await,
                );
                ex.rpc().rpc().refuse_after.replace(None);
                shown.push(
                    window
                        .step(StepInput::RetryRevoke { since: Some(500) })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[2], Screen::RotatedNotRevoked { index: 1, key_ids, reason, needs_words: false, .. }
                    if key_ids == &["d2".to_string()]
                        && reason == "That time is in the future. Pick a time that has passed."),
            "{:?}",
            screens[2]
        );
        assert!(
            matches!(&screens[3], Screen::Restored { key_id, revoked, .. }
                    if key_id == "d1" && revoked == &["d2".to_string()]),
            "{:?}",
            screens[3]
        );
        // One rotation, however many revokes were tried: the refused time, then the corrected
        // one, which the last carries. (The fake lists the refused calls too.)
        let sent = published(&executor);
        assert_eq!(
            sent.iter()
                .filter(|e| matches!(e.op, Op::Rotate { .. }))
                .count(),
            1
        );
        assert_eq!(revoke_times(&sent), vec![Some(1_000), Some(500)]);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        shows_no_word(&screens, &phrase, &[]);
    }

    /// A restore's revoke retry that fails for another reason (here the log served is the old one
    /// again): the rotation stands, so the screen says so and never says nothing was signed.
    #[tokio::test]
    async fn a_restore_revoke_retry_that_fails_still_says_the_master_key_was_rotated() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let executor = unlinked_executor(&events);
        executor
            .rpc()
            .rpc()
            .refuse_after
            .replace(Some((1, 422, "since is later than now".into())));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let before = &events;
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::LockOut {
                            key_ids: vec!["d2".into()],
                            name: Some("Desk".into()),
                            since: Some(1_000),
                        })
                        .await,
                );
                ex.rpc().rpc().refuse_after.replace(None);
                // With a head, as an executor serves it: the retry reads the head first.
                ex.rpc().rpc().answer("identity.log", log_answer(before));
                shown.push(
                    window
                        .step(StepInput::RetryRevoke { since: Some(500) })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[2], Screen::RotatedNotRevoked { .. }),
            "{:?}",
            screens[2]
        );
        let Screen::Failed { message } = &screens[3] else {
            panic!("{:?}", screens[3]);
        };
        assert!(
            message
                .starts_with("Your master key was replaced, but the devices aren't locked out: "),
            "{message}"
        );
        assert_eq!(says_nothing_changed(&screens[3..]), None);
        shows_no_word(&screens, &phrase, &[]);
    }

    /// The `since` of each run of the same revoke in `sent`, in order.
    fn revoke_times(sent: &[Event]) -> Vec<Option<u64>> {
        let mut times: Vec<Option<u64>> = sent
            .iter()
            .filter_map(|e| match &e.op {
                Op::Revoke { since, .. } => Some(*since),
                _ => None,
            })
            .collect();
        times.dedup();
        times
    }

    /// An executor of no identity yet whose device key is d1's, serving `events` and naming
    /// their identity as the owner of any words: a computer a first restore runs on.
    fn unlinked_executor(events: &[Event]) -> Adapted {
        let executor = adapted(FakeExecutor {
            device: KeySigner::new(&[2u8; 32], 0),
            ..FakeExecutor::new()
        });
        serve_log(&executor, events);
        let fake = executor.rpc().rpc();
        // The restore's rotation (it unlinks the lock-out, d2 in these tests), served once
        // published for the revoke of the lock-out on top of it.
        fake.answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(events, &["d2"])),
        );
        fake.answer("identity.record", Value::Null);
        fake.answer("identity.requests", json!([]));
        fake.answer(
            "identity.keyOwner",
            json!({ "did": did_of(&events[0].scid), "keyId": "m0", "added": 0, "revoked": null }),
        );
        executor
    }

    /// "Restore with recovery phrase" with `phrase` on `executor`, every other device locked out, as far as
    /// it goes: its screens. Where the rotation published and the log served is still the one
    /// before it, the log is served again with it and "Try again" links this computer, so a
    /// restore that went through ends on [`Screen::Restored`].
    async fn restore_with(
        executor: &Adapted,
        vault: &Arc<DesktopVault>,
        events: &[Event],
        phrase: &str,
    ) -> Vec<Screen> {
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            restore_on(executor, vault, &address, &mut rx, &mut reply),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.to_string().into(),
                        })
                        .await,
                );
                if !matches!(shown.last(), Some(Screen::RestoreDevices { .. })) {
                    return shown;
                }
                shown.push(
                    window
                        .step(StepInput::LockOut {
                            key_ids: vec!["d2".into()],
                            name: Some("Desk".into()),
                            since: None,
                        })
                        .await,
                );
                if matches!(shown.last(), Some(Screen::RestoreNotLinked { .. })) {
                    let mut log = events.to_vec();
                    log.extend(published(executor));
                    serve_log(executor, &log);
                    shown.push(window.step(StepInput::TryAgain).await);
                }
                shown
            }
        );
        screens
    }

    /// On a computer not linked to an identity yet, a lost custody epoch of the identity the words
    /// name is recovered by "Restore with recovery phrase" — the way back the lost-epoch screen
    /// names there, "Replace master key" refusing an unlinked computer. The words are checked
    /// against the log's current master first. Both losses: the whole epochs file, and the
    /// identity's entry in a file that is there. Another identity noted and lost stays lost.
    #[tokio::test]
    async fn a_restore_on_an_unlinked_computer_recovers_a_lost_custody_epoch_with_the_right_words()
    {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        for whole_file in [true, false] {
            let dir = tempfile::tempdir().unwrap();
            let folder = PendingIncepts::file(dir.path());
            for s in [scid.as_str(), "QmOther"] {
                folder.exclusive().unwrap().establish_epoch(s).unwrap();
            }
            std::fs::remove_file(dir.path().join(crate::pending::EPOCHS_FILE_NAME)).unwrap();
            if !whole_file {
                // The file there again, holding a third identity's entry only.
                folder
                    .exclusive()
                    .unwrap()
                    .recover_epoch("QmThird")
                    .unwrap();
            }
            let vault = keychain_vault_in(dir.path());
            assert!(vault
                .custody_epoch(&scid)
                .as_ref()
                .is_err_and(crate::pending::is_lost_epoch));
            let executor = unlinked_executor(&events);

            let screens = restore_with(&executor, &vault, &events, &phrase_of(41)).await;
            assert!(
                matches!(screens.last(), Some(Screen::Restored { key_id, revoked, .. })
                    if key_id == "d1" && revoked == &["d2".to_string()]),
                "whole file {whole_file}: {screens:?}"
            );
            // The rotation and the revoke of the lock-out.
            assert_eq!(executor.rpc().rpc().publishes.get(), 2);
            assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
            assert_ne!(vault.custody_epoch(&scid).unwrap(), 0);
            assert!(vault
                .custody_epoch("QmOther")
                .as_ref()
                .is_err_and(crate::pending::is_lost_epoch));
            shows_no_word(&screens, &phrase_of(41), &[]);
        }
    }

    /// A key of the identity already sealed in a file here, on a computer whose new items go to the
    /// keychain: the restore asks that key's passphrase, once the words have named the identity,
    /// and keeps the new key where the old one rests.
    #[tokio::test]
    async fn a_restore_asks_the_passphrase_of_a_key_sealed_here_where_new_items_are_not_sealed() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let did = did_of(&scid);
        let dir = tempfile::tempdir().unwrap();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        Vault::store_master(
            &open_vault(dir.path()).unlocking(pass()),
            &scid,
            0,
            Secret::new(words::master_key(&seed, 0).unwrap().to_bytes()),
        )
        .unwrap();
        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(crate::store::PlacedStore::new(
                Box::new(FileStore::new(dir.path())),
                Some(Box::new(crate::store::MemoryStore::as_kind(
                    crate::store::StoreKind::Keychain,
                ))),
                dir.path().join("claim.lock"),
            )),
            PendingIncepts::file(dir.path()),
            CHEAP,
        ));
        assert!(!vault.needs_passphrase());
        assert!(vault.needs_passphrase_for(&scid).unwrap());
        let executor = unlinked_executor(&events);

        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.into(),
                        })
                        .await,
                );
                for passphrase in ["not the one it has", PASSPHRASE] {
                    if !matches!(shown.last(), Some(Screen::EnterPassphrase { .. })) {
                        return shown;
                    }
                    shown.push(
                        window
                            .step(StepInput::Passphrase {
                                passphrase: passphrase.to_string().into(),
                                confirm: None,
                            })
                            .await,
                    );
                }
                if matches!(shown.last(), Some(Screen::RestoreDevices { .. })) {
                    shown.push(
                        window
                            .step(StepInput::LockOut {
                                key_ids: vec![],
                                name: Some("Desk".into()),
                                since: None,
                            })
                            .await,
                    );
                }
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::EnterPassphrase { error: None }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::EnterPassphrase { error: Some(_) }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[3], Screen::RestoreDevices { did: shown, .. } if shown == &did),
            "{screens:?}"
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 1, "{screens:?}");
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        assert!(vault.needs_passphrase_for(&scid).unwrap());
    }

    /// The same lost epoch, and words that are not the identity's: nothing is recovered — the
    /// custody folder's files are as they were — and nothing is published.
    #[tokio::test]
    async fn a_restore_with_the_wrong_words_recovers_no_lost_custody_epoch() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let dir = tempfile::tempdir().unwrap();
        PendingIncepts::file(dir.path())
            .exclusive()
            .unwrap()
            .establish_epoch(&scid)
            .unwrap();
        std::fs::remove_file(dir.path().join(crate::pending::EPOCHS_FILE_NAME)).unwrap();
        let metadata = dir.path().join(crate::pending::METADATA_FILE_NAME);
        let before = std::fs::read(&metadata).unwrap();
        let vault = keychain_vault_in(dir.path());
        let executor = unlinked_executor(&events);

        let screens = restore_with(&executor, &vault, &events, &phrase_of(9)).await;
        assert!(
            matches!(screens.last(), Some(Screen::EnterWords { error: Some(m), .. }) if m == NOT_THESE_WORDS),
            "{screens:?}"
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
        assert_eq!(std::fs::read(&metadata).unwrap(), before);
        assert!(!dir.path().join(crate::pending::EPOCHS_FILE_NAME).exists());
        assert!(vault
            .custody_epoch(&scid)
            .as_ref()
            .is_err_and(crate::pending::is_lost_epoch));
    }

    /// End to end: a first restore on an unlinked computer stops as a crash would after the
    /// identity's first epoch entry and before its note (the metadata's write fails: its temp name
    /// is taken), or before the entry (the epochs file's write fails). The next start, the same
    /// words restore the identity: the epoch read as it is in the first case, a fresh start in the
    /// second.
    #[tokio::test]
    async fn a_first_restore_stopped_around_its_first_epoch_restores_on_the_next_start() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        for stopped in [
            crate::pending::METADATA_FILE_NAME,
            crate::pending::EPOCHS_FILE_NAME,
        ] {
            let dir = tempfile::tempdir().unwrap();
            // The restore notes the log's head in the folder before it makes the epoch; noted
            // already, so the write stopped below is the epoch's.
            PendingIncepts::file(dir.path())
                .mark_head_used(
                    &scid,
                    &ad4m_identity_core::fold(&events).unwrap().head(),
                    &|_| true,
                )
                .unwrap();
            let blocked = dir
                .path()
                .join(format!("{stopped}.{}.tmp", std::process::id()));
            std::fs::create_dir_all(&blocked).unwrap();
            let executor = unlinked_executor(&events);
            let screens = restore_with(
                &executor,
                &keychain_vault_in(dir.path()),
                &events,
                &phrase_of(41),
            )
            .await;
            assert!(
                matches!(screens.last(), Some(Screen::Failed { .. })),
                "{stopped}: {screens:?}"
            );
            assert_eq!(executor.rpc().rpc().publishes.get(), 0);
            std::fs::remove_dir_all(&blocked).unwrap();

            // The next start: a new vault on the same folder (nothing of the key was kept).
            let vault = keychain_vault_in(dir.path());
            let epoch = vault.custody_epoch(&scid);
            if stopped == crate::pending::METADATA_FILE_NAME {
                assert!(matches!(epoch, Ok(e) if e != 0), "{epoch:?}");
            } else {
                assert!(matches!(epoch, Ok(0)), "{epoch:?}");
            }
            let screens = restore_with(&executor, &vault, &events, &phrase_of(41)).await;
            assert!(
                matches!(screens.last(), Some(Screen::Restored { .. })),
                "{stopped}: {screens:?}"
            );
            assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        }
    }

    /// The client's refusals that name no cause a person can read are said in plain words.
    #[test]
    fn a_stale_log_or_list_and_an_unconfirmed_write_are_said_in_plain_words() {
        use ad4m_identity_core::record::RecordError;
        let said = |e: ClientError| match failed(&e) {
            Screen::Failed { message } => message,
            screen => panic!("{screen:?}"),
        };
        let behind =
            "This computer got an old copy of your identity. Nothing was signed. Try again \
                      in a moment.";
        assert_eq!(said(ClientError::ServedLog { served: 1, used: 2 }), behind);
        assert_eq!(said(ClientError::LogBehind { index: 2 }), behind);
        assert_eq!(
            said(ClientError::ForkedLog { seq: 2 }),
            "Your identity doesn't match the one this computer saw before. Nothing was signed."
        );
        assert_eq!(
            said(ClientError::WriteReceipt(RecordError::NoEntry("d1".into()))),
            "Saved, but this device couldn't confirm it. Try again."
        );
        assert_eq!(
            said(ClientError::Vault(VaultError::StagedNewer { staged: 2 })),
            STAGED_NEWER
        );
        assert_eq!(said(ClientError::CustodyMoved), CUSTODY_MOVED);
        assert_eq!(said(ClientError::HolderFactSuperseded), CUSTODY_MOVED);
        assert_eq!(
            said(ClientError::Record(RecordError::StaleHolderFact {
                key_id: "d2".into(),
                n: 1,
                min: 2,
            })),
            "This computer got an old copy of your device list. Try again in a moment."
        );
    }

    /// After a publish, a stale or forked log is not said as "Nothing was signed".
    #[test]
    fn a_refused_log_after_a_publish_does_not_say_nothing_was_signed() {
        for e in [
            ClientError::ServedLog { served: 1, used: 2 },
            ClientError::LogBehind { index: 2 },
            ClientError::ForkedLog { seq: 2 },
        ] {
            let said = after_publish(&e);
            assert!(!said.contains("Nothing"), "{said}");
            assert!(said.contains("identity"), "{said}");
        }
    }

    /// A rename that lists this computer for the first time writes the proof its vault keeps of what
    /// it holds: a rotation sends it the new master key, and another device counts its copy, by that
    /// proof alone. A key kept with no proof is listed without one and owes it: the next step that
    /// opens the key proves it, which a sealed key waits for the passphrase to do.
    #[tokio::test]
    async fn naming_this_computer_for_the_first_time_records_its_own_word_of_the_master() {
        use crate::store::StoreKind;
        const PASS: &str = "a passphrase of length";
        for (kind, keeps, proven) in [
            (StoreKind::Keychain, false, false),
            (StoreKind::Keychain, true, true),
            (StoreKind::Keychain, true, false),
            (StoreKind::File, true, false),
        ] {
            let sealed = kind == StoreKind::File;
            let case = format!("sealed {sealed} keeps {keeps} proven {proven}");
            let (events, _) = crate::keylog::tests::log_with_d2(true);
            let scid = events[0].scid.clone();
            let mut record = ad4m_identity_core::record::PrivateRecord::default();
            record.devices.insert("d2".into(), named("Phone"));
            let (executor, did) = executor_with(&events, &record);
            executor.rpc().keep_puts(&events);
            let vault = Arc::new(DesktopVault::with_kdf(
                Box::new(crate::store::MemoryStore::as_kind(kind)),
                PendingIncepts::memory(),
                CHEAP,
            ));
            let passphrase = || sealed.then(|| Secret::new(PASS.to_string()));
            if keeps {
                let flow = vault.unlocking(passphrase());
                Vault::store_master(&flow, &scid, 0, Secret::new(test_master_secret(0))).unwrap();
                let epoch = vault.custody_epoch(&scid).unwrap();
                if proven {
                    let fact = proven_fact(&scid, "d1", 2, 0, 1);
                    assert!(flow.keep_holder_fact(&fact, epoch).unwrap(), "{case}");
                }
                // Nothing owed from the store itself: the rename is what notes a missing proof.
                vault.mark_landed(&scid, epoch).unwrap();
            }
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), screens) = tokio::join!(
                rename_on(
                    &executor,
                    &vault,
                    &address,
                    &mut rx,
                    &mut reply,
                    "d1".into()
                ),
                async {
                    let mut shown = vec![first.await.unwrap().unwrap()];
                    shown.push(
                        window
                            .step(StepInput::Name {
                                name: "Desk".into(),
                            })
                            .await,
                    );
                    shown
                }
            );

            assert!(matches!(&screens[1], Screen::Renamed { .. }), "{screens:?}");
            let chain = ad4m_identity_core::fold(&events).unwrap();
            let listed = || async {
                let opened = record::read(&executor, &vault.unlocking(None), &did)
                    .await
                    .unwrap()
                    .unwrap();
                opened.record.devices["d1"].clone()
            };
            let held =
                |own: &DeviceEntry| ad4m_identity_core::record::held_master(&chain, "d1", own);
            let own = listed().await;
            assert_eq!(own.name, "Desk", "{case}");
            assert_eq!(held(&own), proven.then_some(0), "{case}");
            let unproven = keeps && !proven;
            assert_eq!(vault.mark_owed(&scid).unwrap(), unproven, "{case}");
            if !unproven {
                continue;
            }

            write_owed_mark(&executor, &vault, &vault.unlocking(None), &did).await;
            if sealed {
                assert_eq!(held(&listed().await), None, "{case}");
                assert!(vault.mark_owed(&scid).unwrap(), "{case}");
                write_owed_mark(&executor, &vault, &vault.unlocking(passphrase()), &did).await;
            }
            assert_eq!(held(&listed().await), Some(0), "{case}");
            assert!(!vault.mark_owed(&scid).unwrap(), "{case}");
        }
    }

    #[test]
    fn what_fails_after_a_publish_never_says_nothing_changed() {
        let errors = [
            ClientError::Vault(VaultError::Cancelled),
            ClientError::Vault(VaultError::NotFound),
            ClientError::Vault(VaultError::Unavailable("locked".into())),
            ClientError::LogBusy,
            ClientError::OfferEnded("expired".into()),
            ClientError::NotAKeeper("d2".into()),
            ClientError::Poster("bad".into()),
            ClientError::NotTheseWords("m1".into()),
            ClientError::Rpc(RpcError {
                code: 503,
                message: "no-store-keys".into(),
            }),
        ];
        for e in &errors {
            let reason = after_publish(e);
            assert!(!reason.contains("Nothing"), "{e:?}: {reason}");
        }
    }

    /*
      Found on a real desktop: a locked login keyring held custody with no limit. The store now
      stops waiting and says the keyring is locked; the person reads what that means and what to
      do, never the store's own words.
    */
    #[test]
    fn a_locked_keyring_says_so_and_what_to_do() {
        let locked = ClientError::Vault(crate::store::keyring_locked());
        let Screen::Failed { message } = failed(&locked) else {
            panic!("failed() answers Failed");
        };
        assert_eq!(message, KEYRING_LOCKED_WORDS);
        assert!(message.contains("keyring is locked") && message.contains("Nothing was changed"));
        assert!(!message.contains("Secret Service"), "{message}");
        let after = after_publish(&locked);
        assert!(
            after.contains("keyring is locked") && !after.contains("Nothing"),
            "{after}"
        );
    }

    #[tokio::test]
    async fn a_revoke_that_also_rotates_the_master_key_publishes_the_rotation_then_the_revoke() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        // The rotation the words make (unlinking d2, which is sent no new master key), which
        // the log serves once it is published, for the revoke on top of it.
        let rotated = rotated_unlinking(&events, &["d2"]);
        executor
            .rpc()
            .rpc()
            .answer_after("identity.publish", "identity.log", log_answer(&rotated));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ((), screens) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: None,
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        // d2 may keep the master key, so the choice starts ticked.
        assert!(
            matches!(
                &screens[0],
                Screen::RevokeConfirm {
                    may_hold_master: true,
                    rotate: true,
                    ..
                }
            ),
            "{:?}",
            screens[0]
        );
        assert!(matches!(
            &screens[1],
            Screen::EnterWords {
                purpose: "revoke",
                ..
            }
        ));
        assert!(
            matches!(&screens[2], Screen::MasterRotated { index: 1, revoked, .. } if revoked == &["d2".to_string()]),
            "{:?}",
            screens[2]
        );
        // The rotation comes first and unlinks d2, which is sent no new key; the revoke is
        // signed by it. d2 ended at the rotation, so `ended_holders` does not list it.
        let mut log = events.clone();
        log.extend(published(&executor));
        assert_eq!(log.len(), 4);
        assert!(matches!(&log[2].op, Op::Rotate { .. }));
        assert!(matches!(&log[3].op, Op::Revoke { .. }));
        assert!(
            matches!(&log[2].op, Op::Rotate { unlink, .. } if unlink.len() == 1 && unlink[0].as_str() == "d2")
        );
        assert!(crate::keylog::ended_holders(&log).is_empty());
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        shows_no_word(&screens, &phrase, &[]);
    }

    /// The retry screen names the device the way the record did before the rotation: the rotation
    /// rewrites the private record without the devices it unlinks, so names read after it are gone
    /// and the screen would show the key id.
    #[tokio::test]
    async fn the_retry_screen_names_a_device_the_rotation_took_out_of_the_record() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let seal = |record: &ad4m_identity_core::record::PrivateRecord| {
            let d1 = KeySigner::new(&[2u8; 32], 0);
            let sealed = ad4m_identity_core::record::seal_record(
                &chain,
                1,
                record,
                None,
                &d1,
                &mut Fixed(7),
            )
            .unwrap();
            let receipt = ad4m_identity_core::record::sign_receipt(
                &scid,
                &sealed,
                &chain.head(),
                CLOCK.now(),
                &store_key(),
            )
            .unwrap();
            json!({ "record": sealed, "receipt": receipt })
        };
        let mut before = ad4m_identity_core::record::PrivateRecord::default();
        before.devices.insert("d2".into(), named("Test laptop"));
        let mut after = ad4m_identity_core::record::PrivateRecord::default();
        after.devices.insert("d1".into(), named("This computer"));
        let rotated = rotated_unlinking(&events, &["d2"]);
        // Serves the record as it is before the rotation, sealed to `d1`.
        let (executor, _) = executor_with(&events, &before);
        let fake = executor.rpc();
        fake.answer("identity.requests", json!([]));
        // The rotation is published: the log is the rotated one and the record is the rewrite.
        fake.answer_after("identity.publish", "identity.log", log_answer(&rotated));
        fake.answer_after("identity.publish", "identity.record", seal(&after));
        fake.refuse_after.replace(Some((
            1,
            422,
            "since is before the store appended the key".into(),
        )));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ((), screens) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: Some(1_000),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                // Cancel on the retry screen: the rotation stands and the step ends.
                drop(window);
                shown
            }
        );
        assert!(
            matches!(&screens[2], Screen::RotatedNotRevoked { key_ids, names, .. }
                if key_ids == &["d2".to_string()]
                    && names == &[Some("Test laptop".to_string())]),
            "{:?}",
            screens[2]
        );
    }

    #[tokio::test]
    async fn a_revoke_the_store_refuses_after_the_rotation_is_retried_on_its_own_with_a_corrected_time(
    ) {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let rotated = rotated_unlinking(&events, &["d2"]);
        let fake = executor.rpc().rpc();
        fake.answer_after("identity.publish", "identity.log", log_answer(&rotated));
        // The store takes the rotation and refuses the revoke's time.
        fake.refuse_after.replace(Some((
            1,
            422,
            "since is before the store appended the key".into(),
        )));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: Some(1_000),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                // A retry that is refused again shows the screen again, with the words asked
                // each time.
                shown.push(
                    window
                        .step(StepInput::RetryRevoke { since: Some(2_000) })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                ex.rpc().rpc().refuse_after.replace(None);
                shown.push(
                    window
                        .step(StepInput::RetryRevoke { since: Some(3_000) })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        for at in [2, 4] {
            assert!(
                matches!(&screens[at], Screen::RotatedNotRevoked { index: 1, key_ids, reason, needs_words: true, .. }
                    if key_ids == &["d2".to_string()]
                        && reason == "That is before this device was added. Pick a later time."),
                "{at}: {:?}",
                screens[at]
            );
        }
        assert!(matches!(
            &screens[3],
            Screen::EnterWords {
                purpose: "revoke",
                ..
            }
        ));
        assert!(
            matches!(&screens[6], Screen::MasterRotated { index: 1, revoked, .. } if revoked == &["d2".to_string()]),
            "{:?}",
            screens[6]
        );
        // One rotation, never made again; each revoke tried carries the time its retry named,
        // the last being the one taken. (The fake lists the refused calls too.)
        let sent = published(&executor);
        assert_eq!(
            sent.iter()
                .filter(|e| matches!(e.op, Op::Rotate { .. }))
                .count(),
            1
        );
        assert_eq!(
            revoke_times(&sent),
            vec![Some(1_000), Some(2_000), Some(3_000)]
        );
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        shows_no_word(&screens, &phrase, &[]);
    }

    /// A revoke with a master key rotation whose rotation publishes, this computer cannot keep
    /// the new key (`vault`'s store refuses a rename) and the revoke is refused; then the retry
    /// publishes. The screens shown, and the identity's scid.
    async fn retried_after_a_rotation_not_kept(vault: &Arc<DesktopVault>) -> (Vec<Screen>, String) {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let fake = executor.rpc().rpc();
        fake.answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(&events, &["d2"])),
        );
        fake.refuse_after.replace(Some((
            1,
            422,
            "since is before the store appended the key".into(),
        )));
        keep_master(vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let said = phrase.clone();
        let ((), screens) = tokio::join!(
            revoke_on(&executor, vault, &address, &mut rx, &mut reply, "d2".into()),
            // Moved in, so the window closes after the last step: a screen that waits for "Try
            // again" ends with it.
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: Some(1_000),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: said.clone().into(),
                        })
                        .await,
                );
                ex.rpc().rpc().refuse_after.replace(None);
                shown.push(
                    window
                        .step(StepInput::RetryRevoke { since: Some(2_000) })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: said.clone().into(),
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[2], Screen::RotatedNotRevoked { index: 1, .. }),
            "{:?}",
            screens[2]
        );
        shows_no_word(&screens, &phrase, &[]);
        (screens, scid)
    }

    /// The retry of a revoke publishes, and the vault holds the key the rotation staged: the retry
    /// keeps it, and the screen says the key is rotated.
    #[tokio::test]
    async fn a_retried_revoke_keeps_the_new_master_key_the_rotation_left_staged() {
        let vault = RefusesRename::once();
        let (screens, scid) = retried_after_a_rotation_not_kept(&vault).await;
        assert!(
            matches!(&screens[4], Screen::MasterRotated { index: 1, revoked, .. }
                if revoked == &["d2".to_string()]),
            "{:?}",
            screens[4]
        );
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
    }

    /// The retry of a revoke publishes, and this computer still cannot keep the new key: the screen
    /// is the one for a key not kept, never "This computer has the new master key".
    #[tokio::test]
    async fn a_retried_revoke_that_cannot_keep_the_new_master_key_says_so() {
        let vault = RefusesRename::always();
        let (screens, scid) = retried_after_a_rotation_not_kept(&vault).await;
        assert!(
            matches!(&screens[4], Screen::MasterNotKept { index: 1, revoked, reason, .. }
                if revoked == &["d2".to_string()] && reason.contains("refused")),
            "{:?}",
            screens[4]
        );
        // The old key stays kept, and the new one stays staged for the way back.
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
        assert_eq!(vault.staged_index(&scid).unwrap(), Some(1));
    }

    /// A revoke with a master key rotation that publishes both, and this computer cannot keep
    /// the new key: then "Try again" `attempts` times, with the executor refusing to publish where
    /// the attempt says so. The screens shown.
    async fn tried_again_after_a_revoke_not_kept(
        vault: &Arc<DesktopVault>,
        refused: &[bool],
    ) -> Vec<Screen> {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        executor.rpc().rpc().answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(&events, &["d2"])),
        );
        keep_master(vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let ((), screens) = tokio::join!(
            revoke_on(&executor, vault, &address, &mut rx, &mut reply, "d2".into()),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: Some(1_000),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                for refuse in refused {
                    shown.push(window.step(StepInput::TryAgain).await);
                    let refusal = refuse.then(|| (0, 503, "the store did not answer".into()));
                    ex.rpc().rpc().refuse_after.replace(refusal);
                    shown.push(
                        window
                            .step(StepInput::TwelveWords {
                                words: phrase.clone().into(),
                            })
                            .await,
                    );
                }
                shown
            }
        );
        screens
    }

    /// The revoke stands whatever the next try at keeping a master key does: every screen after
    /// it still names the revoked device.
    #[tokio::test]
    async fn a_try_again_still_names_the_devices_already_revoked() {
        let screens =
            tried_again_after_a_revoke_not_kept(&RefusesRename::always(), &[true, false]).await;
        for at in [2, 4, 6] {
            assert!(
                matches!(&screens[at], Screen::MasterNotKept { revoked, .. }
                    if revoked == &["d2".to_string()]),
                "{at}: {screens:?}"
            );
        }

        let screens = tried_again_after_a_revoke_not_kept(&RefusesRename::once(), &[false]).await;
        assert!(
            matches!(&screens[2], Screen::MasterNotKept { .. }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[4], Screen::MasterRotated { revoked, .. }
                if revoked == &["d2".to_string()]),
            "{screens:?}"
        );
    }

    /// `d2`'s `confirm-revoke` request to revoke itself and rotate the master key, signed by `d2`
    /// at the head of `events`, as the request box lists it.
    fn signed_rotate_request(events: &[Event]) -> Value {
        use ad4m_identity_core::build::Signer;
        use sha2::Digest;
        let chain = ad4m_identity_core::fold(events).unwrap();
        let did = did_of(&events[0].scid);
        let expires = CLOCK.now() + 600;
        // The poster's bytes: `JCS({body, expires})`.
        let posted = format!(
            r#"{{"body":{{"keyIds":["d2"],"kind":"confirm-revoke","rotate":true}},"expires":{expires}}}"#
        );
        let mut hash = vec![0x12, 32];
        hash.extend_from_slice(&sha2::Sha256::digest(posted.as_bytes()));
        let req = json!({
            "did": did, "store": "did:key:zStore", "keyId": "d2",
            "kelSeq": chain.head().seq, "kelHash": chain.head().hash, "method": "POST",
            "path": format!("/v1/requests/{}", events[0].scid),
            "bodyHash": bs58::encode(hash).into_string(), "nonce": "n", "expires": expires,
        });
        let bytes =
            ad4m_identity_core::signing_bytes(ad4m_identity_core::REQUEST_DOMAIN, &req).unwrap();
        let sig = Signer::sign(&KeySigner::new(&[4u8; 32], 0), &bytes);
        json!([{
            "id": "r1",
            "body": { "kind": "confirm-revoke", "keyIds": ["d2"], "rotate": true },
            "by": "d2", "created": 0, "expires": expires,
            "signed": { "req": req, "sig": format!("z{}", bs58::encode(sig).into_string()) },
        }])
    }

    /// A request that was answered but not removed from the box still says so after "Try again":
    /// the new rotation's note replaces what the last one left to hand over, and nothing about the
    /// request.
    #[tokio::test]
    async fn a_try_again_still_says_the_answered_request_may_show() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let fake = executor.rpc().rpc();
        fake.answer("identity.requests", signed_rotate_request(&events));
        fake.answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(&events, &["d2"])),
        );
        fake.refuse("identity.deleteRequest", 503, "the store did not answer");
        let vault = RefusesRename::once();
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            answer_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "r1".into()
            ),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::Answer { passphrase: None }).await);
                let words = || StepInput::TwelveWords {
                    words: phrase_of(41).into(),
                };
                shown.push(window.step(words()).await);
                shown.push(window.step(StepInput::TryAgain).await);
                shown.push(window.step(words()).await);
                shown
            }
        );
        let Screen::MasterNotKept { note, .. } = &screens[2] else {
            panic!("{screens:?}");
        };
        assert!(
            note.as_deref().is_some_and(|n| n.contains(NOT_REMOVED)),
            "{note:?}"
        );
        let Screen::MasterRotated { note, .. } = &screens[4] else {
            panic!("{screens:?}");
        };
        assert!(
            note.as_deref().is_some_and(|n| n.contains(NOT_REMOVED)),
            "{note:?}"
        );
    }

    #[tokio::test]
    async fn the_time_picked_with_a_revoke_and_a_master_key_rotation_reaches_the_revoke() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        executor.rpc().rpc().answer_after(
            "identity.publish",
            "identity.log",
            log_answer(&rotated_unlinking(&events, &["d2"])),
        );
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: true,
                            since: Some(1_000),
                        })
                        .await,
                );
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase_of(41).into(),
                        })
                        .await,
                );
                shown
            }
        );
        assert!(
            matches!(&screens[2], Screen::MasterRotated { .. }),
            "{:?}",
            screens[2]
        );
        let revoke = published(&executor).pop().unwrap();
        assert!(matches!(
            &revoke.op,
            Op::Revoke {
                since: Some(1_000),
                ..
            }
        ));
    }

    #[tokio::test]
    async fn a_revoke_without_the_choice_publishes_a_plain_revoke() {
        let (events, _) = crate::keylog::tests::log_with_d2(false);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(
                    window
                        .step(StepInput::Revoke {
                            passphrase: None,
                            rotate: false,
                            since: None,
                        })
                        .await,
                );
                shown
            }
        );
        // A device that never could keep the master key: the choice starts unticked.
        assert!(matches!(
            &screens[0],
            Screen::RevokeConfirm {
                may_hold_master: false,
                rotate: false,
                ..
            }
        ));
        assert!(
            matches!(&screens[1], Screen::Revoked { .. }),
            "{:?}",
            screens[1]
        );
        assert!(matches!(&published(&executor)[0].op, Op::Revoke { .. }));
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    }

    #[tokio::test]
    async fn a_restore_finds_the_identity_of_the_words_and_ticks_its_devices_to_lock_out() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let did = did_of(&events[0].scid);
        let executor = executor_of(&events);
        // This computer speaks for no identity yet.
        *executor.rpc().rpc().held.borrow_mut() = None;
        executor
            .rpc()
            .rpc()
            .answer("identity.keyOwner", Value::Null);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        let phrase = phrase_of(41);
        let ex = &executor;
        let owner = json!({ "did": did, "keyId": "m0", "added": 0, "revoked": null });
        let ((), screens) = tokio::join!(
            restore_on(&executor, &vault, &address, &mut rx, &mut reply),
            async move {
                let mut shown = vec![first.await.unwrap().unwrap()];
                // The store knows no identity of these words yet.
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.clone().into(),
                        })
                        .await,
                );
                ex.rpc().rpc().answer("identity.keyOwner", owner);
                shown.push(
                    window
                        .step(StepInput::TwelveWords {
                            words: phrase.into(),
                        })
                        .await,
                );
                // The window closes on the device list.
                shown
            }
        );
        assert!(matches!(
            &screens[0],
            Screen::EnterWords {
                purpose: "restore",
                ..
            }
        ));
        assert!(
            matches!(&screens[1], Screen::EnterWords { error: Some(m), .. } if m == NOT_THESE_WORDS),
            "{:?}",
            screens[1]
        );
        let Screen::RestoreDevices {
            did: shown_did,
            devices,
            note,
        } = &screens[2]
        else {
            panic!("{:?}", screens[2]);
        };
        assert_eq!(shown_did, &did);
        // No record to name them: listed by key, every one ticked, and the screen says why.
        let ids: Vec<(&str, bool)> = devices
            .iter()
            .map(|d| (d.key_id.as_str(), d.lock_out))
            .collect();
        assert_eq!(ids, [("d1", true), ("d2", true)]);
        assert!(note.is_some());
        // Closed before finishing: nothing published, nothing kept.
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
        assert!(!vault.holds(&events[0].scid).unwrap());
        shows_no_word(&screens, &phrase_of(41), &[]);
    }

    #[tokio::test]
    async fn a_computer_that_speaks_for_an_identity_restores_nothing() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let executor = executor_of(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        restore_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(matches!(&screen, Screen::Failed { .. }), "{screen:?}");
        assert!(executor.rpc().rpc().called("identity.keyOwner").is_empty());
    }

    #[tokio::test]
    async fn the_only_copy_of_the_master_key_is_never_removed() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            remove_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::Remove).await);
                shown
            }
        );
        assert!(matches!(&screens[0], Screen::RemoveMaster { error: None }));
        // No record lists another copy: refused, with the reason, and the key stays.
        assert!(
            matches!(&screens[1], Screen::Failed { message } if message == ONLY_COPY),
            "{:?}",
            screens[1]
        );
        assert!(vault.holds(&scid).unwrap());

        // Another device listed as holding it, by no signed word of its own: still the only
        // copy, since any linked device can write that entry.
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let mut d2 = named("Phone");
        d2.holds_master = Holds::Yes;
        d2.master_index = Some(0);
        record.devices.insert("d2".into(), d2);
        let (listing, _) = executor_with(&events, &record);
        listing.rpc().keep_puts(&events);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            remove_master_on(&listing, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::Remove).await);
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::Failed { message } if message == ONLY_COPY),
            "{:?}",
            screens[1]
        );
        assert!(vault.holds(&scid).unwrap());

        // A computer that keeps none has nothing to remove.
        let empty = memory_vault(crate::store::StoreKind::Keychain);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        remove_master_on(&executor, &empty, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(matches!(&screen, Screen::Failed { .. }), "{screen:?}");
    }

    /// The logout through the window's remove step, with another device (`d2`) holding the current
    /// master #0. The kept key goes; a stage at or behind the log goes with it (a refresh would
    /// bring the removed key back); a stage ahead of the log is another app's rotation in flight
    /// and stays. One rule, the client's: the service removes nothing after it.
    #[tokio::test]
    async fn a_logout_takes_the_kept_key_and_a_stage_up_to_the_log_but_not_one_ahead() {
        // (staged index, staged index left after the logout)
        for (staged, left) in [(None, None), (Some(0), None), (Some(1), Some(1))] {
            let (events, _) = crate::keylog::tests::log_with_d2(true);
            let scid = events[0].scid.clone();
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let mut record = ad4m_identity_core::record::PrivateRecord::default();
            let here = vault.vault_id(&scid).unwrap();
            record
                .devices
                .insert("d1".into(), this_computer(None, true, Some((0, here))));
            // Another vault's copy: a holding names its vault, or it proves none.
            let d2 = by_own_word(named("Phone"), &scid, "d2", 4, 0);
            record.devices.insert("d2".into(), d2);
            let (executor, did) = executor_with(&events, &record);
            executor.rpc().keep_puts(&events);
            keep_master(&vault, &scid, 0);
            if let Some(index) = staged {
                let seed = words::seed(&words::from_entropy(&[41u8; 16]));
                let key = words::master_key(&seed, index).unwrap();
                Vault::stage_master(
                    &vault.unlocking(None),
                    &scid,
                    index,
                    Secret::new(key.to_bytes()),
                    &ad4m_identity_client::StageToken([0xe; 16]),
                )
                .unwrap();
            }
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), screens) = tokio::join!(
                remove_master_on(&executor, &vault, &address, &mut rx, &mut reply),
                async {
                    let mut shown = vec![first.await.unwrap().unwrap()];
                    shown.push(window.step(StepInput::Remove).await);
                    shown
                }
            );
            assert!(matches!(&screens[0], Screen::RemoveMaster { error: None }));
            assert!(
                matches!(&screens[1], Screen::MasterRemoved),
                "staged {staged:?}: {:?}",
                screens[1]
            );
            // The write before the forget, then the holder mark from what the vault keeps after
            // it (ad4m's `remove_master`): both say this computer holds no master key.
            assert_eq!(executor.rpc().called("identity.recordPut").len(), 2);
            let opened = record::read(&executor, &vault.unlocking(None), &did)
                .await
                .unwrap()
                .unwrap();
            assert_eq!(opened.version, 3);
            assert_eq!(opened.record.devices["d1"].holds_master, Holds::No);
            assert_eq!(opened.record.devices["d1"].master_index, None);
            // And by this computer's own signed word.
            let fact = opened.record.devices["d1"].holder_fact.as_ref().unwrap();
            assert!(!fact.holds_master);
            assert!(!vault.holds(&scid).unwrap(), "staged {staged:?}");
            assert_eq!(vault.master_index(&scid).unwrap(), None);
            assert_eq!(
                vault.staged_index(&scid).unwrap(),
                left,
                "staged {staged:?}"
            );
        }
    }

    /// A master key waiting in this computer's inbox is acknowledged before the kept one is
    /// forgotten, so a later take cannot bring it back. While the store does not answer the
    /// acknowledgement the key stays, the remove screen says so, and Remove asks again.
    #[tokio::test]
    async fn a_removal_whose_acknowledgement_failed_keeps_the_key_and_asks_again() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let d2 = by_own_word(named("Phone"), &scid, "d2", 4, 0);
        record.devices.insert("d2".into(), d2);
        let (executor, _) = executor_with(&events, &record);
        executor.rpc().keep_puts(&events);
        executor
            .rpc()
            .answer("identity.inbox", json!([{ "id": "m1", "kind": "master" }]));
        executor.rpc().answer("identity.inboxAck", json!({}));
        executor
            .rpc()
            .refuse("identity.inboxAck", 503, "the store is down");
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);

        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            remove_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::Remove).await);
                let held = vault.holds(&scid).unwrap();
                executor
                    .rpc()
                    .refusals
                    .borrow_mut()
                    .remove("identity.inboxAck");
                shown.push(window.step(StepInput::Remove).await);
                (shown, held)
            }
        );
        let (screens, held_after_failure) = screens;
        assert!(
            matches!(&screens[1], Screen::RemoveMaster { error: Some(error) } if error == REMOVE_UNFINISHED),
            "{screens:?}"
        );
        assert!(
            held_after_failure,
            "the key left before the acknowledgement"
        );
        assert!(matches!(&screens[2], Screen::MasterRemoved), "{screens:?}");
        assert!(!vault.holds(&scid).unwrap());
        assert_eq!(
            executor.rpc().called("identity.inboxAck"),
            vec![json!({ "id": "m1" }), json!({ "id": "m1" })]
        );
    }

    /// A keychain that keeps `scid`'s key as an earlier version did, with nothing beside it to
    /// say which master it is.
    fn unindexed_vault(scid: &str) -> (Arc<crate::store::MemoryStore>, Arc<DesktopVault>) {
        use crate::store::SecretStore as _;
        let store = Arc::new(crate::store::MemoryStore::as_kind(
            crate::store::StoreKind::Keychain,
        ));
        store
            .put(&crate::store::item_name(scid), b"an earlier item")
            .unwrap();
        let vault = DesktopVault::new(Box::new(store.clone()), PendingIncepts::memory());
        (store, Arc::new(vault))
    }

    /// A kept key that does not say its index cannot be removed: refused before anything is
    /// written, never reported as removed.
    #[tokio::test]
    async fn a_kept_key_of_unknown_index_is_not_reported_removed() {
        use crate::store::SecretStore as _;
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let d2 = by_own_word(named("Phone"), &scid, "d2", 4, 0);
        record.devices.insert("d2".into(), d2);
        let (executor, _) = executor_with(&events, &record);
        executor.rpc().keep_puts(&events);
        let (store, vault) = unindexed_vault(&scid);

        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            remove_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                if matches!(shown[0], Screen::RemoveMaster { .. }) {
                    shown.push(window.step(StepInput::Remove).await);
                }
                shown
            }
        );
        assert!(
            matches!(screens.last(), Some(Screen::Failed { message }) if message == UNKNOWN_KEY),
            "{screens:?}"
        );
        assert!(executor.rpc().called("identity.recordPut").is_empty());
        assert!(store.contains(&crate::store::item_name(&scid)).unwrap());
    }

    /// Nor is it rotated: the new key could not be kept over it, so nothing is published.
    #[tokio::test]
    async fn a_kept_key_of_unknown_index_is_not_rotated() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let (_, vault) = unindexed_vault(&scid);
        let (address, mut rx, mut reply, window, first) = opened();
        drop(window);
        rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::Failed { message } if message == UNKNOWN_KEY),
            "{screen:?}"
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    /// Nor on a computer that restores the identity over it.
    #[tokio::test]
    async fn a_restore_over_a_key_of_unknown_index_publishes_nothing() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let executor = unlinked_executor(&events);
        let (_, vault) = unindexed_vault(&events[0].scid);
        let screens = restore_with(&executor, &vault, &events, &phrase_of(41)).await;
        assert!(
            matches!(screens.last(), Some(Screen::Failed { message }) if message == UNKNOWN_KEY),
            "{screens:?}"
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    /// Nor by a revoke with "Also replace master key": refused before a word is asked, with
    /// nothing published.
    #[tokio::test]
    async fn a_revoke_that_would_rotate_a_key_of_unknown_index_publishes_nothing() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let executor = executor_of(&events);
        let (_, vault) = unindexed_vault(&events[0].scid);
        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screen) = tokio::join!(
            revoke_on(
                &executor,
                &vault,
                &address,
                &mut rx,
                &mut reply,
                "d2".into()
            ),
            async {
                let confirm = first.await.unwrap().unwrap();
                assert!(
                    matches!(confirm, Screen::RevokeConfirm { .. }),
                    "{confirm:?}"
                );
                let screen = window
                    .step(StepInput::Revoke {
                        passphrase: None,
                        rotate: true,
                        since: None,
                    })
                    .await;
                drop(window);
                screen
            }
        );
        assert!(
            matches!(&screen, Screen::Failed { message } if message == UNKNOWN_KEY),
            "{screen:?}"
        );
        assert_eq!(executor.rpc().rpc().publishes.get(), 0);
    }

    /// A keychain whose delete answers and leaves the item.
    struct Undeletable(crate::store::MemoryStore);

    impl crate::store::SecretStore for Undeletable {
        fn kind(&self) -> crate::store::StoreKind {
            self.0.kind()
        }
        fn kind_of(&self, name: &str) -> Result<crate::store::StoreKind, VaultError> {
            self.0.kind_of(name)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.0.put(name, bytes)
        }
        fn put_tagged(
            &self,
            name: &str,
            bytes: &[u8],
            tag: &crate::store::ItemTag,
        ) -> Result<(), VaultError> {
            self.0.put_tagged(name, bytes, tag)
        }
        fn tag_of(&self, name: &str) -> Result<Option<crate::store::ItemTag>, VaultError> {
            self.0.tag_of(name)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.0.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.0.contains(name)
        }
        fn delete(&self, _: &str) -> Result<(), VaultError> {
            Ok(())
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.0.claim_public(name, bytes)
        }
        fn claim_secret(
            &self,
            name: &str,
            bytes: &[u8],
        ) -> Result<zeroize::Zeroizing<Vec<u8>>, VaultError> {
            self.0.claim_secret(name, bytes)
        }
    }

    /// "Removed" is said only of a key that is gone.
    #[tokio::test]
    async fn a_key_still_there_after_the_removal_is_not_reported_removed() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        // Another copy is one in another vault.
        let d2 = by_own_word(named("Phone"), &scid, "d2", 4, 0);
        record.devices.insert("d2".into(), d2);
        let (executor, _) = executor_with(&events, &record);
        executor.rpc().keep_puts(&events);
        let vault = Arc::new(DesktopVault::new(
            Box::new(Undeletable(crate::store::MemoryStore::as_kind(
                crate::store::StoreKind::Keychain,
            ))),
            PendingIncepts::memory(),
        ));
        keep_master(&vault, &scid, 0);

        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            remove_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                shown.push(window.step(StepInput::Remove).await);
                shown
            }
        );
        assert!(
            matches!(&screens[1], Screen::Failed { message } if message == STILL_KEPT),
            "{screens:?}"
        );
    }

    /// The log of `log_with_d2`, rotated once to master #1 elsewhere.
    fn rotated_log() -> Vec<Event> {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        rotated_unlinking(&events, &[])
    }

    /// `events` rotated to master #1 (the words of `phrase_of(41)`), unlinking `unlink`.
    fn rotated_unlinking(events: &[Event], unlink: &[&str]) -> Vec<Event> {
        let mut events = events.to_vec();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let m1 = words::master_key(&seed, 1).unwrap();
        let salt = bs58::encode(words::salt(&seed, 1)).into_string();
        let (next, _) = words::next_commitment(&seed, 2).unwrap();
        let unlink: Vec<ad4m_identity_core::KeyId> = unlink
            .iter()
            .map(|k| ad4m_identity_core::KeyId::from(*k))
            .collect();
        events.push(
            ad4m_identity_core::build::rotate(&chain, &m1, &salt, Some(next), &unlink).unwrap(),
        );
        ad4m_identity_core::fold(&events).unwrap();
        events
    }

    /// `at_1` (the log of `rotated_log`) rotated once more, to master #2.
    fn rotated_again(at_1: &[Event]) -> Vec<Event> {
        let mut events = at_1.to_vec();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let m2 = words::master_key(&seed, 2).unwrap();
        let salt = bs58::encode(words::salt(&seed, 2)).into_string();
        let (next, _) = words::next_commitment(&seed, 3).unwrap();
        events
            .push(ad4m_identity_core::build::rotate(&chain, &m2, &salt, Some(next), &[]).unwrap());
        assert_eq!(
            ad4m_identity_core::fold(&events)
                .unwrap()
                .state()
                .masters
                .len(),
            3
        );
        events
    }

    /// This computer keeps master #0; another app here, rebuilding from the words, staged #2 and
    /// its publish is on its way; the log is at #1. A refresh leaves #2 (ahead of the log), forgets
    /// #0 (behind it) and asks for the current key — and the forget must not take the stage with
    /// it. The publish of #2 then lands, the rotating flow is cut off before its promote, and the
    /// next refresh promotes #2.
    async fn a_stage_ahead_of_the_log_outlives_forgetting_the_kept_key(
        vault: &DesktopVault,
        passphrase: Option<&str>,
    ) {
        let at_1 = rotated_log();
        let at_2 = rotated_again(&at_1);
        let scid = at_1[0].scid.clone();
        let did = did_of(&scid);
        let executor = executor_of(&at_1);
        executor
            .rpc()
            .rpc()
            .answer("identity.postRequest", json!({ "id": "r9" }));
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let key = |index| Secret::new(words::master_key(&seed, index).unwrap().to_bytes());
        let flow = vault.unlocking(passphrase.map(|p| Secret::new(p.to_string())));
        flow.store_master(&scid, 0, key(0)).unwrap();
        flow.stage_master(
            &scid,
            2,
            key(2),
            &ad4m_identity_client::StageToken([0xd; 16]),
        )
        .unwrap();

        let refreshed = refresh_master(&executor, &vault.unlocking(None), &did, &CLOCK, &RANDOM)
            .await
            .unwrap();
        assert!(matches!(refreshed, Refreshed::Asked(_)), "{refreshed:?}");
        assert_eq!(executor.rpc().rpc().called("identity.postRequest").len(), 1);
        assert_eq!(vault.master_index(&scid).unwrap(), None);
        assert_eq!(vault.staged_index(&scid).unwrap(), Some(2));

        // The publish of #2 lands; the flow that staged it never promotes.
        serve_log(&executor, &at_2);
        let refreshed = refresh_master(&executor, &vault.unlocking(None), &did, &CLOCK, &RANDOM)
            .await
            .unwrap();
        assert!(
            matches!(refreshed, Refreshed::Promoted { index: 2, .. }),
            "{refreshed:?}"
        );
        assert_eq!(vault.staged_index(&scid).unwrap(), None);
        assert_eq!(vault.master_index(&scid).unwrap(), Some(2));
        let unlocked = flow
            .unlock(&scid, ad4m_identity_client::MasterUse::Link, 0)
            .unwrap();
        assert_eq!(
            Signer::key(unlocked.signer(0).unwrap()),
            Signer::key(&KeySigner::new(key(2).expose(), 2))
        );
    }

    #[tokio::test]
    async fn a_refresh_keeps_a_stage_ahead_of_the_log_in_a_sealed_file() {
        let dir = tempfile::tempdir().unwrap();
        a_stage_ahead_of_the_log_outlives_forgetting_the_kept_key(
            &open_vault(dir.path()),
            Some(PASSPHRASE),
        )
        .await;
    }

    /// A write that got no fact signed can leave `holdsMaster: false` beside this computer's own
    /// fact that it keeps a key. The record still claims a key then ([`claims_master`]): the state
    /// read of an empty vault writes the newer "keeps none" fact, once.
    #[tokio::test]
    async fn a_lost_master_keys_own_fact_is_ended_too() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let mut entry = this_computer(None, false, None);
        entry.holder_fact = Some(proven_fact(&scid, "d1", 2, 0, 4));
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d1".into(), entry);
        let (fake, did) = fake_with(&events, &record);
        fake.keep_puts(&events);
        fake.answer("identity.inboxSealed", json!([]));
        let enc = ad4m_identity_client::SoftEncKey::new(ad4m_identity_core::X25519Secret::from(
            crate::keylog::tests::D1_ENC_SECRET,
        ));
        let executor =
            ViaExecutor::new(WithEncKey::new(fake, Box::new(enc), Box::new(SystemClock)));
        let vault = memory_vault(crate::store::StoreKind::Keychain);

        public_state_on(Some(&executor), &vault).await;
        let record = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap()
            .record;
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let fact = ad4m_identity_core::record::own_fact(&chain, "d1", &record.devices["d1"])
            .expect("this computer's own fact");
        assert!(!fact.holds_master);
        assert!(fact.n > 4, "n = {}", fact.n);
        assert_eq!(record.devices["d1"].holds_master, Holds::No);
        let written = executor.rpc().rpc().called("identity.recordPut").len();
        public_state_on(Some(&executor), &vault).await;
        assert_eq!(
            executor.rpc().rpc().called("identity.recordPut").len(),
            written
        );
    }

    /// A master key lost with no removal (a wiped store, a reinstall) leaves the record counting
    /// this computer as a copy: the state read finds the vault empty and `unlist_lost_master` lists
    /// it as keeping none, once, also while a master key waits. With a key kept, even one that says
    /// no index, or with the record claiming none for this computer, nothing is written.
    #[tokio::test]
    async fn a_lost_master_key_is_no_longer_listed_as_held() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let listed = |holds: bool| {
            let mut record = ad4m_identity_core::record::PrivateRecord::default();
            record.devices.insert(
                "d1".into(),
                this_computer(None, holds, holds.then_some((0, VaultId([1; 16])))),
            );
            let (fake, did) = fake_with(&events, &record);
            fake.keep_puts(&events);
            fake.answer("identity.inboxSealed", json!([]));
            // Behind `d1`'s own enc key, which opens the record.
            let enc = ad4m_identity_client::SoftEncKey::new(
                ad4m_identity_core::X25519Secret::from(crate::keylog::tests::D1_ENC_SECRET),
            );
            let executor =
                ViaExecutor::new(WithEncKey::new(fake, Box::new(enc), Box::new(SystemClock)));
            (executor, did)
        };
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, did) = listed(true);

        public_state_on(Some(&executor), &vault).await;
        let record = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap()
            .record;
        assert_eq!(record.devices["d1"].holds_master, Holds::No);
        let written = executor.rpc().rpc().called("identity.recordPut").len();
        assert!(written > 0);
        public_state_on(Some(&executor), &vault).await;
        assert_eq!(
            executor.rpc().rpc().called("identity.recordPut").len(),
            written
        );

        // A key is kept, though nothing says which.
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        vault
            .shared_store()
            .put(&crate::store::item_name(&scid), b"says no index")
            .unwrap();
        let (executor, _) = listed(true);
        public_state_on(Some(&executor), &vault).await;
        assert!(executor.rpc().rpc().called("identity.recordPut").is_empty());

        // A master key waits: the lost one is un-listed all the same, and no inbox is read for it.
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, did) = listed(true);
        refresh_stale(&executor, &vault, &did, Some("d1"), true).await;
        assert!(!executor.rpc().rpc().called("identity.recordPut").is_empty());
        assert!(executor
            .rpc()
            .rpc()
            .called("identity.inboxSealed")
            .is_empty());
        assert!(!vault.holds(&scid).unwrap());

        // A computer that never held the key draws no vault id for the asking.
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, _) = listed(false);
        public_state_on(Some(&executor), &vault).await;
        assert!(executor.rpc().rpc().called("identity.recordPut").is_empty());
        assert!(!vault
            .shared_store()
            .contains(&crate::store::vault_id_name(&scid))
            .unwrap());
    }

    /// A master key that reaches this computer's inbox after the state read looked there and
    /// before the read un-lists a lost one is not taken: nothing is stored, the key waits, and
    /// "Take the master key" then stores it.
    #[tokio::test]
    async fn a_master_key_arriving_during_the_read_of_a_lost_one_is_not_taken() {
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        let (executor, scid) = joined_executor(&vault, None);
        let did = did_of(&scid);
        // The record still counts this computer as a copy; the vault keeps nothing.
        list_d2_as(
            &executor,
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let fake = executor.rpc().rpc();
        // The inbox is empty when the read looks, and the key lands as the read goes on to the
        // record.
        let offer = fake.canned.borrow()["identity.inboxSealed"].clone();
        fake.answer("identity.inboxSealed", json!([]));
        fake.answer_after("identity.record", "identity.inboxSealed", offer);

        public_state_on(Some(&executor), &vault).await;
        assert!(!vault.holds(&scid).unwrap());
        assert!(fake.called("identity.inboxAck").is_empty());
        let listed = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(listed.record.devices["d2"].holds_master, Holds::No);
        assert!(
            public_state_on(Some(&executor), &vault)
                .await
                .master_waiting
        );
        assert!(!vault.holds(&scid).unwrap());

        let (address, mut rx, mut reply, _window, first) = opened();
        take_master_on(&executor, &vault, &address, &mut rx, &mut reply).await;
        let screen = first.await.unwrap().unwrap();
        assert!(
            matches!(&screen, Screen::MasterTaken { note: None, .. }),
            "{screen:?}"
        );
        assert!(vault.holds(&scid).unwrap());
        assert_eq!(fake.called("identity.inboxAck").len(), 1);
    }

    /// A take or promote here kept the current master and its record mark did not land: this
    /// computer's custody note owes it. `refresh_stale` never refreshes a current key on its
    /// own, so the note is what hands it to `refresh_master` ([`Refreshed::Repaired`] makes the
    /// mark from it; with no record yet, as here, the mark writes its first version and reads
    /// the log once more for it). A release owes nothing, and no note owes nothing: neither
    /// reads past the log.
    #[tokio::test]
    async fn an_owed_custody_note_is_refreshed_though_the_kept_key_is_current() {
        use ad4m_identity_client::{CustodyNote, NoteToken};
        let events = rotated_log();
        let scid = events[0].scid.clone();
        let did = did_of(&scid);
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let key = |index| Secret::new(words::master_key(&seed, index).unwrap().to_bytes());
        for (note, logs_read) in [(None, 1), (Some(false), 1), (Some(true), 3)] {
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let executor = executor_of(&events);
            let flow = vault.unlocking(None);
            flow.store_master(&scid, 1, key(1)).unwrap();
            let epoch = flow.custody_epoch(&scid).unwrap();
            let note = note.map(|owed| match owed {
                true => CustodyNote::MarkOwed {
                    index: 1,
                    epoch,
                    token: NoteToken([7; 16]),
                    acquired: true,
                    recovery: None,
                    restores: None,
                },
                false => CustodyNote::Released {
                    epoch,
                    token: NoteToken([7; 16]),
                    restores: None,
                },
            });
            if let Some(note) = &note {
                assert!(flow
                    .swap_custody_note(&scid, "d1", None, Some(note))
                    .unwrap());
            }
            refresh_stale(&executor, &vault, &did, Some("d1"), false).await;
            assert_eq!(
                executor.rpc().rpc().called("identity.log").len(),
                logs_read,
                "{note:?}"
            );
            assert_eq!(vault.master_index(&scid).unwrap(), Some(1), "{note:?}");
        }
    }

    /// A take kept master #1 in a sealed file and its record write did not land (the passphrase
    /// was not given, or the put failed), and the app started again: the custody note owes the
    /// mark, no message waits, the record's recovery key waits for m1's re-attestation, and the
    /// refresh as the app starts cannot open a sealed item. "Take the
    /// master key" is offered, asks for the passphrase (again on a wrong one) and makes the mark.
    #[tokio::test]
    async fn an_owed_mark_on_a_sealed_item_is_made_by_take_with_the_passphrase() {
        use ad4m_identity_client::{CustodyNote, NoteToken};
        let dir = tempfile::tempdir().unwrap();
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let master = |index| words::master_key(&seed, index).unwrap().to_bytes();
        // The record as it was before the rotation to #1: its recovery key attested by m0.
        let (at_0, _) = crate::keylog::tests::log_with_d2(true);
        let events = rotated_log();
        let scid = events[0].scid.clone();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record
            .devices
            .insert("d1".into(), this_computer(None, false, None));
        let (executor, did) = executor_with(&events, &record);
        let chain_0 = ad4m_identity_core::fold(&at_0).unwrap();
        let recovery = ad4m_identity_core::record::attest_recovery_key(
            &chain_0,
            ad4m_identity_core::encode_x25519_multikey(&[9u8; 32]),
            &ad4m_identity_core::record::Seen::default(),
            &KeySigner::new(&master(0), 0),
        )
        .unwrap();
        let stale = ad4m_identity_core::record::seal_record(
            &chain_0,
            1,
            &record,
            Some(recovery),
            &KeySigner::new(&[2u8; 32], 0),
            &mut Fixed(7),
        )
        .unwrap();
        let receipt = ad4m_identity_core::record::sign_receipt(
            &scid,
            &stale,
            &chain_0.head(),
            CLOCK.now(),
            &store_key(),
        )
        .unwrap();
        executor.rpc().answer(
            "identity.record",
            json!({ "record": stale, "receipt": receipt }),
        );
        executor.rpc().keep_puts(&events);
        executor.rpc().answer("identity.inbox", json!([]));
        executor.rpc().answer("identity.requests", json!([]));

        // A take kept #1 here, sealed; its mark is owed.
        let vault = open_vault(dir.path());
        let flow = vault.unlocking(pass());
        flow.store_master(&scid, 1, Secret::new(master(1))).unwrap();
        let epoch = flow.custody_epoch(&scid).unwrap();
        let owed = CustodyNote::MarkOwed {
            index: 1,
            epoch,
            token: NoteToken([7; 16]),
            acquired: true,
            recovery: None,
            restores: None,
        };
        assert!(flow
            .swap_custody_note(&scid, "d1", None, Some(&owed))
            .unwrap());
        drop(flow);

        // The app starts again: nothing waits in the inbox, and the mark is offered.
        let vault = open_vault(dir.path());
        let public = public_state_on(Some(&executor), &vault).await;
        // The device key alone cannot write it (the recovery key waits for m1), and the
        // refresh as the app starts cannot open a sealed item.
        assert!(public.record_owed, "the owed mark is offered");
        assert!(
            !public.master_waiting,
            "an owed mark is not a master key sent by another device"
        );
        assert!(receipt_owed(&vault, &scid, Some("d1")));

        let (address, mut rx, mut reply, window, first) = opened();
        let ((), screens) = tokio::join!(
            take_master_on(&executor, &vault, &address, &mut rx, &mut reply),
            async {
                let mut shown = vec![first.await.unwrap().unwrap()];
                if !matches!(shown[0], Screen::EnterPassphrase { error: None }) {
                    return shown;
                }
                for passphrase in ["not the passphrase at all", PASSPHRASE] {
                    // Any other screen ends the step, and a step sent after it would wait forever.
                    if !matches!(shown.last(), Some(Screen::EnterPassphrase { .. })) {
                        break;
                    }
                    shown.push(
                        window
                            .step(StepInput::Passphrase {
                                passphrase: passphrase.into(),
                                confirm: None,
                            })
                            .await,
                    );
                }
                shown
            }
        );
        assert!(
            matches!(screens[0], Screen::EnterPassphrase { error: None }),
            "{screens:?}"
        );
        assert!(
            matches!(screens[1], Screen::EnterPassphrase { error: Some(_) }),
            "{screens:?}"
        );
        assert!(
            matches!(&screens[2], Screen::MasterTaken { did: d, note: None } if *d == did),
            "{screens:?}"
        );

        let opened = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(opened.record.devices["d1"].holds_master, Holds::Yes);
        assert_eq!(opened.record.devices["d1"].master_index, Some(1));
        assert_eq!(opened.recovery.unwrap().attestation.key_id, "m1");
        assert_eq!(
            opened.record.devices["d1"].vault,
            Some(vault.vault_id(&scid).unwrap())
        );
        let public = public_state_on(Some(&executor), &vault).await;
        assert!(
            !public.master_waiting && !public.record_owed,
            "nothing is owed now"
        );
    }

    #[tokio::test]
    async fn a_refresh_keeps_a_stage_ahead_of_the_log_in_the_keychain() {
        a_stage_ahead_of_the_log_outlives_forgetting_the_kept_key(
            &memory_vault(crate::store::StoreKind::Keychain),
            None,
        )
        .await;
    }

    /// A refresh reads both slots under the custody folder's lock. While another app on this
    /// computer holds the lock, the custody task stays free: a timer on it fires first.
    #[tokio::test]
    async fn a_refresh_waiting_for_the_custody_folder_leaves_the_custody_task_free() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let dir = tempfile::tempdir().unwrap();
        let vault = Arc::new(DesktopVault::with_kdf(
            Box::new(crate::store::MemoryStore::as_kind(
                crate::store::StoreKind::Keychain,
            )),
            PendingIncepts::file(dir.path()),
            CHEAP,
        ));
        keep_master(&vault, &scid, 0);
        let executor = executor_of(&events);
        let did = did_of(&scid);
        let (locked, is_locked) = std::sync::mpsc::channel();
        let other_app = std::thread::spawn({
            let path = dir.path().to_path_buf();
            move || {
                let other = PendingIncepts::file(path);
                let folder = other.exclusive().unwrap();
                locked.send(()).unwrap();
                std::thread::sleep(Duration::from_millis(1500));
                drop(folder);
            }
        });
        is_locked.recv().unwrap();
        let started = std::time::Instant::now();
        let refresh = refresh_stale(&executor, &vault, &did, Some("d1"), false);
        tokio::pin!(refresh);
        tokio::select! {
            () = &mut refresh => panic!("the refresh ran on the custody task, in front of its timer"),
            () = tokio::time::sleep(Duration::from_millis(100)) => {}
        }
        assert!(
            started.elapsed() < Duration::from_millis(1000),
            "the custody task waited on the folder's lock"
        );
        refresh.await;
        other_app.join().unwrap();
        assert_eq!(vault.master_index(&scid).unwrap(), Some(0));
    }

    /// A state read that promotes a rotation's staged key opens no key, so the operating system asks
    /// the person nothing: no proof is made and no mark written. Both stay owed, and the next step
    /// the person starts makes them.
    #[tokio::test]
    async fn a_state_read_that_promotes_a_key_leaves_its_proof_to_a_step_the_person_starts() {
        let (events, _) = crate::keylog::tests::log_with_d2(true);
        let scid = events[0].scid.clone();
        let rotated = rotated_unlinking(&events, &[]);
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        record.devices.insert("d1".into(), named("This computer"));
        let (executor, did) = executor_with(&rotated, &record);
        executor.rpc().keep_puts(&rotated);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        Vault::stage_master(
            &vault.unlocking(None),
            &scid,
            1,
            Secret::new(test_master_secret(1)),
            &ad4m_identity_client::StageToken([0xe; 16]),
        )
        .unwrap();

        refresh_stale(&executor, &vault, &did, Some("d1"), false).await;
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
        assert_eq!(vault.holder_fact(&scid).unwrap(), None);
        assert!(vault.mark_owed(&scid).unwrap());
        assert!(executor.rpc().called("identity.recordPut").is_empty());

        write_owed_mark(&executor, &vault, &vault.unlocking(None), &did).await;
        assert!(!vault.mark_owed(&scid).unwrap());
        let opened = record::read(&executor, &vault.unlocking(None), &did)
            .await
            .unwrap()
            .unwrap();
        let chain = ad4m_identity_core::fold(&rotated).unwrap();
        assert_eq!(
            ad4m_identity_core::record::held_master(&chain, "d1", &opened.record.devices["d1"]),
            Some(1)
        );
    }

    #[tokio::test]
    async fn a_rotated_out_master_key_is_forgotten_and_the_current_one_asked_for() {
        let events = rotated_log();
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        executor
            .rpc()
            .rpc()
            .answer("identity.postRequest", json!({ "id": "r9" }));
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 0);
        let public = public_state_on(Some(&executor), &vault).await;
        // Master #0 no longer signs: it is gone, and a holder is asked for #1.
        assert!(!vault.holds(&scid).unwrap());
        assert_eq!(public.holds_master, None);
        assert_eq!(executor.rpc().rpc().called("identity.postRequest").len(), 1);
    }

    #[tokio::test]
    async fn a_current_master_key_is_kept_and_reported_with_its_index() {
        let events = rotated_log();
        let scid = events[0].scid.clone();
        let executor = executor_of(&events);
        let vault = memory_vault(crate::store::StoreKind::Keychain);
        keep_master(&vault, &scid, 1);
        let public = public_state_on(Some(&executor), &vault).await;
        assert_eq!(public.holds_master, Some(HoldsMaster { index: Some(1) }));
        assert!(executor
            .rpc()
            .rpc()
            .called("identity.postRequest")
            .is_empty());
        // A log read behind the kept key never makes this computer forget it.
        let (behind, _) = crate::keylog::tests::log_with_d2(true);
        let executor = executor_of(&behind);
        public_state_on(Some(&executor), &vault).await;
        assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    }

    /// This computer, `d2` of `log_with_d2_enc`, keeping master #0, its log listing `listed` for it
    /// (its own custody enc key when `None`), and the store serving a record in which `d1` holds
    /// master #0, sealed to the log's readers with a `"recovery"` entry or without one.
    fn holder_with_record(
        vault: &Arc<DesktopVault>,
        listed: Option<String>,
        recovery_entry: bool,
    ) -> (Adapted, String) {
        let (executor, scid) = joined_executor(vault, listed.clone());
        let enc = listed.unwrap_or_else(|| {
            use ad4m_identity_client::EncKey;
            let d2 = Signer::key(&KeySigner::new(&[4u8; 32], 0));
            CustodyEncKey::for_device(vault.shared_store(), d2.as_str())
                .unwrap()
                .enc()
                .as_str()
                .to_string()
        });
        let (events, _) = crate::keylog::tests::log_with_d2_enc(true, enc);
        let chain = ad4m_identity_core::fold(&events).unwrap();
        let mut record = ad4m_identity_core::record::PrivateRecord::default();
        let d1 = named("Laptop");
        // By its own word, so a rotation sends it the new key.
        let d1 = by_own_word(d1, &scid, "d1", 2, 0);
        record.devices.insert("d1".into(), d1);
        record.devices.insert(
            "d2".into(),
            this_computer(None, true, Some((0, VaultId([1; 16])))),
        );
        let seed = words::seed(&words::from_entropy(&[41u8; 16]));
        let recovery = recovery_entry.then(|| {
            let key = ad4m_identity_core::x25519_multikey_of(&words::recovery_secret(&seed));
            let master = words::master_key(&seed, 0).unwrap();
            let seen = ad4m_identity_core::record::Seen::default();
            ad4m_identity_core::record::attest_recovery_key(&chain, key, &seen, &master).unwrap()
        });
        let d1_signer = KeySigner::new(&[2u8; 32], 0);
        let sealed = ad4m_identity_core::record::seal_record(
            &chain,
            1,
            &record,
            recovery,
            &d1_signer,
            &mut Fixed(7),
        )
        .unwrap();
        let receipt = ad4m_identity_core::record::sign_receipt(
            &scid,
            &sealed,
            &chain.head(),
            CLOCK.now(),
            &store_key(),
        )
        .unwrap();
        let fake = executor.rpc().rpc();
        fake.answer(
            "identity.record",
            json!({ "record": sealed, "receipt": receipt }),
        );
        fake.keep_puts(&events);
        // The rotation the words make, which the log serves once it is published.
        let mut rotated = events.clone();
        let m1 = words::master_key(&seed, 1).unwrap();
        let salt = bs58::encode(words::salt(&seed, 1)).into_string();
        let (next, _) = words::next_commitment(&seed, 2).unwrap();
        rotated
            .push(ad4m_identity_core::build::rotate(&chain, &m1, &salt, Some(next), &[]).unwrap());
        fake.answer_after("identity.publish", "identity.log", log_answer(&rotated));
        keep_master(vault, &scid, 0);
        (executor, scid)
    }

    /// "Replace master key" on a computer whose log lists an enc key it lost: the words sign the
    /// rotation and this computer keeps the new key. With no `"recovery"` entry in the record, ad4m's
    /// hand-over cannot open it, stops there and pushes to no one, and the screen says so — not that
    /// the device list catches up. The same record with this computer's own key listed opens, `d1` is
    /// pushed the key and the list is written; so is a lost key with a `"recovery"` entry, which the
    /// words open. A list write that fails for another reason is said to catch up.
    #[tokio::test]
    async fn rotating_the_master_key_with_a_lost_enc_key_says_no_other_device_was_sent_it() {
        let lost = || Some(ad4m_identity_core::encode_x25519_multikey(&[5u8; 32]));
        for (listed, recovery_entry, stopped) in [
            (lost(), false, true),
            (None, false, false),
            (lost(), true, false),
        ] {
            let case = format!("lost {} recovery {recovery_entry}", listed.is_some());
            let vault = memory_vault(crate::store::StoreKind::Keychain);
            let (executor, scid) = holder_with_record(&vault, listed, recovery_entry);
            let (address, mut rx, mut reply, window, first) = opened();
            let ((), screens) = tokio::join!(
                rotate_master_on(&executor, &vault, &address, &mut rx, &mut reply),
                async {
                    let mut shown = vec![first.await.unwrap().unwrap()];
                    shown.push(
                        window
                            .step(StepInput::TwelveWords {
                                words: phrase_of(41).into(),
                            })
                            .await,
                    );
                    shown
                }
            );
            let Screen::MasterRotated { index: 1, note, .. } = &screens[1] else {
                panic!("{case}: {:?}", screens[1]);
            };
            let note = note.as_deref().unwrap_or_default();
            assert_eq!(note.contains(NOT_HANDED_OVER), stopped, "{case}: {note}");
            assert!(!note.contains("after its next change"), "{case}: {note}");
            let written = executor.rpc().rpc().called("identity.recordPut").len();
            assert_eq!(written == 0, stopped, "{case}");
            // Stopped at the record, the hand-over pushed to no one; else `d1` was sent the key.
            let pushed = executor.rpc().rpc().called("identity.inboxPut").len();
            assert_eq!(pushed == 0, stopped, "{case}");
            assert_eq!(vault.master_index(&scid).unwrap(), Some(1), "{case}");
        }
        let busy = handed_over(&[], &Err(ClientError::RecordBusy), false).unwrap();
        assert!(busy.contains("after its next change"), "{busy}");
    }
}
