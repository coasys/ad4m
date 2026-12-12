//! Make, restore and rotate the master key on the phone, with no computer: the step machines the
//! phone's identity screens run, over `ViaStore` (the identity store's HTTPS) and the phone's
//! vault. The steps themselves are `ad4m-identity-steps`, the crate the desktop's custody service
//! runs too, so both say the same things and take the same decisions.
//!
//! - **Make** ([`PhoneIdentity::start_make`]): [`PhoneScreen::ShowWords`] →
//!   [`PhoneInput::WordsWritten`] → [`PhoneScreen::ConfirmWords`] → [`PhoneInput::ConfirmWords`]
//!   → [`PhoneScreen::NameDevice`] → [`PhoneInput::NameDevice`] → [`PhoneScreen::IdentityReady`].
//! - **Restore** ([`PhoneIdentity::start_restore`]): [`PhoneScreen::EnterWords`] →
//!   [`PhoneInput::TwelveWords`] → [`PhoneScreen::RestoreDevices`] → [`PhoneInput::LockOut`] →
//!   [`PhoneScreen::Restored`]. A revoke the store refuses after the rotation is published shows
//!   [`PhoneScreen::RotatedNotRevoked`]; [`PhoneInput::TryAgain`] publishes it again.
//! - **Rotate the master key** ([`PhoneIdentity::start_rotate`]): [`PhoneScreen::EnterWords`] →
//!   [`PhoneInput::TwelveWords`] → [`PhoneScreen::MasterRotated`].
//!
//! A flow runs on a thread of its own (a restore's `RestoreFlow` borrows its executor and vault
//! for the whole conversation), and the app talks to it through [`IdentitySteps`]: [`IdentitySteps::next`]
//! answers the first screen, [`IdentitySteps::step`] answers each input with exactly one screen,
//! or an error. [`PhoneKeyError::WrongInput`] is the one error that leaves the flow where it was;
//! every other error ends it.
//!
//! **The words.** The 12 words a make shows exist in this crate's memory only, in types that zero
//! their bytes when they drop: they cross to the app once, in [`PhoneScreen::ShowWords`], to be
//! written down (until the app reads that screen
//! they wait where a cancel or the flow's end wipes them). They are wiped once two of them are typed back right, and when the flow ends
//! any other way (cancelled, an error, the handle dropped). Typed words are moved into a
//! zeroizing string the moment they arrive and wiped when the step that read them is done; a
//! restore keeps them for its enrolment's retry, until the flow ends. The app's own copies (the
//! strings on screen, the text field) are the app's: it shows them with the window marked secure
//! (`DeviceKeyPlugin.setSecure`), never puts them on the clipboard, and drops them with the screen.
//!
//! **The master key** goes into the phone's vault behind the biometric prompt, under the same
//! rule as [`PhoneIdentity::take_master`]: not in software-only protection unless the person
//! agreed (`allow_weak_protection`). That is checked before the words are made or asked for.
//!
//! **An identity not published.** A make keeps master #0 and the co-signed incept in the vault
//! before it publishes; a publish that does not land (offline, the store busy) leaves the incept
//! pending. [`PhoneScreen::MakeStopped`] says so, and [`PhoneInput::TryAgain`] publishes it again
//! with the same words. Once the flow is gone, [`PhoneIdentity::finish_pending`] publishes it
//! without them, and [`PhoneIdentity::start_make`] does so before it makes anything new: its
//! first screen says the identity is not published, and the publish runs on its try again, with
//! the flow there to be cancelled.
//!
//! **One log per phone key.** The store takes a device key into one log, so:
//!
//! - Every publish that puts the phone's key into a log (a fresh make, a pending make, a restore's
//!   rotation, the revoke's retry, the enrolment) holds the vault's publish gate, from the last check
//!   of what the phone has joined to the key file's record. It is never held while a screen waits.
//! - From a restore's last check until its flow ends, the phone's key is promised to it: no new
//!   make, restore, claim or pending publish starts.
//! - A restore that rotates gives up a make this phone never published: it is dropped before the
//!   rotation is published, in the save that keeps the restore's choice, so a restart cannot
//!   publish it. A save that fails stops the restore with nothing published.
//! - With the master-key file lost nothing says what was chosen here, so a restore asks for the
//!   words before it refuses a log that lists the phone's key, and goes on only when they name that
//!   log and it has not removed the key.

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{channel, Receiver, RecvTimeoutError, Sender};
use std::sync::{Arc, Mutex, MutexGuard};
use std::time::Duration;

use ad4m_identity_client::flows::create::Created;
use ad4m_identity_client::flows::master;
use ad4m_identity_client::flows::restore::{Enrolled, RestoreFlow};
use ad4m_identity_client::flows::rotate::Rotated;
use ad4m_identity_client::{ClientError, OsRandom, SystemClock, Vault, VaultError};
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster};
use ad4m_identity_core::words::{self, Words};
use ad4m_identity_core::{did_of, scid_of, Event, Op};
use ad4m_identity_steps::{
    enrol_again, finish_restore, handed_over, joined, key_ids, listed, lock_out_of, record_note,
    recover_lost_epoch, revoke_again, rotate_with_words, words_refused, MakeWords, PublishError,
    RestoreDevice, NOT_THESE_WORDS, WRONG_CONFIRM,
};
use futures_executor::block_on;
use zeroize::Zeroizing;

use crate::identity::{
    kind_name, log_of, phone_error, rejoin_among, rpc, vault_error, Executor, Parts, PhoneIdentity,
    REMOVED,
};
use crate::vault::PhoneVault;
use crate::{DevicePublic, PhoneKeyError};

/// What a hand-over note says about a push that did not reach a device yet. The push stays listed
/// and goes again after a later take, answer or revoke, but no screen offers to send it by itself
/// ([`PhoneIdentity::retry_master_pushes`] does, and none calls it), so the note promises no time
/// and says what the person can rely on: what those devices cannot do.
const AGAIN: &str = "Until they get it, they can't add or remove devices.";

/// How long a flow waits for the person's next input before it ends, and wipes what it holds.
/// Long enough to write 12 words down by hand.
const IDLE: Duration = Duration::from_secs(30 * 60);

/// The name a phone gets when the person gives none.
const DEFAULT_NAME: &str = "Phone";

/// One device on a restore's lock-out list.
#[derive(Clone, Debug, PartialEq, Eq, uniffi::Record)]
pub struct RestoreDeviceView {
    pub key_id: String,
    /// The record's name; `None` when the record does not name it or could not be read.
    pub name: Option<String>,
    /// `phone-app`, `desktop-app`, `server`, …; `None` when the record does not say.
    pub kind: Option<String>,
    /// Ticked by default: apps, and a device the record does not name.
    pub lock_out: bool,
}

/// What the phone's identity screen shows next.
#[derive(Clone, PartialEq, Eq, uniffi::Enum)]
pub enum PhoneScreen {
    /// The 12 new words, to write down on paper. Shown once: the app marks the window secure
    /// while they are on screen, and drops its copy when it leaves this screen.
    ShowWords { words: Vec<String> },
    /// Two of the words, asked back at `positions` (counted from 1, the smaller first). `error`
    /// when the last answer did not match: the same places are asked again.
    ConfirmWords {
        positions: Vec<u32>,
        error: Option<String>,
    },
    /// The words are confirmed and wiped: the person names this phone (empty for "Phone").
    NameDevice,
    /// Type the 12 words. `purpose`: `restore` or `rotate`. `error` says why the last ones were
    /// refused, naming a word only by its place (`position`, counted from 1).
    EnterWords {
        purpose: String,
        error: Option<String>,
        position: Option<u32>,
    },
    /// The identity the words make and its devices, those to lock out ticked. `note` when the
    /// device list could not be read (devices show by key id).
    RestoreDevices {
        did: String,
        devices: Vec<RestoreDeviceView>,
        note: Option<String>,
    },
    /// The identity is made and published; this phone is `key_id` in its log and keeps master
    /// #0. `note`: a step after the publish that did not pass (the device list).
    IdentityReady {
        did: String,
        key_id: String,
        note: Option<String>,
    },
    /// The make stopped before the identity was published: `reason` says why. `pending`: the
    /// phone already keeps master #0 and the identity, which [`PhoneInput::TryAgain`] (or, once
    /// the flow is gone, [`PhoneIdentity::finish_pending`]) publishes; otherwise TryAgain makes
    /// it from the same words.
    MakeStopped {
        did: Option<String>,
        reason: String,
        pending: bool,
    },
    /// Restored: this phone is `key_id`, named `name`, keeps the new master key, and the devices
    /// `revoked` are locked out. `note`: what the hand-over left undone.
    Restored {
        did: String,
        name: String,
        key_id: String,
        revoked: Vec<String>,
        note: Option<String>,
    },
    /// The restore's rotation is published (the identity is restored, `revoked` locked out) and
    /// this phone is not in the log yet: `reason`. [`PhoneInput::TryAgain`] joins it again
    /// without the words being typed again.
    RestoreNotLinked {
        did: String,
        revoked: Vec<String>,
        reason: String,
    },
    /// The restore's rotation is published (master `index` is current, the identity restored) and
    /// the lock-out's revoke is not: the devices `key_ids` are not locked out yet, and this phone
    /// is not in the log. `names` are the record's names of `key_ids`, in order (`None` where it
    /// names none). `reason` is why. [`PhoneInput::TryAgain`] publishes only the revoke, from now,
    /// then joins this phone, without the words being typed again.
    RotatedNotRevoked {
        index: u32,
        key_ids: Vec<String>,
        names: Vec<Option<String>>,
        reason: String,
    },
    /// The master key is rotated; this phone keeps master `index`.
    MasterRotated {
        index: u32,
        revoked: Vec<String>,
        note: Option<String>,
    },
    /// Master `index` is current and this phone could not keep it: `reason`. The rotation stands.
    /// [`PhoneInput::TryAgain`] asks for the words again, to rotate it once more and keep that.
    MasterNotKept {
        index: u32,
        revoked: Vec<String>,
        reason: String,
        note: Option<String>,
    },
}

/// Never the words: a screen logged or in a crash report shows how many, not which.
impl std::fmt::Debug for PhoneScreen {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            PhoneScreen::ShowWords { words } => f
                .debug_struct("ShowWords")
                .field("words", &format_args!("<{} redacted>", words.len()))
                .finish(),
            PhoneScreen::ConfirmWords { positions, error } => f
                .debug_struct("ConfirmWords")
                .field("positions", positions)
                .field("error", error)
                .finish(),
            PhoneScreen::NameDevice => f.write_str("NameDevice"),
            PhoneScreen::EnterWords {
                purpose,
                error,
                position,
            } => f
                .debug_struct("EnterWords")
                .field("purpose", purpose)
                .field("error", error)
                .field("position", position)
                .finish(),
            PhoneScreen::RestoreDevices { did, devices, note } => f
                .debug_struct("RestoreDevices")
                .field("did", did)
                .field("devices", devices)
                .field("note", note)
                .finish(),
            PhoneScreen::IdentityReady { did, key_id, note } => f
                .debug_struct("IdentityReady")
                .field("did", did)
                .field("key_id", key_id)
                .field("note", note)
                .finish(),
            PhoneScreen::MakeStopped {
                did,
                reason,
                pending,
            } => f
                .debug_struct("MakeStopped")
                .field("did", did)
                .field("reason", reason)
                .field("pending", pending)
                .finish(),
            PhoneScreen::Restored {
                did,
                name,
                key_id,
                revoked,
                note,
            } => f
                .debug_struct("Restored")
                .field("did", did)
                .field("name", name)
                .field("key_id", key_id)
                .field("revoked", revoked)
                .field("note", note)
                .finish(),
            PhoneScreen::RestoreNotLinked {
                did,
                revoked,
                reason,
            } => f
                .debug_struct("RestoreNotLinked")
                .field("did", did)
                .field("revoked", revoked)
                .field("reason", reason)
                .finish(),
            PhoneScreen::RotatedNotRevoked {
                index,
                key_ids,
                names,
                reason,
            } => f
                .debug_struct("RotatedNotRevoked")
                .field("index", index)
                .field("key_ids", key_ids)
                .field("names", names)
                .field("reason", reason)
                .finish(),
            PhoneScreen::MasterRotated {
                index,
                revoked,
                note,
            } => f
                .debug_struct("MasterRotated")
                .field("index", index)
                .field("revoked", revoked)
                .field("note", note)
                .finish(),
            PhoneScreen::MasterNotKept {
                index,
                revoked,
                reason,
                note,
            } => f
                .debug_struct("MasterNotKept")
                .field("index", index)
                .field("revoked", revoked)
                .field("reason", reason)
                .field("note", note)
                .finish(),
        }
    }
}

/// The person's answer to a screen.
#[derive(Clone, PartialEq, Eq, uniffi::Enum)]
pub enum PhoneInput {
    /// To [`PhoneScreen::ShowWords`]: the words are written down.
    WordsWritten,
    /// To [`PhoneScreen::ConfirmWords`]: the words at the two places asked, in their order.
    ConfirmWords { first: String, second: String },
    /// To [`PhoneScreen::NameDevice`]: this phone's name in the device list.
    NameDevice { name: Option<String> },
    /// To [`PhoneScreen::EnterWords`]: the 12 words, separated by spaces.
    TwelveWords { words: String },
    /// To [`PhoneScreen::RestoreDevices`]: the key ids to lock out (each one listed), and this
    /// phone's name.
    LockOut {
        key_ids: Vec<String>,
        name: Option<String>,
    },
    /// To [`PhoneScreen::MakeStopped`], [`PhoneScreen::RotatedNotRevoked`],
    /// [`PhoneScreen::RestoreNotLinked`] and [`PhoneScreen::MasterNotKept`].
    TryAgain,
}

/// Never the words: an input logged or in a crash report must not carry them.
impl std::fmt::Debug for PhoneInput {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            PhoneInput::WordsWritten => "WordsWritten",
            PhoneInput::ConfirmWords { .. } => "ConfirmWords",
            PhoneInput::NameDevice { .. } => "NameDevice",
            PhoneInput::TwelveWords { .. } => "TwelveWords",
            PhoneInput::LockOut { .. } => "LockOut",
            PhoneInput::TryAgain => "TryAgain",
        })
    }
}

/// An input on its way to the flow's thread: words already in zeroizing strings.
enum Command {
    WordsWritten,
    ConfirmWords([Zeroizing<String>; 2]),
    NameDevice(Option<String>),
    TwelveWords(Zeroizing<String>),
    LockOut(Vec<String>, Option<String>),
    TryAgain,
}

impl From<PhoneInput> for Command {
    fn from(input: PhoneInput) -> Self {
        match input {
            PhoneInput::WordsWritten => Command::WordsWritten,
            PhoneInput::ConfirmWords { first, second } => {
                Command::ConfirmWords([Zeroizing::new(first), Zeroizing::new(second)])
            }
            PhoneInput::NameDevice { name } => Command::NameDevice(name),
            PhoneInput::TwelveWords { words } => Command::TwelveWords(Zeroizing::new(words)),
            PhoneInput::LockOut { key_ids, name } => Command::LockOut(key_ids, name),
            PhoneInput::TryAgain => Command::TryAgain,
        }
    }
}

type Answer = Result<PhoneScreen, PhoneKeyError>;

/// One make, restore or rotation the phone runs.
#[derive(uniffi::Object)]
pub struct IdentitySteps {
    screens: Mutex<Receiver<Queued>>,
    unread: Unread,
    inputs: Mutex<Option<Sender<Command>>>,
    cancelled: Arc<AtomicBool>,
    /// Set when the flow's thread is done — before its last screen or error is sent, so an app
    /// that reads that answer sees [`IdentitySteps::ended`] true.
    ended: Arc<AtomicBool>,
}

/// What the flow's thread queues for the app.
enum Queued {
    Answer(Answer),
    /// [`PhoneScreen::ShowWords`]: its words wait in [`Unread`], not in the queue.
    ShowWords,
}

/// A new identity's words between the flow showing them and the app reading them: wiped when the
/// flow is cancelled or ends with them unread.
type Unread = Arc<Mutex<Option<Zeroizing<Vec<String>>>>>;

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Sets the flag when the flow's thread exits, whatever way it went (an unwind too).
struct SetOnDrop(Arc<AtomicBool>);

impl Drop for SetOnDrop {
    fn drop(&mut self) {
        self.0.store(true, Ordering::SeqCst);
    }
}

#[derive(Clone, Copy)]
enum Kind {
    Make,
    Restore,
    Rotate,
}

impl IdentitySteps {
    fn start(
        kind: Kind,
        allow_weak_protection: bool,
        parts: Parts,
        vault: Arc<PhoneVault>,
    ) -> Result<Arc<IdentitySteps>, PhoneKeyError> {
        let (screen_tx, screen_rx) = channel();
        let unread = Unread::default();
        let to_show = unread.clone();
        let (input_tx, input_rx) = channel();
        let cancelled = Arc::new(AtomicBool::new(false));
        let ended = Arc::new(AtomicBool::new(false));
        let flag = cancelled.clone();
        let done = ended.clone();
        std::thread::Builder::new()
            .name("phone-identity-steps".into())
            .spawn(move || {
                let _ended = SetOnDrop(done.clone());
                // The person's answer is this flow's, from its first step to its last seal.
                let allowed = allow_weak_protection.then(|| vault.allow_weak_protection());
                let talk = Talk {
                    screens: &screen_tx,
                    unread: &to_show,
                    inputs: &input_rx,
                    cancelled: &flag,
                };
                let last = run(kind, &parts, &vault, &talk);
                drop(allowed);
                // Words the app never read go with the flow.
                lock(&to_show).take();
                // Everything the flow held (the words, a seed, an unlocked key) is dropped by
                // now: `run` returned. Ended first, so the app reading the last answer sees it.
                done.store(true, Ordering::SeqCst);
                let _ = screen_tx.send(Queued::Answer(last));
            })
            .map_err(|e| PhoneKeyError::Io {
                reason: format!("the identity steps' thread did not start: {e}"),
            })?;
        Ok(Arc::new(IdentitySteps {
            screens: Mutex::new(screen_rx),
            unread,
            inputs: Mutex::new(Some(input_tx)),
            cancelled,
            ended,
        }))
    }

    fn over() -> PhoneKeyError {
        PhoneKeyError::Ended {
            reason: "This step has ended. Start again.".into(),
        }
    }

    /// The flow's next answer, as the app gets it.
    fn receive(&self, screens: &Receiver<Queued>) -> Answer {
        loop {
            match screens.recv() {
                Ok(Queued::Answer(answer)) => return answer,
                Ok(Queued::ShowWords) => {
                    if let Some(mut words) = lock(&self.unread).take() {
                        return Ok(PhoneScreen::ShowWords {
                            words: std::mem::take(&mut *words),
                        });
                    }
                    // Wiped: the flow was cancelled or is over. What it ended with follows.
                }
                Err(_) => return Err(Self::over()),
            }
        }
    }
}

#[uniffi::export]
impl IdentitySteps {
    /// The flow's first screen; blocks until it is there (a make and a restore first ask the
    /// store whether this phone is already in an identity). After the flow ends, `Ended`.
    pub fn next(&self) -> Result<PhoneScreen, PhoneKeyError> {
        let screens = lock(&self.screens);
        self.receive(&screens)
    }

    /// Answers the screen shown with `input`, and blocks until the next screen. `WrongInput`
    /// when the input does not answer the screen shown: the flow stays where it was. Any other
    /// error ends the flow.
    pub fn step(&self, input: PhoneInput) -> Result<PhoneScreen, PhoneKeyError> {
        let command = Command::from(input);
        let screens = lock(&self.screens);
        let sent = lock(&self.inputs)
            .as_ref()
            .is_some_and(|inputs| inputs.send(command).is_ok());
        if !sent {
            return Err(Self::over());
        }
        self.receive(&screens)
    }

    /// Stops the flow: a wait for input ends now, a request to the store at its next try, and
    /// the words, the seed and anything unlocked are wiped as the thread ends. Words the app has
    /// not read yet are wiped now and not delivered. An identity the make kept and did not
    /// publish stays pending ([`PhoneIdentity::finish_pending`]).
    pub fn cancel(&self) {
        self.cancelled.store(true, Ordering::SeqCst);
        lock(&self.unread).take();
        lock(&self.inputs).take();
    }

    /// Whether the flow's thread is done — finished, failed or cancelled.
    pub fn ended(&self) -> bool {
        self.ended.load(Ordering::SeqCst)
    }
}

impl Drop for IdentitySteps {
    /// The app dropped its handle: the thread ends at its next wait and wipes what it holds.
    fn drop(&mut self) {
        self.cancel();
    }
}

/// The flow's side of the conversation.
struct Talk<'t> {
    screens: &'t Sender<Queued>,
    unread: &'t Unread,
    inputs: &'t Receiver<Command>,
    cancelled: &'t Arc<AtomicBool>,
}

impl Talk<'_> {
    fn show(&self, screen: PhoneScreen) {
        let _ = self.screens.send(Queued::Answer(Ok(screen)));
    }

    /// Shows a new identity's words. They are kept to be wiped until the app reads them, and not
    /// kept at all once the flow is cancelled.
    fn show_words(&self, words: Zeroizing<Vec<String>>) {
        {
            // Decided under the lock a cancel wipes under.
            let mut unread = lock(self.unread);
            if !self.was_cancelled() {
                *unread = Some(words);
            }
        }
        let _ = self.screens.send(Queued::ShowWords);
    }

    fn wrong(&self) {
        let _ = self
            .screens
            .send(Queued::Answer(Err(PhoneKeyError::WrongInput)));
    }

    /// Waits for [`PhoneInput::TryAgain`]; any other input is answered a wrong input.
    fn try_again(&self) -> Result<(), PhoneKeyError> {
        loop {
            match self.input()? {
                Command::TryAgain => return Ok(()),
                _ => self.wrong(),
            }
        }
    }

    /// The next input: `Cancelled` when the app cancelled or dropped the flow, `Ended` after
    /// [`IDLE`] with none.
    fn input(&self) -> Result<Command, PhoneKeyError> {
        let command = match self.inputs.recv_timeout(IDLE) {
            Ok(command) => command,
            Err(RecvTimeoutError::Timeout) => {
                return Err(PhoneKeyError::Ended {
                    reason: "Nothing was entered for 30 minutes. Start again.".into(),
                })
            }
            Err(RecvTimeoutError::Disconnected) => return Err(PhoneKeyError::Cancelled),
        };
        if self.cancelled.load(Ordering::SeqCst) {
            return Err(PhoneKeyError::Cancelled);
        }
        Ok(command)
    }

    /// `Cancelled` once the app cancelled: checked before each step that talks to the store.
    fn check(&self) -> Result<(), PhoneKeyError> {
        if self.cancelled.load(Ordering::SeqCst) {
            return Err(PhoneKeyError::Cancelled);
        }
        Ok(())
    }

    fn was_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::SeqCst)
    }
}

fn run(kind: Kind, parts: &Parts, vault: &PhoneVault, talk: &Talk<'_>) -> Answer {
    // The app's cancel reaches the transport too: a request to the store stops at its next try.
    let exec = parts.executor(Some(talk.cancelled.clone()))?;
    match kind {
        Kind::Make => make(parts, vault, &exec, talk),
        Kind::Restore => restore(parts, vault, &exec, talk),
        Kind::Rotate => rotate(parts, vault, &exec, talk),
    }
}

/// This phone's entry in the record: a phone app, which runs no executor, holding the master key
/// (a make's and a restore's hand-over set the index and the vault, and sign this phone's holder
/// fact: `ViaStore` signs it with the device key, as an executor does for its custody service).
pub(crate) fn this_phone(name: Option<String>) -> DeviceEntry {
    DeviceEntry {
        name: name
            .map(|n| n.trim().to_string())
            .filter(|n| !n.is_empty())
            .unwrap_or_else(|| DEFAULT_NAME.into()),
        kind: DeviceKind::PhoneApp,
        place: None,
        address: None,
        runs_executor: false,
        holds_master: HoldsMaster::Yes,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

/// Why a step that published left this part undone, in a sentence the person reads. Never says
/// nothing changed: the publish stands.
fn after_publish(e: ClientError) -> String {
    match e {
        ClientError::NotTheseWords(_) => "This recovery phrase doesn't match your identity.".into(),
        ClientError::LogBusy => "Another device kept changing your key log.".into(),
        // [`phone_error`]'s sentences for these say nothing was signed.
        ClientError::ServedLog { .. } | ClientError::LogBehind { .. } => {
            "This phone got an old copy of your key log.".into()
        }
        ClientError::ForkedLog { .. } => {
            "Your key log doesn't match the one this phone saw before.".into()
        }
        // The store's answers (a store behind or a fork included) say nothing was signed or
        // changed, which is the state before a publish.
        ClientError::Rpc(e) => match phone_error(ClientError::Rpc(e)) {
            PhoneKeyError::Refused { reason }
            | PhoneKeyError::Unavailable { reason }
            | PhoneKeyError::Ended { reason } => without_denial(&reason),
            other => without_denial(&other.to_string()),
        },
        e => phone_error(e).to_string(),
    }
}

/// `text` without the sentences that say nothing was signed, sent or changed: they hold before a
/// publish only.
fn without_denial(text: &str) -> String {
    text.split_inclusive(". ")
        .filter(|part| !part.trim_start().starts_with("Nothing "))
        .collect::<String>()
        .trim_end()
        .to_string()
}

/// Whether the same request may be answered another time: the store did not answer, was busy, or
/// served a copy of the log older than one this phone has seen.
fn may_pass(e: &ClientError) -> bool {
    match e {
        ClientError::Rpc(e) => e.code >= 500 || e.code == 429,
        ClientError::ServedLog { .. } | ClientError::LogBehind { .. } => true,
        _ => false,
    }
}

/// `text` ending in a full stop: an error's text is a sentence of its own or a fragment.
fn sentence(text: String) -> String {
    if text.ends_with('.') {
        text
    } else {
        format!("{text}.")
    }
}

/// The kept incept that lists `device_key`: an identity this phone made and has not published.
fn own_pending(vault: &PhoneVault, device_key: &str) -> Result<Option<Event>, VaultError> {
    Ok(vault.pending_incepts()?.into_iter().find(|incept| {
        matches!(&incept.op, Op::Incept { add, .. } if add.iter().any(|d| d.sign == device_key))
    }))
}

/// Publishes an identity this phone made and has not published yet, and records it in the key
/// file, both under the publish gate. `None` when there is none.
/// `Refused` when one is pending while a restore holds this phone's key. An incept kept for a key
/// that speaks for another identity now can never be published, and is dropped. No prompt: the
/// incept is signed already.
pub(crate) fn finish_pending(
    parts: &Parts,
    vault: &PhoneVault,
    exec: &Executor,
) -> Result<Option<Created>, PhoneKeyError> {
    let publishing = block_on(vault.publishing().hold());
    let Some(keys) = parts.keys.status().keys else {
        return Err(PhoneKeyError::NoKeys);
    };
    if pending_did(vault, &keys.sign)?.is_some() {
        parts.keys.check_key_not_promised()?;
    }
    match block_on(publishing.finish(exec, vault)) {
        Ok(Some(created)) => {
            parts.keys.record_identity(
                &created.scid,
                Some(created.head.seq),
                &parts.store_url(),
            )?;
            Ok(Some(created))
        }
        Ok(None) => Ok(None),
        Err(PublishError::Refused(refused)) => Err(PhoneKeyError::Refused {
            reason: refused.message,
        }),
        Err(PublishError::Failed(e)) => Err(phone_error(e)),
    }
}

/// The did of the identity this phone made and is still to publish; `None` when there is none.
pub(crate) fn pending_did(
    vault: &PhoneVault,
    device_key: &str,
) -> Result<Option<String>, PhoneKeyError> {
    Ok(own_pending(vault, device_key)
        .map_err(vault_error)?
        .map(|incept| did_of(&incept.scid)))
}

/// Why a phone makes and restores nothing: some log already lists its key, and it is not one the
/// person set up here.
const KEY_IN_ANOTHER: &str = "This phone's key is already in an identity you didn't set up on \
                              this phone, so it can't make or restore one.";

/// The key file names no identity and no claim waits.
fn not_linked_here(parts: &Parts) -> Result<DevicePublic, PhoneKeyError> {
    let status = parts.keys.status();
    let Some(keys) = status.keys else {
        return Err(PhoneKeyError::NoKeys);
    };
    if let Some(member) = status.identity {
        return Err(PhoneKeyError::AlreadyJoined { did: member.did });
    }
    if let Some(pending) = status.pending {
        return Err(PhoneKeyError::Refused {
            reason: format!(
                "This phone is already being linked to {}. Finish or cancel that first.",
                pending.did
            ),
        });
    }
    Ok(keys)
}

/// A phone of no identity: the key file names none, no claim waits, no identity the person chose
/// here lists this phone's key, and the key may go into `own` ([`may_join`]). A chosen one that
/// lists it is recorded as this phone's ([`rejoin`]) before it is refused: a make or a restore
/// that published and stopped before the key file recorded it. One whose log lists the key as
/// revoked refuses as [`rejoin`] does. A log the person did not choose is never recorded. A
/// store that does not answer refuses here too, before any word.
fn no_identity_yet(
    parts: &Parts,
    chosen: Vec<String>,
    exec: &Executor,
    own: Option<&str>,
) -> Result<(), PhoneKeyError> {
    not_linked_here(parts)?;
    if let Some(did) = rejoin_among(parts, chosen, exec)? {
        return Err(PhoneKeyError::AlreadyJoined { did });
    }
    may_join(parts, exec, own)
}

/// Whether this phone's key may go into `own`, the identity this step publishes it into or the
/// typed words name (`None`: a new one). The store takes a key into one log only, so another log
/// that lists it refuses ([`KEY_IN_ANOTHER`]): a make would fail at its publish, after the words,
/// and a restore at this phone's enrolment, after the rotation. So does `own`'s when it lists the
/// key as revoked or unlinked ([`REMOVED`]). The store's key index never says which identity is
/// this phone's; `own` does.
fn may_join(parts: &Parts, exec: &Executor, own: Option<&str>) -> Result<(), PhoneKeyError> {
    let keys = not_linked_here(parts)?;
    let Some(owner) = block_on(exec.key_owner(&keys.sign)).map_err(rpc)? else {
        return Ok(());
    };
    if Some(owner.did.as_str()) != own {
        return Err(PhoneKeyError::Refused {
            reason: KEY_IN_ANOTHER.into(),
        });
    }
    let (_, chain) = log_of(exec, &owner.did)?;
    let state = chain.state();
    if state
        .key_id_of(&keys.sign)
        .is_some_and(|id| !state.key_valid_at(id, chain.head().seq))
    {
        return Err(PhoneKeyError::Refused {
            reason: REMOVED.into(),
        });
    }
    Ok(())
}

// ─── make ────────────────────────────────────────────────────────────────────────

/// An identity made before and not published is finished before another is made: making another
/// would leave master #0 of the first kept for an identity nobody can see. Publishing it waits for
/// the person on [`PhoneScreen::MakeStopped`], with the flow there to be cancelled; a cancel
/// leaves it pending.
/// `None` when there is none to publish.
fn publish_made_before(
    parts: &Parts,
    vault: &PhoneVault,
    exec: &Executor,
    talk: &Talk<'_>,
) -> Result<Option<PhoneScreen>, PhoneKeyError> {
    let Some(keys) = parts.keys.status().keys else {
        return Err(PhoneKeyError::NoKeys);
    };
    let Some(did) = pending_did(vault, &keys.sign)? else {
        return Ok(None);
    };
    let mut reason = String::from("An identity you made on this phone isn't published yet.");
    loop {
        talk.show(PhoneScreen::MakeStopped {
            did: Some(did.clone()),
            reason,
            pending: true,
        });
        talk.try_again()?;
        talk.check()?;
        match finish_pending(parts, vault, exec) {
            Ok(Some(created)) => {
                return Ok(Some(published_earlier(created.did, created.device_key_id)))
            }
            // Nothing left to publish: the app may have published it while this screen was open.
            Ok(None) => {
                return match not_linked_here(parts) {
                    Ok(_) => Ok(None),
                    Err(e) => ready_if_made(e, Some(&did)).map(Some),
                };
            }
            Err(e @ PhoneKeyError::Refused { .. }) => return Err(e),
            Err(PhoneKeyError::Cancelled) if talk.was_cancelled() => {
                return Err(PhoneKeyError::Cancelled)
            }
            Err(e) => reason = sentence(format!("Couldn't publish your identity: {e}")),
        }
    }
}

fn published_earlier(did: String, key_id: String) -> PhoneScreen {
    PhoneScreen::IdentityReady {
        did,
        key_id,
        note: Some("Your identity created earlier on this phone is now published.".into()),
    }
}

/// What a make ends with when it finds the phone already in an identity: success when that is the
/// one its retry screen named (`made`), published meanwhile by the app; else the error as it is.
fn ready_if_made(e: PhoneKeyError, made: Option<&str>) -> Answer {
    match e {
        // A new identity's incept gives its first device the id `d1`.
        PhoneKeyError::AlreadyJoined { did } if made == Some(did.as_str()) => {
            Ok(published_earlier(did, "d1".into()))
        }
        e => Err(e),
    }
}

/// One try of a make's publish, under the publish gate the caller holds: nothing else has put the
/// phone's key into a log, or may be about to, and then the flow's publish. An incept an earlier
/// try kept is this make's own, so a log the store already holds of it does not count against it
/// (a publish whose answer was lost).
fn publish_new(
    parts: &Parts,
    vault: &PhoneVault,
    exec: &Executor,
    flow: &mut MakeWords,
    entry: DeviceEntry,
) -> Result<Created, PhoneKeyError> {
    parts.keys.check_key_not_promised()?;
    let keys = not_linked_here(parts)?;
    let own = pending_did(vault, &keys.sign)?;
    let mut chosen = vault.chosen().map_err(vault_error)?;
    chosen.retain(|scid| own.as_deref() != Some(did_of(scid).as_str()));
    no_identity_yet(parts, chosen, exec, own.as_deref())?;
    block_on(flow.finish(exec, vault, entry, &SystemClock, &OsRandom)).map_err(|e| match e {
        ClientError::HasIdentity(did) => PhoneKeyError::AlreadyJoined { did },
        e => phone_error(e),
    })
}

fn make(parts: &Parts, vault: &PhoneVault, exec: &Executor, talk: &Talk<'_>) -> Answer {
    if let Some(ready) = publish_made_before(parts, vault, exec, talk)? {
        return Ok(ready);
    }
    no_identity_yet(parts, vault.chosen().map_err(vault_error)?, exec, None)?;
    let mut flow = MakeWords::start(&OsRandom);
    let shown = flow.words().ok_or_else(|| PhoneKeyError::Refused {
        reason: "Couldn't show your recovery phrase. Start again.".into(),
    })?;
    talk.show_words(Zeroizing::new(shown.expose().clone()));
    drop(shown);
    loop {
        match talk.input()? {
            Command::WordsWritten => break,
            _ => talk.wrong(),
        }
    }
    let positions = flow.words_written(&OsRandom).map_err(phone_error)?;
    let positions: Vec<u32> = positions.iter().map(|p| *p as u32).collect();
    talk.show(PhoneScreen::ConfirmWords {
        positions: positions.clone(),
        error: None,
    });
    loop {
        match talk.input()? {
            Command::ConfirmWords(answers) => {
                match flow.confirm([answers[0].as_str(), answers[1].as_str()]) {
                    Ok(()) => break,
                    Err(ClientError::WrongWords) => talk.show(PhoneScreen::ConfirmWords {
                        positions: positions.clone(),
                        error: Some(WRONG_CONFIRM.into()),
                    }),
                    Err(e) => return Err(phone_error(e)),
                }
            }
            _ => talk.wrong(),
        }
    }
    // The words are wiped; the seed stays for the tries below until the flow ends.
    talk.show(PhoneScreen::NameDevice);
    let name = loop {
        match talk.input()? {
            Command::NameDevice(name) => break name,
            _ => talk.wrong(),
        }
    };
    let entry = this_phone(name);
    // The identity the retry screen named.
    let mut shown: Option<String> = None;
    loop {
        talk.check()?;
        // Held to the key file's record of it, and let go before the person is waited for.
        let publishing = block_on(vault.publishing().hold());
        talk.check()?;
        match publish_new(parts, vault, exec, &mut flow, entry.clone()) {
            Ok(created) => {
                parts.keys.record_identity(
                    &created.scid,
                    Some(created.head.seq),
                    &parts.store_url(),
                )?;
                let note = match created.record {
                    Some(Err(e)) => {
                        log::warn!("phone: the record was not written after the make: {e}");
                        Some("Your device list shows this phone after its next change.".into())
                    }
                    _ => None,
                };
                return Ok(PhoneScreen::IdentityReady {
                    did: created.did,
                    key_id: created.device_key_id,
                    note,
                });
            }
            Err(e @ PhoneKeyError::AlreadyJoined { .. }) => {
                return ready_if_made(e, shown.as_deref())
            }
            Err(e @ (PhoneKeyError::WeakProtection { .. } | PhoneKeyError::NoBiometrics)) => {
                return Err(e)
            }
            Err(PhoneKeyError::Cancelled) if talk.was_cancelled() => {
                return Err(PhoneKeyError::Cancelled)
            }
            Err(e) => {
                drop(publishing);
                let device_key = block_on(exec.status()).map(|s| s.device_key).map_err(rpc)?;
                let pending = pending_did(vault, &device_key)?;
                log::warn!("phone: the make stopped before its publish: {e}");
                let reason = match &pending {
                    Some(_) => sentence(format!("Couldn't publish your identity: {e}")),
                    None => sentence(format!("Couldn't create your identity: {e}")),
                };
                shown = pending.clone().or(shown);
                talk.show(PhoneScreen::MakeStopped {
                    pending: pending.is_some(),
                    did: pending,
                    reason,
                });
                talk.try_again()?;
            }
        }
    }
}

// ─── the 12 words typed ──────────────────────────────────────────────────────────

/// Asks for the 12 words until they parse, showing why the last ones did not. `first` is the
/// screen already shown. The typed text is wiped when this returns.
fn typed_words(
    talk: &Talk<'_>,
    purpose: &str,
    refused: Option<(String, Option<usize>)>,
) -> Result<(Words, Zeroizing<String>), PhoneKeyError> {
    let ask = |error: Option<(String, Option<usize>)>| {
        let (error, position) = match error {
            Some((message, position)) => (Some(message), position.map(|p| p as u32)),
            None => (None, None),
        };
        talk.show(PhoneScreen::EnterWords {
            purpose: purpose.into(),
            error,
            position,
        });
    };
    ask(refused);
    loop {
        match talk.input()? {
            Command::TwelveWords(typed) => match words::parse(&typed) {
                Ok(parsed) => return Ok((parsed, typed)),
                Err(e) => ask(Some(words_refused(&e))),
            },
            _ => talk.wrong(),
        }
    }
}

fn not_these_words() -> Option<(String, Option<usize>)> {
    Some((NOT_THESE_WORDS.to_string(), None))
}

// ─── restore ─────────────────────────────────────────────────────────────────────

/// A restore's way past a lost master-key file: [`RestoreFlow::start`] checks the log against the
/// vault before it signs anything, and a lost file answers nothing. So the words first name the
/// identity, the phone's key must be free to go into it ([`may_join`], before anything is
/// written), and they start its custody epoch again ([`recover_lost_epoch`]). `false` when the
/// words name an identity whose current master they do not make; words that name none are left to
/// the flow, which refuses them before it reads the vault.
fn recover_lost_file(
    parts: &Parts,
    vault: &PhoneVault,
    exec: &Executor,
    words: &Words,
) -> Result<bool, PhoneKeyError> {
    let key = words::master_key(&words::seed(words), 0).map_err(|e| phone_error(e.into()))?;
    let m0 = Signer::key(&key);
    let Some(owner) = block_on(exec.key_owner(&m0))
        .map_err(rpc)?
        .filter(|owner| owner.key_id == "m0")
    else {
        return Ok(true);
    };
    may_join(parts, exec, Some(&owner.did))?;
    match block_on(recover_lost_epoch(exec, vault, &owner.did, words)) {
        Ok(()) => Ok(true),
        Err(ClientError::NotTheseWords(why)) => {
            log::info!("phone: the restore's words do not make the current master key: {why}");
            Ok(false)
        }
        Err(e) => Err(phone_error(e)),
    }
}

fn restore(parts: &Parts, vault: &PhoneVault, exec: &Executor, talk: &Talk<'_>) -> Answer {
    // A lost master-key file leaves no record of what was chosen here, so a log that lists the
    // phone's key is not refused until the words have named an identity ([`may_join`]).
    let lost = match vault.chosen_for_restore().map_err(vault_error)? {
        Some(chosen) => {
            no_identity_yet(parts, chosen, exec, None)?;
            false
        }
        None => {
            not_linked_here(parts)?;
            true
        }
    };
    let clock = SystemClock;
    let random = OsRandom;
    let mut refused = None;
    let (mut flow, words) = loop {
        let (words, typed) = typed_words(talk, "restore", refused.take())?;
        talk.check()?;
        if lost && !recover_lost_file(parts, vault, exec, &words)? {
            refused = not_these_words();
            continue;
        }
        match block_on(RestoreFlow::start(exec, vault, &typed, &clock, &random)) {
            Ok(flow) => break (flow, words),
            Err(ClientError::NotTheseWords(why)) => {
                log::info!("phone: the restore's words name no identity: {why}");
                refused = not_these_words();
            }
            Err(ClientError::Words(e)) => refused = Some(words_refused(&e)),
            Err(e) => return Err(phone_error(e)),
        }
    };
    let did = flow.did().to_string();
    may_join(parts, exec, Some(&did))?;
    let devices: Vec<RestoreDevice> = listed(&flow);
    talk.show(PhoneScreen::RestoreDevices {
        did: did.clone(),
        devices: devices
            .iter()
            .map(|d| RestoreDeviceView {
                key_id: d.key_id.clone(),
                name: d.name.clone(),
                kind: d.kind.map(kind_name),
                lock_out: d.lock_out,
            })
            .collect(),
        note: record_note(&flow),
    });
    let (lock_out, name) = loop {
        match talk.input()? {
            Command::LockOut(key_ids, name) => match lock_out_of(&devices, &key_ids) {
                Some(lock_out) => break (lock_out, name),
                None => talk.wrong(),
            },
            _ => talk.wrong(),
        }
    };
    let entry = this_phone(name);
    let name = entry.name.clone();
    talk.check()?;
    // Asked again, and nothing published in between: the person was waited for since the first
    // time, and the identity this phone made earlier may be published by now. Every publish from
    // here to the phone's own enrolment holds the gate, and lets it go while the person is waited
    // for; the promise of the phone's key spans those waits too, to the end of the flow.
    let mut publishing = block_on(vault.publishing().hold());
    talk.check()?;
    let _promise = parts.keys.promise_key()?;
    // A custody folder that lost its master-key file or this identity's epoch counts it again,
    // now the words are here, before anything below writes to it.
    block_on(recover_lost_epoch(exec, vault, &did, &words)).map_err(phone_error)?;
    no_identity_yet(
        parts,
        vault.chosen().map_err(vault_error)?,
        exec,
        Some(&did),
    )?;
    // The person's choice of this identity, kept before anything of it is published: it is what
    // lets the phone find itself in it again should the key file not be written ([`rejoin`]). The
    // same save gives up an identity made here and not published ([`PhoneVault::choose`]).
    let scid = scid_of(&did).ok_or_else(|| PhoneKeyError::Refused {
        reason: format!("{did} is not a did:scid:coasys:1"),
    })?;
    vault.choose(scid).map_err(vault_error)?;
    let mut finished = block_on(finish_restore(
        &mut flow,
        exec,
        vault,
        &words,
        &lock_out,
        None,
        entry.clone(),
    ));
    // What the retry screen names, once the rotation is known to be published and the lock-out's
    // revoke is not: the new master's index, the keys to revoke and their names.
    let mut unrevoked: Option<(u32, Vec<String>, Vec<Option<String>>)> = None;
    let restored = loop {
        let reason = match finished {
            Ok(restored) => break restored,
            // The rotation is published and the lock-out's revoke is not: the flow holds the
            // pending revoke and the words, so a retry asks for nothing. The phone has no "missing
            // since" input: it revokes from now.
            Err(ClientError::RotatedNotRevoked { pending, cause }) => {
                log::warn!("phone: the restore's revoke was refused: {cause}");
                let names = pending
                    .key_ids
                    .iter()
                    .map(|id| {
                        devices
                            .iter()
                            .find(|d| d.key_id == id.as_str())
                            .and_then(|d| d.name.clone())
                    })
                    .collect();
                unrevoked = Some((pending.index, key_ids(&pending.key_ids), names));
                "The revoke was not accepted.".to_string()
            }
            Err(e) if unrevoked.is_none() => return Err(phone_error(e)),
            // A retry that did not reach the revoke (the log could not be read): the flow still
            // holds it, and ending here would leave the devices to another restore.
            Err(e) if may_pass(&e) => {
                log::warn!("phone: the restore's revoke was not tried: {e}");
                after_publish(e)
            }
            Err(e) => {
                return Err(PhoneKeyError::Refused {
                    reason: format!(
                        "Your master key was rotated, but the devices are not revoked: {} \
                         Restore with your recovery phrase again to revoke them.",
                        sentence(after_publish(e))
                    ),
                });
            }
        };
        drop(publishing);
        if let Some((index, key_ids, names)) = unrevoked.clone() {
            talk.show(PhoneScreen::RotatedNotRevoked {
                index,
                key_ids,
                names,
                reason,
            });
        }
        talk.try_again()?;
        talk.check()?;
        publishing = block_on(vault.publishing().hold());
        talk.check()?;
        finished = block_on(revoke_again(&mut flow, None, entry.clone()));
    };
    // Published from here: the identity is restored and the lock-out stands, whatever follows.
    let revoked = key_ids(&restored.revoked);
    let mut enrolled: Result<Enrolled, ClientError> = restored.enrolled;
    loop {
        match enrolled {
            Ok(enrolled) => {
                parts.keys.record_identity(scid, None, &parts.store_url())?;
                return Ok(PhoneScreen::Restored {
                    note: handed_over(&enrolled.pushes, &enrolled.record, AGAIN),
                    did,
                    name,
                    key_id: enrolled.key_id.as_str().to_string(),
                    revoked,
                });
            }
            Err(e) => {
                log::warn!("phone: restored, and this phone is not in the log yet: {e}");
                drop(publishing);
                talk.show(PhoneScreen::RestoreNotLinked {
                    did: did.clone(),
                    revoked: revoked.clone(),
                    reason: after_publish(e),
                });
            }
        }
        talk.try_again()?;
        talk.check()?;
        publishing = block_on(vault.publishing().hold());
        talk.check()?;
        // The same flow: it holds the words, which are not asked again, and refuses a second
        // rotation. The same words, checked again, recover an epoch lost since.
        enrolled = block_on(enrol_again(&flow, exec, vault, &words, entry.clone()));
    }
}

// ─── rotate the master key ───────────────────────────────────────────────────────

/// The last screen of a rotation that was published.
fn rotation_done(rotated: Rotated) -> PhoneScreen {
    // Rotating with the words revokes nothing; the keys the rotation unlinked (none are asked
    // for) are the only ones it could name.
    let revoked = key_ids(&rotated.unlinked);
    let note = joined(None, handed_over(&rotated.pushes, &rotated.record, AGAIN));
    match rotated.kept {
        Ok(index) => PhoneScreen::MasterRotated {
            index,
            revoked,
            note,
        },
        Err(e) => {
            log::warn!(
                "phone: master #{} is current, and this phone did not keep it: {e}",
                rotated.index
            );
            PhoneScreen::MasterNotKept {
                index: rotated.index,
                revoked,
                reason: after_publish(e),
                note,
            }
        }
    }
}

fn rotate(parts: &Parts, vault: &PhoneVault, exec: &Executor, talk: &Talk<'_>) -> Answer {
    let (_, did) = parts.member(vault)?;
    let mut refused = None;
    loop {
        let (words, typed) = typed_words(talk, "rotate", refused.take())?;
        drop(typed);
        talk.check()?;
        let rotated = block_on(rotate_with_words(
            exec,
            vault,
            vault,
            &did,
            &words,
            &SystemClock,
            &OsRandom,
        ));
        drop(words);
        match rotated {
            Ok(rotated) => match rotation_done(rotated) {
                screen @ PhoneScreen::MasterNotKept { .. } => {
                    talk.show(screen);
                    talk.try_again()?;
                }
                screen => return Ok(screen),
            },
            Err(ClientError::NotTheseWords(why)) => {
                log::info!("phone: the words are not the identity's: {why}");
                refused = not_these_words();
            }
            Err(ClientError::Words(e)) => refused = Some(words_refused(&e)),
            Err(e) => return Err(phone_error(e)),
        }
    }
}

// ─── the phone's identity, extended ──────────────────────────────────────────────

/// Refuses before anything is made when the master key could not be kept here: the phone's key
/// store is not secure hardware and the person has not agreed to that. Changes nothing.
fn protected(vault: &PhoneVault, allow_weak_protection: bool) -> Result<(), PhoneKeyError> {
    if allow_weak_protection {
        return Ok(());
    }
    vault.check_protection().map_err(vault_error)
}

impl PhoneIdentity {
    fn steps(
        &self,
        kind: Kind,
        allow_weak_protection: bool,
    ) -> Result<Arc<IdentitySteps>, PhoneKeyError> {
        let (parts, vault) = self.inner();
        if parts.keys.status().keys.is_none() {
            return Err(PhoneKeyError::NoKeys);
        }
        match kind {
            // Each would put this phone's key into a log, which a restore may hold it for.
            Kind::Make | Kind::Restore => parts.keys.check_key_not_promised()?,
            Kind::Rotate => {
                parts.member(&vault)?;
            }
        }
        protected(&vault, allow_weak_protection)?;
        IdentitySteps::start(kind, allow_weak_protection, parts, vault)
    }
}

#[uniffi::export]
impl PhoneIdentity {
    /// Makes a new identity on this phone: 12 new words, two asked back, this phone named, then
    /// master #0 kept here behind the biometric prompt and the identity published to the store.
    /// The first screen ([`IdentitySteps::next`]) is [`PhoneScreen::ShowWords`], or
    /// [`PhoneScreen::MakeStopped`] when an identity this phone made before is not published:
    /// [`PhoneInput::TryAgain`] publishes it and ends with [`PhoneScreen::IdentityReady`]. `NoKeys` before the device key is made; `AlreadyJoined` when this phone is in
    /// an identity; `WeakProtection` (before any words) when the key store is not secure
    /// hardware and `allow_weak_protection` is not set.
    pub fn start_make(
        &self,
        allow_weak_protection: bool,
    ) -> Result<Arc<IdentitySteps>, PhoneKeyError> {
        self.steps(Kind::Make, allow_weak_protection)
    }

    /// Restores an identity on this phone from its 12 words: the identity they make, its devices
    /// with the apps to lock out ticked, then one rotation that revokes the ticked ones and keeps
    /// the new master key here, and this phone joined as a device. The first screen is
    /// [`PhoneScreen::EnterWords`] with purpose `restore`. Refused as [`Self::start_make`] is.
    pub fn start_restore(
        &self,
        allow_weak_protection: bool,
    ) -> Result<Arc<IdentitySteps>, PhoneKeyError> {
        self.steps(Kind::Restore, allow_weak_protection)
    }

    /// Rotates the identity's master key to the next one its 12 words make, kept on this
    /// phone; the other apps that keep the master key are sent the new one. The first screen is
    /// [`PhoneScreen::EnterWords`] with purpose `rotate`. `NoIdentity` when this phone is in
    /// none; `WeakProtection` as for [`Self::start_make`].
    pub fn start_rotate(
        &self,
        allow_weak_protection: bool,
    ) -> Result<Arc<IdentitySteps>, PhoneKeyError> {
        self.steps(Kind::Rotate, allow_weak_protection)
    }

    /// The did of an identity this phone made and has not published yet (no network, no
    /// prompt); `None` when there is none.
    pub fn pending_identity(&self) -> Result<Option<String>, PhoneKeyError> {
        let (parts, vault) = self.inner();
        let Some(keys) = parts.keys.status().keys else {
            return Ok(None);
        };
        pending_did(&vault, &keys.sign)
    }

    /// Publishes an identity this phone made and has not published yet, and records it as this
    /// phone's: its did, or `None` when there was none to publish. No prompt and no words. The
    /// app calls it when it opens and when it is online again. `Unavailable` while the store
    /// does not answer: the identity stays pending.
    pub fn finish_pending(&self) -> Result<Option<String>, PhoneKeyError> {
        let (parts, vault) = self.inner();
        if parts.keys.status().keys.is_none() {
            return Err(PhoneKeyError::NoKeys);
        }
        let exec = parts.executor(None)?;
        Ok(finish_pending(&parts, &vault, &exec)?.map(|created| created.did))
    }

    /// Sends the new master key again to the apps a rotation or a restore did not reach (one
    /// biometric prompt when any is left). What is still left, as a note; `None` when every app
    /// has it.
    pub fn retry_master_pushes(&self) -> Result<Option<String>, PhoneKeyError> {
        let (parts, vault) = self.inner();
        let (_, did) = parts.member(&vault)?;
        let exec = parts.executor(None)?;
        let retried = block_on(master::retry_pushes(
            &exec,
            vault.as_ref(),
            &did,
            &SystemClock,
            &OsRandom,
        ))
        .map_err(phone_error)?;
        let note = match &retried.record {
            Some(record) => handed_over(&retried.pushes, record, AGAIN),
            None => handed_over(&retried.pushes, &Ok(0), AGAIN),
        };
        Ok(note)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_input_never_prints_the_words() {
        let typed = PhoneInput::TwelveWords {
            words: "abandon ability able".into(),
        };
        assert_eq!(format!("{typed:?}"), "TwelveWords");
        let confirm = PhoneInput::ConfirmWords {
            first: "zoo".into(),
            second: "abandon".into(),
        };
        assert_eq!(format!("{confirm:?}"), "ConfirmWords");
        let shown = PhoneScreen::ShowWords {
            words: vec!["abandon".into(), "zoo".into()],
        };
        assert_eq!(format!("{shown:?}"), "ShowWords { words: <2 redacted> }");
        assert!(!format!("{shown:#?}").contains("zoo"));
    }

    #[test]
    fn a_phone_is_named_and_listed_as_a_phone_app() {
        let entry = this_phone(Some("  ".into()));
        assert_eq!(entry.name, DEFAULT_NAME);
        assert_eq!(entry.kind, DeviceKind::PhoneApp);
        assert!(!entry.runs_executor && entry.place.is_none());
        assert_eq!(entry.holds_master, HoldsMaster::Yes);
        assert_eq!(this_phone(Some(" Pixel ".into())).name, "Pixel");
    }

    // `after_publish` speaks once something was published, so no reason it gives may say that
    // nothing was signed or sent, as the same errors do before a publish.
    #[test]
    fn what_is_left_after_a_publish_never_says_nothing_was_signed() {
        for error in [
            ClientError::ServedLog { served: 1, used: 2 },
            ClientError::LogBehind { index: 1 },
            ClientError::ForkedLog { seq: 2 },
        ] {
            let said = format!("{error:?}");
            let reason = after_publish(error);
            assert!(reason.contains("key log"), "{said}: {reason}");
            assert!(!reason.contains("Nothing"), "{said}: {reason}");
        }
    }

    // The store's refusals, each of which says nothing was signed or changed before a publish,
    // say neither after one, and still say what happened and what to do.
    #[test]
    fn a_store_refusal_after_a_publish_never_denies_the_publish() {
        use ad4m_identity_client::RpcError;
        for (code, message) in [
            (409, "store-behind: the store's head is older"),
            (409, "fork: the log forks at seq 2"),
            (409, "conflict: the store's head is seq 3 (h)"),
            (400, "invalid: malformed"),
            (404, "not-found"),
            (502, "bad-head-signature: x"),
            (503, "unavailable: the store did not answer"),
            (503, "no-store-keys: none"),
            (403, "forbidden: x"),
        ] {
            let reason = after_publish(ClientError::Rpc(RpcError {
                code,
                message: message.into(),
            }));
            for claim in ["Nothing", "nothing"] {
                assert!(!reason.contains(claim), "{code} {message}: {reason}");
            }
            assert!(
                reason.ends_with('.') && !reason.contains("  ") && reason.len() > 20,
                "{code} {message}: {reason}"
            );
        }
        let behind = after_publish(ClientError::Rpc(RpcError {
            code: 409,
            message: "store-behind: x".into(),
        }));
        assert!(behind.contains("old copy of your key log"), "{behind}");
        assert!(behind.contains("Try again"), "{behind}");
    }

    #[test]
    fn a_wait_for_input_ends_on_a_cancel() {
        let (screens, _rx) = channel();
        let (tx, inputs) = channel();
        let cancelled = Arc::new(AtomicBool::new(false));
        let unread = Unread::default();
        let talk = Talk {
            screens: &screens,
            unread: &unread,
            inputs: &inputs,
            cancelled: &cancelled,
        };
        tx.send(Command::TryAgain).unwrap();
        assert!(matches!(talk.input(), Ok(Command::TryAgain)));
        // An input sent after a cancel is not taken.
        tx.send(Command::WordsWritten).unwrap();
        cancelled.store(true, Ordering::SeqCst);
        assert!(matches!(talk.input(), Err(PhoneKeyError::Cancelled)));
        drop(tx);
        assert!(matches!(talk.input(), Err(PhoneKeyError::Cancelled)));
    }
}
