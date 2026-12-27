//! The identity steps the desktop and the phone share: make an identity from new words, restore
//! one from its 12 words, and rotate its master key with them.
//!
//! Each surface keeps its own conversation with the person — the desktop's identity window
//! (`ad4m-custody`'s `service.rs`), the phone's step machine (`ad4m-phone-custody`'s
//! `steps.rs`) — and its own vault. What both must do alike is here:
//!
//! - [`make`]: the words made and shown, two of them asked back, and the identity made from the
//!   seed with this device's key in its incept ([`make::MakeWords`]).
//! - [`words`]: why typed words were refused, in the sentences a person reads.
//! - [`epoch`]: the words-gated way back from a lost custody epoch, before a rotation.
//! - [`rotate`]: rotate the master key with the words.
//! - [`restore`]: the lock-out list, its check, and the restore's rotation and enrolment.
//! - [`rpc`]: what a refusal from the executor says to a person, in a sentence.
//! - [`notes`]: what a hand-over of a new master key left undone.
//! - [`linked`]: a device the holder links: a browser's link read, and the entry the new device
//!   gets in the record (a browser is listed as one).
//! - [`publish`]: finishing an identity that was made and not seen published, one publish at a
//!   time, and not again once the store has refused it for good.
//!
//! Generic over [`ExecutorRpc`](ad4m_identity_client::ExecutorRpc): the desktop runs these over
//! the executor's RPC, the phone over the identity store's HTTPS (`ViaStore`). The steps are
//! transport-neutral, not backend-neutral: they are written against ad4m's identity client and
//! its `ExecutorRpc`, and name no executor process, no particular transport and no platform.

pub mod epoch;
pub mod linked;
pub mod make;
pub mod notes;
pub mod publish;
pub mod restore;
pub mod rotate;
pub mod rpc;
pub mod words;

pub use epoch::{recover_lost_epoch, words_make_current_master, EpochRecovery};
pub use linked::{linked_entry, NewDevice};
pub use make::MakeWords;
pub use notes::{handed_over, joined, key_ids};
pub use publish::{
    needs_vouch, own_pending, refused_for_good, Held, PublishError, PublishGate, Refused,
};
pub use restore::{
    enrol_again, finish_restore, listed, lock_out_of, record_note, revoke_again, RestoreDevice,
};
pub use rotate::rotate_with_words;
pub use rpc::{rpc_sentence, without_denial, NEWER_FORMAT};
pub use words::{words_refused, NOT_THESE_WORDS, WRONG_CONFIRM};
