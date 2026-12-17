//! Why a call was refused. `code` is the variant's name, as the phone's `DeviceKeyError.code`
//! names it, so a page handles a browser and a phone alike.

use ad4m_identity_client::ClientError;
use ad4m_identity_steps::rpc_sentence;

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum Error {
    #[error("this browser has no device key yet")]
    NoKeys,
    #[error("this browser already has a device key")]
    KeysExist,
    #[error("this browser is in no identity yet")]
    NoIdentity,
    #[error("this browser is already in {did}")]
    AlreadyJoined { did: String },
    #[error("no claim is waiting for an answer")]
    NoClaim,
    /// The sealing key refused or the sealed seed does not open.
    #[error("the browser's key store refused: {reason}")]
    Sealer { reason: String },
    /// A sealed seed opened to a key that is not the one on record.
    #[error("the sealed key does not open to the key on record")]
    Mismatch,
    #[error("the key file is damaged: {reason}")]
    Damaged { reason: String },
    #[error("{reason}")]
    Invalid { reason: String },
    /// IndexedDB (the key file's storage) refused.
    #[error("the key file could not be stored: {reason}")]
    Io { reason: String },
    /// The store did not answer, or is busy: a later try may pass.
    #[error("Can't connect. Check that this browser is online, then try again. ({reason})")]
    Unavailable { reason: String },
    /// The store or the identity's log refused the step.
    #[error("{reason}")]
    Refused { reason: String },
    /// The offer ended (expired, cancelled, spent by another device).
    #[error("{reason}")]
    Ended { reason: String },
}

impl Error {
    /// The variant's name.
    pub fn code(&self) -> &'static str {
        match self {
            Error::NoKeys => "NoKeys",
            Error::KeysExist => "KeysExist",
            Error::NoIdentity => "NoIdentity",
            Error::AlreadyJoined { .. } => "AlreadyJoined",
            Error::NoClaim => "NoClaim",
            Error::Sealer { .. } => "Sealer",
            Error::Mismatch => "Mismatch",
            Error::Damaged { .. } => "Damaged",
            Error::Invalid { .. } => "Invalid",
            Error::Io { .. } => "Io",
            Error::Unavailable { .. } => "Unavailable",
            Error::Refused { .. } => "Refused",
            Error::Ended { .. } => "Ended",
        }
    }
}

pub(crate) fn invalid(reason: impl Into<String>) -> Error {
    Error::Invalid {
        reason: reason.into(),
    }
}

pub(crate) fn io(reason: impl Into<String>) -> Error {
    Error::Io {
        reason: reason.into(),
    }
}

/// `ClientError` as a page sees it: the phone's split (a store that is down or busy is
/// `Unavailable`, an ended offer `Ended`, any other refusal `Refused`).
pub(crate) fn client_error(e: ClientError) -> Error {
    match e {
        ClientError::Rpc(e) if e.code >= 500 || e.code == 429 => Error::Unavailable {
            reason: rpc_sentence(&e),
        },
        ClientError::Rpc(e) if e.code == 410 => Error::Ended {
            reason: rpc_sentence(&e),
        },
        ClientError::Rpc(e) => Error::Refused {
            reason: rpc_sentence(&e),
        },
        ClientError::OfferEnded(reason) => Error::Ended { reason },
        other => Error::Refused {
            reason: other.to_string(),
        },
    }
}
