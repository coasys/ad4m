//! What a refusal from the executor (or the identity store behind it) says to a person.
//!
//! The executor answers a code and a message that starts with the refusal's name (`not-found`,
//! `invalid: malformed`, `unavailable: …`). Those are for the log: a screen gets a sentence that
//! says what happened and what to do, whatever the store answered, including a store older than
//! this build that answers a bare 404 or a refusal this build never meant.

use ad4m_identity_client::RpcError;

/// A refusal the flows act on, read from an executor answer.
///
/// `RpcError` carries the executor's `error.data` beside the code and the message, and
/// [`refusal`] reads only that and the code, never the message's words:
/// `{error: "rate-limited", scope, retryAfter}` on `429`, `{error: "forbidden", reason: "pow"}` on
/// `403`, `{error: "already-vouched"}` and `{error: "no-identity"}` on `409`. An answer without
/// that data is no refusal a flow acts on; it is quoted as the executor says it.
#[derive(Debug, PartialEq, Eq)]
pub enum Refusal {
    /// `429`: the wait in seconds.
    Wait(u64),
    /// `403 forbidden: "pow"`: the store refused the proof of work sent with a new identity (its
    /// cost went up after the proof was solved, or the proof is wrong). A new proof can pass.
    Proof,
    /// `409`: the store keeps a vouch note for the identity already.
    AlreadyVouched,
    /// `409`: the agent speaks for no identity.
    NoIdentity,
}

/// The refusal `e` is, when it is one of [`Refusal`].
pub fn refusal(e: &RpcError) -> Option<Refusal> {
    let data = e.data.as_ref()?;
    match (e.code, data["error"].as_str()?) {
        (429, "rate-limited") => data["retryAfter"].as_u64().map(Refusal::Wait),
        (403, "forbidden") if data["reason"].as_str() == Some("pow") => Some(Refusal::Proof),
        (409, "already-vouched") => Some(Refusal::AlreadyVouched),
        (409, "no-identity") => Some(Refusal::NoIdentity),
        _ => None,
    }
}

/// `seconds` as a person reads a wait: in minutes up to an hour, else in hours, rounded up.
fn a_wait(seconds: u64) -> String {
    let count = |n: u64, unit: &str| {
        if n == 1 {
            format!("1 {unit}")
        } else {
            format!("{n} {unit}s")
        }
    };
    if seconds <= 3600 {
        count(seconds.div_ceil(60).max(1), "minute")
    } else {
        count(seconds.div_ceil(3600), "hour")
    }
}

/// The sentence a screen shows for `e`; the raw code and message go to the log.
pub fn rpc_sentence(e: &RpcError) -> String {
    log::warn!("custody: the identity service answered {e}");
    match refusal(e) {
        Some(Refusal::Wait(seconds)) => {
            return format!(
                "The identity store has had too many requests. Try again in {}.",
                a_wait(seconds)
            )
        }
        Some(Refusal::Proof) => {
            return "The identity store did not accept the proof of work. Try again.".to_string()
        }
        _ => {}
    }
    let name = e.message.split([':', ' ']).next().unwrap_or_default();
    match (e.code, name) {
        (409, "cancelled") => "That link was cancelled. Nothing changed.",
        (409, "already-joined") => "This device is already linked. Nothing changed.",
        (409, _) => "Another device changed your identity first. Nothing was changed. Try again.",
        (410, _) => "That link has ended. Start again from the device you are linking.",
        (429, _) => "Too many tries. Wait a minute, then try again.",
        (503, "no-store-keys") => {
            "Coasys doesn't know which identity service to trust. Nothing was changed."
        }
        (502, _) => {
            "The identity service sent an answer this computer can't trust, so it could not \
             confirm the change. Check your identity before you try again."
        }
        (401 | 403, "forbidden") => "This device isn't allowed to do that. Nothing was changed.",
        (401 | 403, _) => {
            "Coasys didn't accept this request. Restart Coasys, then try again. Nothing was \
             changed."
        }
        (404, _) => {
            "The identity service couldn't find that. Try again. If it keeps happening, the \
             identity service may be out of date. Nothing was changed."
        }
        (400, _) => {
            "The identity service didn't accept that. Nothing was changed. Try again. If it keeps \
             happening, the identity service may be out of date."
        }
        (500..=599, _) => "The identity service isn't answering. Try again in a moment.",
        _ => "Something went wrong with the identity service. Try again in a moment.",
    }
    .to_string()
}

/// The sentence for a refusal that will not change on a second try (the identity service refuses
/// the identity itself): it never says "try again", and names no control, because the desktop
/// and the phone offer different ones (the desktop screen shows Discard beside it).
pub fn refusal_sentence(e: &RpcError) -> String {
    log::warn!("custody: the identity service refused for good: {e}");
    "The identity service won't accept this identity, and trying again won't change that."
        .to_string()
}

/// `text` without the sentences that say nothing was signed, sent or changed ("Nothing …"): they
/// hold before a publish only, and a step that failed after its publish uses the rest.
pub fn without_denial(text: &str) -> String {
    text.split_inclusive(". ")
        .filter(|part| !part.trim_start().starts_with("Nothing "))
        .collect::<String>()
        .trim_end()
        .to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn without_denial_drops_only_the_nothing_sentences() {
        assert_eq!(
            without_denial(
                "Another device changed your identity first. Nothing was changed. Try again."
            ),
            "Another device changed your identity first. Try again."
        );
        assert_eq!(
            without_denial("Too many tries. Wait a minute."),
            "Too many tries. Wait a minute."
        );
        assert_eq!(
            without_denial("Something failed. Nothing was signed."),
            "Something failed."
        );
    }

    fn rpc(code: u16, message: &str) -> RpcError {
        RpcError {
            code,
            message: message.into(),
            data: None,
        }
    }

    #[test]
    fn no_raw_code_or_message_reaches_the_person() {
        for (code, message) in [
            (404, "not-found"),
            (404, "not-found: no log of this identity"),
            (400, "invalid: malformed"),
            (
                400,
                "invalid: the events start at seq 3, the log ends at None",
            ),
            (403, "forbidden: \"signer\""),
            (409, "conflict: the store's head is seq 3 (h)"),
            (409, "key-taken: z6Mk sits in a log"),
            (410, "gone: the offer is spent"),
            (429, "rate-limited: Ip, retry after 30 s"),
            (502, "bad-head-signature: the store's head is not signed"),
            (503, "unavailable: the store did not answer"),
            (503, "no-store-keys: none"),
            (500, "the key-log cache: disk"),
            (401, "unauthorised"),
            (418, "odd"),
        ] {
            let sentence = rpc_sentence(&rpc(code, message));
            assert!(
                sentence.ends_with(['.', '?']) && !sentence.contains("answered"),
                "{code} {message}: {sentence}"
            );
            for raw in [
                "not-found",
                "invalid",
                "malformed",
                "forbidden",
                "unavailable",
                "conflict",
                "key-taken",
                "rate-limited",
                "bad-head-signature",
                "no-store-keys",
                "unauthorised",
            ] {
                assert!(
                    !sentence.contains(raw),
                    "{code} {message} shows {raw}: {sentence}"
                );
            }
        }
    }

    #[test]
    fn an_untrusted_store_head_does_not_claim_nothing_changed() {
        let sentence = rpc_sentence(&rpc(502, "bad-head-signature: x"));
        assert!(!sentence.contains("Nothing was changed"), "{sentence}");
        assert!(
            sentence.contains("can't trust") && sentence.contains("could not confirm"),
            "{sentence}"
        );
    }

    #[test]
    fn a_refusal_for_good_does_not_say_try_again() {
        for (code, message) in [(400, "invalid: malformed"), (403, "forbidden: x")] {
            let sentence = refusal_sentence(&rpc(code, message));
            assert!(
                !sentence.to_lowercase().contains("try again") && !sentence.contains("Discard"),
                "{sentence}"
            );
        }
    }

    #[test]
    fn each_refusal_says_what_to_do() {
        assert!(rpc_sentence(&rpc(404, "not-found")).contains("out of date"));
        assert!(rpc_sentence(&rpc(400, "invalid: malformed")).contains("Try again"));
        assert!(rpc_sentence(&rpc(503, "unavailable: x")).contains("Try again"));
        assert!(rpc_sentence(&rpc(429, "rate-limited: x")).contains("Wait"));
        assert!(rpc_sentence(&rpc(409, "conflict: x")).contains("Try again"));
        assert!(rpc_sentence(&rpc(403, "forbidden: x")).contains("isn't allowed"));
    }

    fn with_data(code: u16, data: serde_json::Value) -> RpcError {
        RpcError {
            code,
            message: "the words do not matter".into(),
            data: Some(data),
        }
    }

    /// The four answers of the executor the flows act on are read in `refusal`, and nowhere else.
    #[test]
    fn a_refusal_is_read_from_the_executors_data_in_one_place() {
        use serde_json::json;
        assert_eq!(
            refusal(&with_data(
                429,
                json!({ "error": "rate-limited", "scope": "address", "retryAfter": 3600 })
            )),
            Some(Refusal::Wait(3600))
        );
        // A rate limit that names no wait is none a flow can act on.
        assert_eq!(
            refusal(&with_data(429, json!({ "error": "rate-limited" }))),
            None
        );
        assert_eq!(
            refusal(&with_data(
                403,
                json!({ "error": "forbidden", "reason": "pow" })
            )),
            Some(Refusal::Proof)
        );
        assert_eq!(
            refusal(&with_data(
                403,
                json!({ "error": "forbidden", "reason": "vouch" })
            )),
            None
        );
        assert_eq!(
            refusal(&with_data(409, json!({ "error": "already-vouched" }))),
            Some(Refusal::AlreadyVouched)
        );
        assert_eq!(
            refusal(&with_data(409, json!({ "error": "no-identity" }))),
            Some(Refusal::NoIdentity)
        );
        // The same data under another code is another refusal.
        assert_eq!(
            refusal(&with_data(500, json!({ "error": "already-vouched" }))),
            None
        );
    }

    /// The English message alone is no refusal: an answer without `error.data` is quoted, never
    /// parsed.
    #[test]
    fn the_english_message_alone_is_no_refusal() {
        for (code, message) in [
            (429, "rate-limited: Address, retry after 3600 s"),
            (403, "forbidden: \"pow\""),
            (409, "already-vouched: the store keeps a note for x already"),
            (409, "no-identity: the agent speaks for no identity"),
        ] {
            assert_eq!(refusal(&rpc(code, message)), None, "{message}");
        }
    }

    #[test]
    fn a_rate_limit_says_how_long_to_wait() {
        use serde_json::json;
        for (seconds, wait) in [
            (20, "1 minute"),
            (90, "2 minutes"),
            (3600, "60 minutes"),
            (3601, "2 hours"),
            (86_400, "24 hours"),
        ] {
            let limited = with_data(
                429,
                json!({ "error": "rate-limited", "scope": "address", "retryAfter": seconds }),
            );
            assert_eq!(
                rpc_sentence(&limited),
                format!("The identity store has had too many requests. Try again in {wait}.")
            );
        }
    }

    #[test]
    fn a_refused_proof_is_said() {
        use serde_json::json;
        assert_eq!(
            rpc_sentence(&with_data(
                403,
                json!({ "error": "forbidden", "reason": "pow" })
            )),
            "The identity store did not accept the proof of work. Try again."
        );
    }
}
