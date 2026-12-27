//! What a refusal from the executor (or the identity store behind it) says to a person.
//!
//! The executor answers a code and a message that starts with the refusal's name (`not-found`,
//! `invalid: malformed`, `unavailable: …`). Those are for the log: a screen gets a sentence that
//! says what happened and what to do, whatever the store answered, including a store older than
//! this build that answers a bare 404 or a refusal this build never meant.

use ad4m_identity_client::RpcError;

/// What a screen says for `ClientError::NewerFormat`: the identity's log holds an event this
/// build cannot read, so nothing was signed after the read that found it.
pub const NEWER_FORMAT: &str = "This identity uses a newer version of Coasys. Install the latest \
     Coasys on this device to use it.";

/// The sentence a screen shows for `e`; the raw code and message go to the log.
pub fn rpc_sentence(e: &RpcError) -> String {
    log::warn!("custody: the identity service answered {e}");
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
        }
    }

    /// A fresh read the store cannot answer (an outage, or a store behind the cache) is the
    /// executor's 503; the person is told the identity service cannot be reached, not "another
    /// device changed it".
    #[test]
    fn a_store_outage_on_a_fresh_read_says_the_service_is_not_answering() {
        for message in [
            "unavailable: the store did not answer",
            "unavailable: the store is behind: its head is seq 1, this log is at seq 2",
        ] {
            assert_eq!(
                rpc_sentence(&rpc(503, message)),
                "The identity service isn't answering. Try again in a moment."
            );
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
}
