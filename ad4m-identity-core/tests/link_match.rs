//! The match code of the device-string path (1635-N1). The sender of a ticket picks `scid` and
//! `offerId` after it saw the device key, so the code covers two things it cannot have: the
//! device string's `r`, and a step of the device's code chain, which the device shows only in its
//! claim. So even one who read the QR code cannot search for an offer with a chosen code.

use ad4m_identity_core::link::{
    check_reveal, match_code, CodeChain, LinkError, MatchPath, Scanned, ShownBy, CODE_STEPS,
};

const SIGN: &str = "z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK";
const R: &str = "8Y7oCfKLqXbWMS6Gfo9Hxo";

fn code(offer: &str, r: &str, reveal: &str) -> String {
    match_code(
        "QmPerson",
        offer,
        SIGN,
        MatchPath::Scanned(Scanned {
            kind: ShownBy::Device,
            r,
            reveal,
        }),
    )
}

#[test]
fn the_code_covers_r_and_the_reveal() {
    let reveal = CodeChain::new([1; 32]).reveal_for("offer-v").unwrap();
    let person = code("offer-v", R, &reveal);
    assert_eq!(person, code("offer-v", R, &reveal));
    let offer_path = MatchPath::Offer { s: R };
    assert_ne!(person, match_code("QmPerson", "offer-v", SIGN, offer_path));
    assert_ne!(person, code("offer-v", "8Y7oCfKLqXbWMS6Gfo9Hxp", &reveal));
    let other = CodeChain::new([2; 32]).reveal_for("offer-v").unwrap();
    assert_ne!(person, code("offer-v", R, &other));
}

/// A browser's string changed into an app's on its way: the holder's code is not the browser's.
#[test]
fn the_code_covers_what_shows_the_string() {
    let reveal = CodeChain::new([1; 32]).reveal_for("offer-v").unwrap();
    let as_kind = |kind| {
        let scanned = Scanned {
            kind,
            r: R,
            reveal: &reveal,
        };
        match_code("QmPerson", "offer-v", SIGN, MatchPath::Scanned(scanned))
    };
    assert_ne!(as_kind(ShownBy::SignIn), as_kind(ShownBy::Device));
}

#[test]
fn each_offer_opens_another_step_and_a_repeat_the_same_one() {
    let mut codes = CodeChain::new([1; 32]);
    let commit = codes.commit();
    let mut seen = vec![commit.clone()];
    for i in 0..CODE_STEPS {
        let offer = format!("offer-{i}");
        let reveal = codes.reveal_for(&offer).unwrap();
        check_reveal(&commit, Some(&reveal)).unwrap();
        // Every value that is out leads to the commit, never on to this one.
        assert!(!seen.contains(&reveal));
        check_reveal(&reveal, Some(seen.last().unwrap())).unwrap_err();
        assert_eq!(codes.reveal_for(&offer), Some(reveal.clone()));
        seen.push(reveal);
    }
    assert_eq!(codes.reveal_for("one-more"), None);
    assert!(codes.reveal_for("offer-0").is_some());
}

#[test]
fn a_reveal_that_does_not_open_the_commit_is_refused() {
    let commit = CodeChain::new([1; 32]).commit();
    let other = CodeChain::new([2; 32]).reveal_for("offer").unwrap();
    for reveal in [
        None,
        Some(other.as_str()),
        Some(commit.as_str()),
        Some("no"),
    ] {
        assert_eq!(check_reveal(&commit, reveal), Err(LinkError::Reveal));
    }
}
