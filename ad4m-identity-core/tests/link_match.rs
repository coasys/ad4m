//! 1635-N1: the match code of the device-string path covers the device string's `r`, so the
//! sender of a ticket, who picks `scid` and `offerId` after it saw the device key, cannot grind
//! a code equal to the one the person's other device shows without the QR code.

use ad4m_identity_core::link::match_code;

const SIGN: &str = "z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK";
const R: &str = "8Y7oCfKLqXbWMS6Gfo9Hxo";

#[test]
fn a_match_code_cannot_be_matched_without_the_device_strings_r() {
    let person = match_code("QmPerson", "offer-v", SIGN, Some(R));
    // Same inputs, same code; the code depends on r.
    assert_eq!(person, match_code("QmPerson", "offer-v", SIGN, Some(R)));
    assert_ne!(person, match_code("QmPerson", "offer-v", SIGN, None));
    assert_ne!(
        person,
        match_code("QmPerson", "offer-v", SIGN, Some("8Y7oCfKLqXbWMS6Gfo9Hxp"))
    );
    // An attacker without r evaluates its candidates with a guessed r (or none): what it
    // computes is not the code the device shows for the same scid and offer id, so its grind
    // finds an offer id for the wrong function. 2000 candidates: none of the attacker's
    // evaluations equals the device's code for that candidate.
    let mut agree = 0;
    for i in 0..2000 {
        let offer = format!("offer-{i}");
        let device_shows = match_code("QmAttacker", &offer, SIGN, Some(R));
        let attacker_sees = match_code("QmAttacker", &offer, SIGN, None);
        if device_shows == attacker_sees {
            agree += 1;
        }
    }
    assert_eq!(agree, 0);
}
