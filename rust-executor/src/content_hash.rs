use cid::Cid;
use multibase::Base;
use multihash_codetable::{Code, MultihashDigest};

/// The canonical AD4M content-address hash, shared by the native executor
/// and the web (wasm) executor so the two cannot drift apart.
///
/// On this base it still returns the legacy `ad4m-legacy-hash-v0` format
/// (`Qmz` prefix), as native does here. #2108 (CIDv1 switch) flips this one
/// function to [`cidv1_content_hash`]; both runtimes follow. Verification
/// already accepts both formats via [`verify_content_address`].
pub fn content_hash(data: &str) -> String {
    legacy_content_hash(data)
}

/// The legacy content-address format (`ad4m-legacy-hash-v0`): `"Qm"` followed
/// by a base58btc multibase CIDv1 with codec `0x00` over the same SHA-256
/// multihash. Addresses start with `Qmz`. It is not an IPFS CIDv0 (`Qm` +
/// base58 multihash).
///
/// Frozen: every language published to date carries one of these addresses,
/// so verification keeps producing them byte for byte.
pub fn legacy_content_hash(data: &str) -> String {
    let multihash = Code::Sha2_256.digest(data.as_bytes());
    let cid = Cid::new_v1(0, multihash);
    let encoded_cid = multibase::encode(Base::Base58Btc, cid.to_bytes());

    format!("Qm{}", encoded_cid)
}

/// The CIDv1 content-address format: SHA-256 multihash in a CIDv1 with the
/// raw codec (`0x55`), base32-lower multibase-encoded. Addresses start with
/// `bafkrei`. [`content_hash`] returns this format.
pub fn cidv1_content_hash(data: &str) -> String {
    let multihash = Code::Sha2_256.digest(data.as_bytes());
    let cid = Cid::new_v1(0x55, multihash);
    multibase::encode(Base::Base32Lower, cid.to_bytes())
}

/// Does `address` name `content` under the format its prefix selects?
/// `Qmz` verifies against [`legacy_content_hash`], `bafk` against
/// [`cidv1_content_hash`]; any other prefix fails.
pub fn verify_content_address(address: &str, content: &str) -> bool {
    if address.starts_with("Qmz") {
        legacy_content_hash(content) == address
    } else if address.starts_with("bafk") {
        cidv1_content_hash(content) == address
    } else {
        false
    }
}

#[cfg(test)]
mod tests {
    use super::{cidv1_content_hash, content_hash, legacy_content_hash, verify_content_address};

    #[test]
    fn content_hash_is_the_format_native_produces_on_this_base() {
        assert_eq!(
            content_hash("hello world"),
            legacy_content_hash("hello world")
        );
        assert!(cidv1_content_hash("hello world").starts_with("bafkrei"));
        assert!(legacy_content_hash("hello world").starts_with("Qmz"));
    }

    /// The web executor's Node test (tests/web-executor/language-install)
    /// pins the same value for its JS CIDv1 helper.
    #[test]
    fn cidv1_hello_world_is_pinned() {
        assert_eq!(
            cidv1_content_hash("hello world"),
            "bafkreifzjut3te2nhyekklss27nh3k72ysco7y32koao5eei66wof36n5e"
        );
    }

    #[test]
    fn verify_content_address_picks_format_by_prefix() {
        let content = "hello world";
        assert!(verify_content_address(
            &legacy_content_hash(content),
            content
        ));
        assert!(verify_content_address(
            &cidv1_content_hash(content),
            content
        ));

        // Same digests under the wrong prefix must not verify.
        let mut tampered = content.to_string();
        tampered.push('!');
        assert!(!verify_content_address(
            &legacy_content_hash(content),
            &tampered
        ));
        assert!(!verify_content_address(
            &cidv1_content_hash(content),
            &tampered
        ));

        // Unknown prefixes never verify.
        assert!(!verify_content_address("zSomethingElse", content));
        assert!(!verify_content_address("", content));
    }
}
