use cid::Cid;
use multibase::Base;
use multihash_codetable::{Code, MultihashDigest};

/// The canonical AD4M content-address hash (`ad4m-legacy-hash-v0`): `"Qm"`
/// followed by the base58btc multibase of a CIDv1 with codec `0x00` over the
/// SHA-256 multihash. Addresses start with `Qmz`.
///
/// This format is frozen: all existing language and expression addresses carry
/// it. The vectors in `ad4m-ldk/js/test/hash-vectors.json` pin it. Every new
/// publish uses this function until the CIDv1 switch lands as a decided
/// protocol change.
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
/// `bafkrei`. Defined here so the hash-vector tests can cover it and so the
/// `web/cidv1-switch` branch can cherry-pick it without touching any other
/// path.
///
/// Not yet wired as the default: `content_hash` still returns the legacy
/// format. This function is preserved for the protocol decision described in
/// the `web/cidv1-switch` PR.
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
    use serde::Deserialize;

    #[derive(Deserialize)]
    struct Vector {
        name: String,
        input: String,
        output: String,
    }

    #[derive(Deserialize)]
    struct VectorSets {
        legacy: Vec<Vector>,
        cidv1: Vec<Vector>,
    }

    /// `content_hash()` is the content address every content-addressed
    /// Language computes (spec section 7.7): two runtimes must agree or
    /// Expression URLs stop being portable. These vectors pin both the
    /// current legacy (`ad4m-legacy-hash-v0`) format and the future CIDv1
    /// format; the same JSON is shared with JS-side tests.
    ///
    /// `content_hash` is pinned to the legacy format; `cidv1_content_hash`
    /// covers the future format kept ready for the web/cidv1-switch branch.
    #[test]
    fn hash_vectors_match_pinned_json() {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../ad4m-ldk/js/test/hash-vectors.json"
        );
        let json =
            std::fs::read_to_string(path).unwrap_or_else(|e| panic!("cannot read {path}: {e}"));
        let sets: VectorSets = serde_json::from_str(&json).unwrap();
        assert!(!sets.legacy.is_empty(), "no legacy vectors in {path}");
        assert!(!sets.cidv1.is_empty(), "no cidv1 vectors in {path}");
        for v in &sets.legacy {
            assert_eq!(
                content_hash(&v.input),
                v.output,
                "content_hash (legacy) vector {:?} failed",
                v.name
            );
            assert_eq!(
                legacy_content_hash(&v.input),
                v.output,
                "legacy hash vector {:?} failed",
                v.name
            );
        }
        for v in &sets.cidv1 {
            assert_eq!(
                cidv1_content_hash(&v.input),
                v.output,
                "cidv1 hash vector {:?} failed",
                v.name
            );
        }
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
