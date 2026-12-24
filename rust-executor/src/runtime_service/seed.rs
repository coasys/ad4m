//! The seed's `identityStore`, as a wire type both targets share: on native it sits inside
//! [`super::BootstrapSeed`]; the web executor's own boot seed (`web::boot::BootSeed`) carries
//! the same shape, and `IdentitySettings::from_config` reads it on either.

use serde::{Deserialize, Serialize};

/// A seed's `identityStore`: the store's base URL and the keys (bare Ed25519 multikeys, `z6Mk…`)
/// its signed heads must carry. A list, so the store's key can rotate. Both are required; a
/// field this build does not know (one a newer seed adds) is ignored, so a newer seed stays
/// readable to an older executor.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityStoreSeed {
    pub url: String,
    pub keys: Vec<String>,
}
