//! `crate::hosting` on wasm32: the web executor hosts no tenants. Only the native
//! `hosting/types.rs` by path, so the event list keeps the host topics and the config file's
//! `host` section parses as on native, and the call gate with no tenant to hold.

#[path = "../../hosting/types.rs"]
mod types;

pub use types::{HostRefusal, TenantJoinedEvent, TenantLeftEvent, TenantUsageChangedEvent};

pub mod policy {
    pub use super::types::{
        HostConfigSection, HostDisplay, HostPolicy, HostPolicyPatch, HostPolicyView, PinnedField,
        SignupPolicy,
    };
}

pub mod index_client {
    pub use super::types::{IndexConfig, ListedModel, OwnListing, PricingItem};
}

pub mod tenants {
    use super::HostRefusal;

    /// Native refuses only a leaving or `Held` tenant's call; the web executor has no
    /// tenant, so it admits every call, as native does for a session that is no tenant.
    pub fn admit_call(_device_did: &str, _method: &str, _read: bool) -> Result<(), HostRefusal> {
        Ok(())
    }
}
