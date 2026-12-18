//! The host's settings (AR-05 4.3): who may join, the cap, the label, and the fields the
//! config file fixes. Kept as one JSON row `host_policy` of the `settings` table.

use crate::db_backend::db_backend;

use super::HostRefusal;

pub use super::types::{
    HostConfigSection, HostDisplay, HostPolicy, HostPolicyPatch, HostPolicyView, PinnedField,
    SignupPolicy,
};

/// The `settings` row that holds the policy.
const POLICY_KEY: &str = "host_policy";

/// The policy row, `None` before the operator or the config file chose.
fn stored() -> Result<Option<HostPolicy>, HostRefusal> {
    let Some(text) = db_backend()
        .get_setting(POLICY_KEY)
        .map_err(|e| HostRefusal::internal(e.to_string()))?
    else {
        return Ok(None);
    };
    serde_json::from_str(&text)
        .map(Some)
        .map_err(|e| HostRefusal::internal(format!("the stored host policy is unreadable: {e}")))
}

fn save(policy: &HostPolicy) -> Result<(), HostRefusal> {
    let text = serde_json::to_string(policy).map_err(|e| HostRefusal::internal(e.to_string()))?;
    db_backend()
        .set_setting(POLICY_KEY, &text)
        .map_err(|e| HostRefusal::internal(e.to_string()))
}

/// The policy in force: the stored one, else the start value (`NoOne`).
pub fn current() -> Result<HostPolicy, HostRefusal> {
    Ok(stored()?.unwrap_or_default())
}

/// Whether a person may sign up by email and password (`user.create`): the host's sign-up
/// setting is the admission, so `no_one` and `by_invite` close it (a sign-up carries no
/// invite). An executor whose operator chose no policy is no host yet, and keeps its sign-up
/// open, as multi-user mode always had it.
pub fn email_signup() -> Result<(), HostRefusal> {
    match stored()? {
        Some(policy) if policy.signup != SignupPolicy::Anyone => Err(HostRefusal::SignupsClosed),
        _ => Ok(()),
    }
}

/// [`current`] with whether the operator still has to choose.
pub fn view() -> Result<HostPolicyView, HostRefusal> {
    let choice_needed = stored()?.is_none();
    let policy = current()?;
    Ok(HostPolicyView {
        signup: policy.signup,
        max_tenants: policy.max_tenants,
        display: policy.display,
        pinned: policy.pinned,
        choice_needed,
    })
}

/// Applies `patch`; `pinned-by-config` for a pinned field, and nothing is written then.
pub fn set(patch: HostPolicyPatch) -> Result<HostPolicyView, HostRefusal> {
    let mut policy = current()?;
    if patch.signup.is_some() && policy.pinned.contains(&PinnedField::Signup) {
        return Err(HostRefusal::PinnedByConfig);
    }
    if let Some(signup) = patch.signup {
        policy.signup = signup;
    }
    if let Some(cap) = patch.max_tenants {
        policy.max_tenants = (cap > 0).then_some(cap);
    }
    if let Some(name) = patch.display_name {
        policy.display.name = name;
    }
    save(&policy)?;
    view()
}

/// Writes every field the config file's `host` section sets into the stored policy (at
/// start). A file that sets `signup` counts as the operator's choice.
pub fn seed_from_config(section: &HostConfigSection) -> Result<(), HostRefusal> {
    if section.language_policy.is_some() || section.default_limits.is_some() {
        log::info!("host config: language_policy and default_limits have no effect");
    }
    if section.signup.is_none()
        && section.max_tenants.is_none()
        && section.display.is_none()
        && section.pinned.is_none()
    {
        return Ok(());
    }
    let mut policy = current()?;
    if let Some(signup) = section.signup {
        policy.signup = signup;
    }
    if section.max_tenants.is_some() {
        policy.max_tenants = section.max_tenants;
    }
    if let Some(display) = &section.display {
        policy.display = display.clone();
    }
    if let Some(pinned) = &section.pinned {
        policy.pinned = pinned.clone();
    }
    save(&policy)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::interpretation_test_support::ensure_db_init;

    fn reset() {
        ensure_db_init();
        crate::db::Ad4mDb::with_global_instance(|db| {
            db.clear_setting_for_test(POLICY_KEY).unwrap()
        });
    }

    #[test]
    fn no_row_is_no_one_with_a_choice_needed() {
        reset();
        let view = view().unwrap();
        assert_eq!(view.signup, SignupPolicy::NoOne);
        assert!(view.choice_needed);
    }

    #[test]
    fn saving_no_one_ends_the_notice() {
        reset();
        let view = set(HostPolicyPatch {
            signup: Some(SignupPolicy::NoOne),
            ..Default::default()
        })
        .unwrap();
        assert!(!view.choice_needed);
    }

    #[test]
    fn a_pinned_field_refuses_and_keeps_its_value() {
        reset();
        seed_from_config(&HostConfigSection {
            signup: Some(SignupPolicy::ByInvite),
            pinned: Some(vec![PinnedField::Signup]),
            ..Default::default()
        })
        .unwrap();
        let refused = set(HostPolicyPatch {
            signup: Some(SignupPolicy::Anyone),
            ..Default::default()
        });
        assert_eq!(refused.unwrap_err(), HostRefusal::PinnedByConfig);
        assert_eq!(current().unwrap().signup, SignupPolicy::ByInvite);
        // An unpinned field still changes.
        let view = set(HostPolicyPatch {
            max_tenants: Some(5),
            ..Default::default()
        })
        .unwrap();
        assert_eq!(view.max_tenants, Some(5));
        assert!(!view.choice_needed, "a file that sets signup is a choice");
    }

    #[test]
    fn a_zero_cap_takes_the_cap_away() {
        reset();
        set(HostPolicyPatch {
            max_tenants: Some(3),
            ..Default::default()
        })
        .unwrap();
        let view = set(HostPolicyPatch {
            max_tenants: Some(0),
            ..Default::default()
        })
        .unwrap();
        assert_eq!(view.max_tenants, None);
    }
}
