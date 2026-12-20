//! Access rules for notifications.
//!
//! A notification posts trigger matches from the perspectives it lists to a
//! webhook URL. It belongs to the DID in `owner_did`: a managed user's, or the
//! main agent's for the operator's notifications. Every rule compares DIDs;
//! the operator's sessions act as the main agent.
//!
//! - Grant: a notification fires only after a person approves it with
//!   `runtime.grantNotification`: the operator for the main agent's (the
//!   launcher shows the request), the user's own login for a user's (the
//!   request goes to the user's sessions that approve apps). No app grant may
//!   call it, so an app cannot approve the notification it created.
//! - Update: an update never raises the grant. The approval covered the
//!   trigger, the perspectives and the webhook, so an update drops the grant
//!   of a main-agent notification, and of a user's when it changes any of
//!   them or when the operator makes it. A user's update that changes none of
//!   them (a description, the credential) keeps the stored grant.
//! - Webhook: see `perspectives::notification_webhook`: which addresses a
//!   webhook may name, and that it is sent ids only.
//! - Delivery: a notification fires for a perspective only when it is granted
//!   and its owner may read that perspective at that moment. This also covers
//!   rows that never passed the checks above (older executors, DB import) and
//!   ownership that changed after the grant.

use crate::types::{Notification, PerspectiveHandle};

/// True when `owner_did` may read `perspective`. The main agent also reads
/// unowned perspectives.
pub(crate) fn owner_may_read(
    owner_did: &str,
    main_agent_did: &str,
    perspective: &PerspectiveHandle,
) -> bool {
    perspective.is_owned_by(owner_did) || (owner_did == main_agent_did && perspective.is_unowned())
}

/// True when `caller_did` may update or delete `notification`: a managed user
/// only their own, the operator (the main agent) any.
pub(crate) fn caller_may_manage(
    notification: &Notification,
    caller_did: &str,
    main_agent_did: &str,
) -> bool {
    caller_did == main_agent_did || notification.owner_did == caller_did
}

/// The grant `stored` keeps when `caller_did` updates it to `updated`.
pub(crate) fn granted_after_update(
    stored: &Notification,
    updated: &Notification,
    caller_did: &str,
    main_agent_did: &str,
) -> bool {
    let approved_unchanged = stored.trigger == updated.trigger
        && stored.perspective_ids == updated.perspective_ids
        && stored.webhook_url == updated.webhook_url;
    stored.granted
        && approved_unchanged
        && stored.owner_did != main_agent_did
        && stored.owner_did == caller_did
}

/// The notifications that fire for a change in `perspective`.
pub(crate) fn notifications_to_fire(
    notifications: Vec<Notification>,
    perspective: &PerspectiveHandle,
    main_agent_did: &str,
) -> Vec<Notification> {
    notifications
        .into_iter()
        .filter(|n| n.granted && n.perspective_ids.contains(&perspective.uuid))
        .filter(|n| owner_may_read(&n.owner_did, main_agent_did, perspective))
        .collect()
}
