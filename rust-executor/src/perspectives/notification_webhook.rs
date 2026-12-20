//! A notification's webhook: which addresses it may name, and what it is sent.
//!
//! - Address: none (empty), or `http` / `https`. A managed user's webhook must name a public host: not
//!   `localhost`, a `.local` / `.internal` / `.localhost` name, or a loopback, private,
//!   link-local, shared or unspecified address, so a user cannot make the executor post into
//!   the network it runs in. The check runs at creation, at update and again at delivery, when
//!   the host's addresses are resolved and checked too. The main agent's webhook may name any
//!   host: the operator approves it, and a local relay is a common receiver.
//! - Body: only ids ([`NotificationWebhookBody`]). The trigger's matches stay on the executor;
//!   the receiver learns that something matched and asks the executor, with its own
//!   credential, for what it may read.

use std::net::IpAddr;

use serde::Serialize;
use ts_rs::TS;

use crate::types::Notification;

/// The body of a notification's webhook POST.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct NotificationWebhookBody {
    pub notification_id: String,
    pub perspective_uuid: String,
}

/// `Ok` when a notification of a managed user (`owner_is_main` false) or of the main agent may
/// post to `webhook_url`; else why not.
pub(crate) fn check_webhook_url(webhook_url: &str, owner_is_main: bool) -> Result<(), String> {
    if webhook_url.is_empty() {
        // No webhook: the notification only raises `notification-triggered`.
        return Ok(());
    }
    let url =
        url::Url::parse(webhook_url).map_err(|e| format!("The webhook URL is not a URL: {e}"))?;
    if !matches!(url.scheme(), "http" | "https") {
        return Err(format!(
            "A webhook URL is http or https, not {}",
            url.scheme()
        ));
    }
    let host = url
        .host()
        .ok_or_else(|| "The webhook URL names no host".to_string())?;
    if owner_is_main {
        return Ok(());
    }
    let local = match host {
        url::Host::Domain(name) => {
            let name = name.trim_end_matches('.').to_ascii_lowercase();
            name == "localhost"
                || [".localhost", ".local", ".internal"]
                    .iter()
                    .any(|suffix| name.ends_with(suffix))
        }
        url::Host::Ipv4(ip) => !public(IpAddr::V4(ip)),
        url::Host::Ipv6(ip) => !public(IpAddr::V6(ip)),
    };
    if local {
        return Err(
            "A user's webhook must name a public host, not one on the executor's own network"
                .to_string(),
        );
    }
    Ok(())
}

/// Whether `ip` is a public address: not loopback, private, link-local, shared (100.64/10),
/// unspecified, broadcast, multicast or documentation, nor an IPv6 unique-local or link-local
/// one or an IPv4 address mapped into IPv6 that is not public.
pub(crate) fn public(ip: IpAddr) -> bool {
    match ip {
        IpAddr::V4(ip) => {
            let [a, b, ..] = ip.octets();
            !(ip.is_loopback()
                || ip.is_private()
                || ip.is_link_local()
                || ip.is_unspecified()
                || ip.is_broadcast()
                || ip.is_multicast()
                || ip.is_documentation()
                || a == 0
                || (a == 100 && (64..128).contains(&b)))
        }
        IpAddr::V6(ip) => {
            if let Some(v4) = ip.to_ipv4_mapped() {
                return public(IpAddr::V4(v4));
            }
            let first = ip.segments()[0];
            !(ip.is_loopback()
                || ip.is_unspecified()
                || ip.is_multicast()
                || (first & 0xfe00) == 0xfc00
                || (first & 0xffc0) == 0xfe80)
        }
    }
}

/// Every address `webhook_url`'s host resolves to is public; for a managed user's webhook at
/// delivery, so a public name that resolves into the executor's network is refused too. The
/// web executor resolves nothing itself (its fetch does), so there only the name is checked.
#[cfg(target_arch = "wasm32")]
async fn resolves_to_public_addresses(_webhook_url: &str) -> Result<(), String> {
    Ok(())
}

/// Every address `webhook_url`'s host resolves to is public; for a managed user's webhook at
/// delivery, so a public name that resolves into the executor's network is refused too.
#[cfg(not(target_arch = "wasm32"))]
async fn resolves_to_public_addresses(webhook_url: &str) -> Result<(), String> {
    let url = url::Url::parse(webhook_url).map_err(|e| e.to_string())?;
    let host = url.host_str().ok_or("no host")?.to_string();
    let port = url.port_or_known_default().ok_or("no port")?;
    let addresses: Vec<_> = tokio::net::lookup_host((host.as_str(), port))
        .await
        .map_err(|e| format!("{host} does not resolve: {e}"))?
        .collect();
    if addresses.is_empty() {
        return Err(format!("{host} resolves to no address"));
    }
    match addresses.iter().find(|address| !public(address.ip())) {
        Some(address) => Err(format!("{host} resolves to {}", address.ip())),
        None => Ok(()),
    }
}

/// Posts that `notification` matched in `perspective_uuid` to its webhook, if it has one the
/// rules above allow. A refused or failed post is logged.
pub(crate) async fn post(notification: &Notification, perspective_uuid: &str, owner_is_main: bool) {
    if notification.webhook_url.is_empty() {
        return;
    }
    let refused = match check_webhook_url(&notification.webhook_url, owner_is_main) {
        Err(e) => Some(e),
        Ok(()) if owner_is_main => None,
        Ok(()) => resolves_to_public_addresses(&notification.webhook_url)
            .await
            .err(),
    };
    if let Some(reason) = refused {
        log::warn!(
            "Notification {}: not posting to its webhook: {reason}",
            notification.id
        );
        return;
    }
    let body = NotificationWebhookBody {
        notification_id: notification.id.clone(),
        perspective_uuid: perspective_uuid.to_string(),
    };
    log::info!(
        "Notification webhook - posting to {:?}",
        notification.webhook_url
    );
    let res = reqwest::Client::new()
        .post(&notification.webhook_url)
        // The webhook is the credential's one receiver.
        .bearer_auth(notification.webhook_auth.expose())
        .json(&body)
        .send()
        .await;
    // Response body can be large / contain PII — debug only.
    log::debug!("notification webhook response: {:?}", res);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_users_webhook_names_a_public_host() {
        for url in [
            "https://push.example.org/hook",
            "http://203.0.114.1:8080/x",
            "https://[2606:4700::1111]/",
        ] {
            assert_eq!(check_webhook_url(url, false), Ok(()), "{url}");
        }
        for url in [
            "http://localhost:3000/",
            "http://LOCALHOST./",
            "http://printer.local/",
            "http://metadata.google.internal/",
            "http://127.0.0.1/",
            "http://10.1.2.3/",
            "http://172.16.0.1/",
            "http://192.168.1.1/",
            "http://169.254.169.254/latest/meta-data",
            "http://100.64.0.1/",
            "http://0.0.0.0/",
            "http://[::1]/",
            "http://[fd00::1]/",
            "http://[fe80::1]/",
            "http://[::ffff:127.0.0.1]/",
            "ftp://push.example.org/",
            "file:///etc/passwd",
            "not a url",
        ] {
            assert!(check_webhook_url(url, false).is_err(), "{url}");
        }
    }

    #[test]
    fn a_notification_may_have_no_webhook() {
        assert_eq!(check_webhook_url("", false), Ok(()));
        assert_eq!(check_webhook_url("", true), Ok(()));
    }

    #[test]
    fn the_main_agents_webhook_may_name_a_local_host() {
        assert_eq!(check_webhook_url("http://localhost:3000/", true), Ok(()));
        assert_eq!(check_webhook_url("http://192.168.1.1/", true), Ok(()));
        assert!(check_webhook_url("ftp://localhost/", true).is_err());
    }

    #[test]
    fn the_webhook_body_holds_only_ids() {
        let body = serde_json::to_value(NotificationWebhookBody {
            notification_id: "n1".into(),
            perspective_uuid: "p1".into(),
        })
        .unwrap();
        assert_eq!(
            body,
            serde_json::json!({ "notificationId": "n1", "perspectiveUuid": "p1" })
        );
    }

    #[tokio::test]
    async fn a_name_that_resolves_to_loopback_is_refused_at_delivery() {
        assert!(resolves_to_public_addresses("http://localhost:9/")
            .await
            .is_err());
    }
}
