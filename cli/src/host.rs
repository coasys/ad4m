//! `ad4m host invite`: the operator's invite links for a multi-user host
//! (`host.createInvite`, `host.listInvites`, `host.revokeInvite`).

use ad4m_client::Ad4mClient;
use anyhow::{bail, Result};
use clap::Subcommand;
use serde::Deserialize;
use serde_json::{json, Value};

#[derive(Debug, Subcommand)]
pub enum HostFunctions {
    /// Make, list and revoke the invite links of this host
    Invite {
        #[command(subcommand)]
        command: InviteFunctions,
    },
}

#[derive(Debug, Subcommand)]
pub enum InviteFunctions {
    /// Make an invite and print its link; the link works once
    #[command(
        long_about = "Make an invite and print its link: https://<identity site>/invite#host=<host origin>&secret=<secret>\n\nThe link works once. The host origin is --public-url, else the first public_origins entry of the executor's config file. Without a public https origin, only the secret is printed. The secret is shown once."
    )]
    Create {
        /// Days the invite stays valid (1 to 30; the executor's default when left out)
        #[arg(long, value_parser = clap::value_parser!(u32).range(1..=30))]
        days: Option<u32>,
        /// A note for you, shown by `invite list`
        #[arg(long)]
        note: Option<String>,
        /// The host's public https origin, e.g. https://host.example.org
        #[arg(long)]
        public_url: Option<String>,
    },
    /// List the invites (never their secrets)
    List,
    /// Revoke an open invite by its id
    Revoke { id: String },
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct CreatedInvite {
    invite_id: String,
    secret: String,
    expires_at: u64,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct InviteView {
    id: String,
    expires_at: u64,
    used_by: Option<String>,
    revoked: bool,
    note: Option<String>,
}

/// Why no link can be made for a host origin.
#[derive(Debug, PartialEq, Eq)]
pub enum LinkRefused {
    NotAnOrigin,
    NotHttps,
    Loopback,
}

impl std::fmt::Display for LinkRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            LinkRefused::NotAnOrigin => "the host address is not a URL",
            LinkRefused::NotHttps => "the host address is not https",
            LinkRefused::Loopback => "the host address is this computer's own (loopback)",
        })
    }
}

/// The origin (scheme, host, port; no path) of the host a link names: it must be public and
/// https, because the person's device reaches it from elsewhere and sends the secret to it.
fn public_origin(host: &str) -> Result<String, LinkRefused> {
    let url = url::Url::parse(host.trim()).map_err(|_| LinkRefused::NotAnOrigin)?;
    if url.scheme() != "https" {
        return Err(LinkRefused::NotHttps);
    }
    let loopback = match url.host() {
        Some(url::Host::Domain(name)) => {
            let name = name.trim_end_matches('.');
            name.eq_ignore_ascii_case("localhost")
                || name.to_ascii_lowercase().ends_with(".localhost")
        }
        Some(url::Host::Ipv4(ip)) => ip.is_loopback() || ip.is_unspecified(),
        // `to_ipv4` also reads the IPv4 address inside `::ffff:a.b.c.d` and `::a.b.c.d`.
        Some(url::Host::Ipv6(ip)) => {
            ip.is_loopback()
                || ip.is_unspecified()
                || ip
                    .to_ipv4()
                    .is_some_and(|v4| v4.is_loopback() || v4.is_unspecified())
        }
        None => return Err(LinkRefused::NotAnOrigin),
    };
    if loopback {
        return Err(LinkRefused::Loopback);
    }
    Ok(url.origin().ascii_serialization())
}

/// `https://<identity site>/invite#host=<host origin>&secret=<secret>`. Both parts are in the
/// fragment, which a browser never sends to the identity site, and both are percent-encoded as
/// `encodeURIComponent` does for the characters an origin and a base64url secret hold.
pub fn invite_link(
    identity_site: &str,
    host_origin: &str,
    secret: &str,
) -> Result<String, LinkRefused> {
    let origin = public_origin(host_origin)?;
    Ok(format!(
        "{}/invite#host={}&secret={}",
        identity_site.trim().trim_end_matches('/'),
        urlencoding::encode(&origin),
        urlencoding::encode(secret),
    ))
}

/// The host origin to put in the link: `--public-url`, else the first of the executor's
/// `public_origins`.
fn chosen_origin(public_url: Option<String>, configured: Option<String>) -> Option<String> {
    public_url.or(configured)
}

/// The first `public_origins` entry of the executor's config file, when the executor tells.
async fn configured_origin(ad4m_client: &Ad4mClient) -> Option<String> {
    let config: Value = ad4m_client
        .ws()
        .call("runtime.config", json!({}))
        .await
        .ok()?;
    config["values"]["public_origins"][0]
        .as_str()
        .map(str::to_string)
}

fn when(epoch_secs: u64) -> String {
    chrono::DateTime::from_timestamp(epoch_secs as i64, 0)
        .map(|t| t.to_rfc3339_opts(chrono::SecondsFormat::Secs, true))
        .unwrap_or_else(|| epoch_secs.to_string())
}

/// What `invite list` shows of an invite's state at `now` (epoch seconds).
fn invite_state(i: &InviteView, now: u64) -> String {
    if i.revoked {
        "revoked".to_string()
    } else if let Some(by) = &i.used_by {
        format!("used by {by}")
    } else if i.expires_at <= now {
        format!("expired {}", when(i.expires_at))
    } else {
        format!("open until {}", when(i.expires_at))
    }
}

/// A `--public-url` that no link can name, as the reason to stop with before an invite is made.
fn check_public_url(public_url: Option<&str>) -> Result<(), String> {
    match public_url {
        Some(url) => public_origin(url).map(|_| ()).map_err(|why| {
            format!("--public-url {url}: {why}. No invite was made. Pass the https origin of this host.")
        }),
        None => Ok(()),
    }
}

pub async fn run(ad4m_client: Ad4mClient, command: HostFunctions) -> Result<()> {
    let HostFunctions::Invite { command } = command;
    match command {
        InviteFunctions::Create {
            days,
            note,
            public_url,
        } => {
            // A typing mistake in the address makes no invite.
            if let Err(why) = check_public_url(public_url.as_deref()) {
                bail!(why);
            }
            let created: CreatedInvite = ad4m_client
                .ws()
                .call(
                    "host.createInvite",
                    json!({ "expiresInDays": days, "note": note }),
                )
                .await?;
            let configured = if public_url.is_none() {
                configured_origin(&ad4m_client).await
            } else {
                None
            };
            let origin = chosen_origin(public_url, configured);
            let site = ad4m_client
                .runtime
                .info()
                .await
                .ok()
                .and_then(|info| info.universe.identity_services);
            println!(
                "Invite {} (valid until {})",
                created.invite_id,
                when(created.expires_at)
            );
            let link = match (&site, &origin) {
                (Some(site), Some(origin)) => {
                    invite_link(site, origin, &created.secret).map_err(|e| e.to_string())
                }
                (None, _) => Err("this executor's universe has no identity site".to_string()),
                (_, None) => Err("no public origin: pass --public-url".to_string()),
            };
            match link {
                Ok(link) => println!("Link (works once, send it to one person):\n{link}"),
                Err(why) => {
                    println!(
                        "No link: {why}. Pass --public-url <https origin of this host> for one.\nSecret (shown once): {}",
                        created.secret
                    );
                }
            }
        }
        InviteFunctions::List => {
            let invites: Vec<InviteView> =
                ad4m_client.ws().call("host.listInvites", json!({})).await?;
            if invites.is_empty() {
                println!("No invites.");
            }
            let now = chrono::Utc::now().timestamp().max(0) as u64;
            for i in invites {
                let state = invite_state(&i, now);
                match i.note {
                    Some(note) => println!("{}  {state}  {note}", i.id),
                    None => println!("{}  {state}", i.id),
                }
            }
        }
        InviteFunctions::Revoke { id } => {
            let revoked: bool = ad4m_client
                .ws()
                .call("host.revokeInvite", json!({ "inviteId": id }))
                .await?;
            if !revoked {
                bail!("No open invite {id}.");
            }
            println!("Invite {id} revoked.");
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::Parser;

    #[derive(Debug, Parser)]
    struct App {
        #[command(subcommand)]
        command: HostFunctions,
    }

    #[test]
    fn the_link_holds_the_host_and_the_secret_in_its_fragment_only() {
        assert_eq!(
            invite_link(
                "https://coasys.id",
                "https://host.example.org",
                "abc-DEF_123"
            )
            .unwrap(),
            "https://coasys.id/invite#host=https%3A%2F%2Fhost.example.org&secret=abc-DEF_123"
        );
        let link = invite_link("https://dev.coasys.id/", "https://h.example", "s").unwrap();
        assert!(
            link.starts_with("https://dev.coasys.id/invite#host="),
            "{link}"
        );
        assert!(!link.contains('?'), "{link}");
    }

    #[test]
    fn a_host_origin_with_a_port_is_encoded_and_a_path_is_dropped() {
        assert_eq!(
            invite_link(
                "https://staging.coasys.id",
                "https://host.example.org:8443/rpc?x=1",
                "s"
            )
            .unwrap(),
            "https://staging.coasys.id/invite#host=https%3A%2F%2Fhost.example.org%3A8443&secret=s"
        );
        // The default port is not part of the origin.
        assert!(
            invite_link("https://coasys.id", "https://h.example:443", "s")
                .unwrap()
                .contains("host=https%3A%2F%2Fh.example&")
        );
    }

    #[test]
    fn a_loopback_or_plain_http_host_gets_no_link() {
        for host in [
            "https://localhost",
            "https://127.0.0.1:12000",
            "https://[::1]",
            "https://[::ffff:127.0.0.1]",
            "https://[::127.0.0.1]",
            "https://[::]",
            "https://0.0.0.0",
            "https://app.localhost",
        ] {
            assert_eq!(
                invite_link("https://coasys.id", host, "s"),
                Err(LinkRefused::Loopback),
                "{host}"
            );
        }
        for host in [
            "http://host.example.org",
            "ws://host.example.org",
            "wss://x.example",
        ] {
            assert_eq!(
                invite_link("https://coasys.id", host, "s"),
                Err(LinkRefused::NotHttps),
                "{host}"
            );
        }
        for host in ["", "host.example.org", "https://"] {
            assert_eq!(
                invite_link("https://coasys.id", host, "s"),
                Err(LinkRefused::NotAnOrigin),
                "{host}"
            );
        }
    }

    #[test]
    fn an_invite_past_its_time_shows_as_expired() {
        let invite = |expires_at, used_by: Option<&str>, revoked| InviteView {
            id: "i-1".into(),
            expires_at,
            used_by: used_by.map(str::to_string),
            revoked,
            note: None,
        };
        assert_eq!(
            invite_state(&invite(1_000, None, false), 2_000),
            "expired 1970-01-01T00:16:40Z"
        );
        assert_eq!(
            invite_state(&invite(1_000, None, false), 1_000),
            "expired 1970-01-01T00:16:40Z"
        );
        assert_eq!(
            invite_state(&invite(3_000, None, false), 2_000),
            "open until 1970-01-01T00:50:00Z"
        );
        // Used and revoked invites keep their state after the time passes.
        assert_eq!(
            invite_state(&invite(1_000, Some("did:x"), false), 2_000),
            "used by did:x"
        );
        assert_eq!(invite_state(&invite(1_000, None, true), 2_000), "revoked");
    }

    #[test]
    fn a_bad_public_url_is_refused_before_an_invite_is_made() {
        assert_eq!(check_public_url(None), Ok(()));
        assert_eq!(check_public_url(Some("https://h.example")), Ok(()));
        for bad in ["host.example", "http://h.example", "https://localhost", ""] {
            let why = check_public_url(Some(bad)).unwrap_err();
            assert!(why.contains("No invite was made"), "{bad}: {why}");
            assert!(why.contains("--public-url"), "{bad}: {why}");
        }
    }

    #[test]
    fn the_public_url_wins_over_the_configured_origin() {
        assert_eq!(
            chosen_origin(
                Some("https://a.example".into()),
                Some("https://b.example".into())
            ),
            Some("https://a.example".into())
        );
        assert_eq!(
            chosen_origin(None, Some("https://b.example".into())),
            Some("https://b.example".into())
        );
        assert_eq!(chosen_origin(None, None), None);
    }

    #[test]
    fn the_invite_commands_parse_and_hold_days_to_one_to_thirty() {
        let App { command } = App::try_parse_from([
            "host",
            "invite",
            "create",
            "--days",
            "30",
            "--note",
            "for ada",
            "--public-url",
            "https://h.example",
        ])
        .unwrap();
        assert!(matches!(
            command,
            HostFunctions::Invite {
                command: InviteFunctions::Create {
                    days: Some(30),
                    note: Some(_),
                    public_url: Some(_)
                }
            }
        ));
        for days in ["0", "31"] {
            assert!(
                App::try_parse_from(["host", "invite", "create", "--days", days]).is_err(),
                "{days}"
            );
        }
        assert!(matches!(
            App::try_parse_from(["host", "invite", "revoke", "i-1"])
                .unwrap()
                .command,
            HostFunctions::Invite {
                command: InviteFunctions::Revoke { .. }
            }
        ));
        assert!(matches!(
            App::try_parse_from(["host", "invite", "list"])
                .unwrap()
                .command,
            HostFunctions::Invite {
                command: InviteFunctions::List
            }
        ));
    }
}
