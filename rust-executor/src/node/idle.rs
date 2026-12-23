//! When a tenant is idle: what counts as a call, how long without one, and the triggers that
//! keep a tenant awake.
//!
//! A tenant is idle when no connection through the proxy is open and no byte has crossed the
//! proxy for the policy's seconds. The clock starts at the last close or the last byte.
//!
//! The triggers are what the tenant's executor reports about itself on `GET /metrics` (the
//! operator's route): live query subscriptions (what a waker or a mention waker holds open,
//! and a flow's guard watch) and granted notifications (the executor checks each on every link
//! change). The executor has no push registrations, and a flow step does not keep a tenant
//! awake: nothing but a client or a network peer advances a flow, and a tenant on a node has
//! no network peers (Holochain is off).

use serde::{Deserialize, Serialize};
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// When a tenant suspends.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "policy", rename_all = "camelCase")]
pub enum IdlePolicy {
    /// Never.
    Never,
    /// After `secs` idle seconds.
    After { secs: u32 },
    /// After `secs` idle seconds, unless the tenant has an active trigger.
    AfterUnlessTriggers { secs: u32 },
}

impl Default for IdlePolicy {
    fn default() -> Self {
        IdlePolicy::AfterUnlessTriggers { secs: 15 * 60 }
    }
}

impl IdlePolicy {
    /// The idle time after which the policy suspends, `None` for `Never`.
    pub fn after(&self) -> Option<Duration> {
        match self {
            IdlePolicy::Never => None,
            IdlePolicy::After { secs } | IdlePolicy::AfterUnlessTriggers { secs } => {
                Some(Duration::from_secs(*secs as u64))
            }
        }
    }

    /// Whether the policy asks the tenant about its triggers before it suspends it.
    pub fn checks_triggers(&self) -> bool {
        matches!(self, IdlePolicy::AfterUnlessTriggers { .. })
    }
}

/// The active triggers of a tenant executor.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Triggers {
    /// Live query subscriptions, over every perspective.
    pub live_subscriptions: u64,
    /// Granted notifications.
    pub notifications: u64,
}

impl Triggers {
    pub fn any(&self) -> bool {
        self.live_subscriptions > 0 || self.notifications > 0
    }

    /// Reads the triggers out of the executor's `/metrics` text.
    pub fn parse(metrics: &str) -> Triggers {
        let mut triggers = Triggers::default();
        for line in metrics.lines() {
            let Some((name, value)) = line.rsplit_once(' ') else {
                continue;
            };
            let Ok(value) = value.parse::<u64>() else {
                continue;
            };
            if name.starts_with("ad4m_perspective_subscriptions{") {
                triggers.live_subscriptions += value;
            } else if name == "ad4m_notifications_granted" {
                triggers.notifications += value;
            }
        }
        triggers
    }
}

/// Asks the executor on `port` for its triggers, with the operator's credential.
pub async fn read_triggers(
    http: &reqwest::Client,
    port: u16,
    admin_credential: &str,
) -> Result<Triggers, String> {
    let response = http
        .get(format!("http://127.0.0.1:{port}/metrics"))
        .bearer_auth(admin_credential)
        .timeout(Duration::from_secs(10))
        .send()
        .await
        .map_err(|e| e.to_string())?;
    if !response.status().is_success() {
        return Err(format!("/metrics answered {}", response.status()));
    }
    let text = response.text().await.map_err(|e| e.to_string())?;
    Ok(Triggers::parse(&text))
}

/// The calls through the proxy to one tenant: how many connections are open, and when a byte
/// last crossed.
pub struct Activity {
    origin: Instant,
    /// Milliseconds after `origin` of the last byte, open or close.
    last_ms: AtomicU64,
    open: AtomicU32,
}

impl Activity {
    pub fn new() -> Arc<Activity> {
        Arc::new(Activity {
            origin: Instant::now(),
            last_ms: AtomicU64::new(0),
            open: AtomicU32::new(0),
        })
    }

    /// A byte crossed, or a connection came or went.
    pub fn touch(&self) {
        self.last_ms
            .store(self.origin.elapsed().as_millis() as u64, Ordering::Relaxed);
    }

    /// A connection opens; it ends when the guard drops.
    pub fn open_connection(self: &Arc<Self>) -> ConnectionGuard {
        self.open.fetch_add(1, Ordering::SeqCst);
        self.touch();
        ConnectionGuard(self.clone())
    }

    pub fn open_connections(&self) -> u32 {
        self.open.load(Ordering::SeqCst)
    }

    /// How long nothing has crossed, `Duration::ZERO` while a connection is open.
    pub fn idle_for(&self) -> Duration {
        if self.open_connections() > 0 {
            return Duration::ZERO;
        }
        let last = Duration::from_millis(self.last_ms.load(Ordering::Relaxed));
        self.origin.elapsed().saturating_sub(last)
    }
}

/// One open connection through the proxy.
pub struct ConnectionGuard(Arc<Activity>);

impl ConnectionGuard {
    pub fn touch(&self) {
        self.0.touch();
    }
}

impl Drop for ConnectionGuard {
    fn drop(&mut self) {
        self.0.touch();
        self.0.open.fetch_sub(1, Ordering::SeqCst);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_triggers_are_the_subscriptions_and_the_granted_notifications() {
        let text = "# HELP x y\n\
            ad4m_perspective_subscriptions{perspective=\"a\"} 2\n\
            ad4m_perspective_subscriptions{perspective=\"b\"} 1\n\
            ad4m_perspective_queries_total{perspective=\"a\"} 40\n\
            ad4m_notifications_granted 3\n";
        let t = Triggers::parse(text);
        assert_eq!(t.live_subscriptions, 3);
        assert_eq!(t.notifications, 3);
        assert!(t.any());
        assert!(!Triggers::parse("ad4m_notifications_granted 0\n").any());
    }

    #[test]
    fn a_policy_names_its_idle_time_and_whether_it_asks_for_triggers() {
        assert_eq!(IdlePolicy::Never.after(), None);
        assert_eq!(
            IdlePolicy::After { secs: 5 }.after(),
            Some(Duration::from_secs(5))
        );
        assert!(!IdlePolicy::After { secs: 5 }.checks_triggers());
        assert!(IdlePolicy::AfterUnlessTriggers { secs: 5 }.checks_triggers());
        assert_eq!(
            IdlePolicy::default(),
            IdlePolicy::AfterUnlessTriggers { secs: 900 }
        );
    }

    #[test]
    fn an_open_connection_is_never_idle_and_a_close_restarts_the_clock() {
        let activity = Activity::new();
        let guard = activity.open_connection();
        assert_eq!(activity.idle_for(), Duration::ZERO);
        assert_eq!(activity.open_connections(), 1);
        drop(guard);
        assert_eq!(activity.open_connections(), 0);
        std::thread::sleep(Duration::from_millis(30));
        assert!(activity.idle_for() >= Duration::from_millis(25));
        activity.touch();
        assert!(activity.idle_for() < Duration::from_millis(25));
    }
}
