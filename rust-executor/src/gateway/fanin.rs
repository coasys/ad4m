//! `/metrics` of the gateway: its own counters in the Prometheus text format, merged with the
//! text of a tenant's executor that the caller asks for.

use super::router::HoldReason;
use std::collections::HashSet;
use std::fmt::Write;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// What the gateway counts. All fields count since the process started.
#[derive(Default)]
pub struct Metrics {
    pub connections_open: AtomicU64,
    pub connections_total: AtomicU64,
    pub http_requests: AtomicU64,
    pub auth_refused: AtomicU64,
    pub route_cache_hits: AtomicU64,
    pub route_lookups: AtomicU64,
    pub retries: AtomicU64,
    pub holds_waking: AtomicU64,
    pub holds_moving: AtomicU64,
    pub holds_failed_over: AtomicU64,
    pub overloaded: AtomicU64,
    pub resubscribes: AtomicU64,
    pub resubscribe_ms_sum: AtomicU64,
    pub resubscribe_ms_last: AtomicU64,
}

impl Metrics {
    pub fn hold(&self, reason: HoldReason) {
        let counter = match reason {
            HoldReason::Waking => &self.holds_waking,
            HoldReason::Moving => &self.holds_moving,
            HoldReason::FailedOver => &self.holds_failed_over,
        };
        counter.fetch_add(1, Relaxed);
    }

    /// A session got its subscriptions back `ms` after it lost its upstream.
    pub fn resubscribed(&self, ms: u64) {
        self.resubscribes.fetch_add(1, Relaxed);
        self.resubscribe_ms_sum.fetch_add(ms, Relaxed);
        self.resubscribe_ms_last.store(ms, Relaxed);
    }

    pub fn render(&self) -> String {
        let mut out = String::new();
        let mut line = |name: &str, kind: &str, help: &str, labels: &str, value: u64| {
            let _ = writeln!(out, "# HELP ad4m_gateway_{name} {help}");
            let _ = writeln!(out, "# TYPE ad4m_gateway_{name} {kind}");
            let _ = writeln!(out, "ad4m_gateway_{name}{labels} {value}");
        };
        line(
            "connections_open",
            "gauge",
            "WebSocket sessions open",
            "",
            self.connections_open.load(Relaxed),
        );
        line(
            "connections_total",
            "counter",
            "WebSocket sessions opened",
            "",
            self.connections_total.load(Relaxed),
        );
        line(
            "http_requests_total",
            "counter",
            "HTTP requests proxied",
            "",
            self.http_requests.load(Relaxed),
        );
        line(
            "auth_refused_total",
            "counter",
            "Requests refused for their platform token",
            "",
            self.auth_refused.load(Relaxed),
        );
        line(
            "route_lookups_total",
            "counter",
            "Route lookups",
            "",
            self.route_lookups.load(Relaxed),
        );
        line(
            "route_cache_hits_total",
            "counter",
            "Route lookups answered from the cache",
            "",
            self.route_cache_hits.load(Relaxed),
        );
        line(
            "retries_total",
            "counter",
            "Attempts repeated after a 421 or a lost node",
            "",
            self.retries.load(Relaxed),
        );
        line(
            "overloaded_total",
            "counter",
            "Calls that ended Overloaded at the hold deadline",
            "",
            self.overloaded.load(Relaxed),
        );
        line(
            "resubscribes_total",
            "counter",
            "Sessions that replayed their subscriptions",
            "",
            self.resubscribes.load(Relaxed),
        );
        line(
            "resubscribe_ms_sum",
            "counter",
            "Milliseconds from losing the upstream to the replay's last reply",
            "",
            self.resubscribe_ms_sum.load(Relaxed),
        );
        line(
            "resubscribe_ms_last",
            "gauge",
            "The last resubscribe time in milliseconds",
            "",
            self.resubscribe_ms_last.load(Relaxed),
        );
        // One metric, three labels: HELP and TYPE once.
        let _ = writeln!(
            out,
            "# HELP ad4m_gateway_holds_total Hold rounds (one per wait before a retry), by reason"
        );
        let _ = writeln!(out, "# TYPE ad4m_gateway_holds_total counter");
        for (reason, counter) in [
            ("waking", &self.holds_waking),
            ("moving", &self.holds_moving),
            ("failed_over", &self.holds_failed_over),
        ] {
            let _ = writeln!(
                out,
                "ad4m_gateway_holds_total{{reason=\"{reason}\"}} {}",
                counter.load(Relaxed)
            );
        }
        out
    }
}

/// The gateway's text, then the metrics of `other` that the gateway text does not already
/// declare (a `# TYPE` line twice makes Prometheus reject the scrape). A metric's lines are the
/// ones after its `# HELP` or `# TYPE` line.
pub fn merge(own: &str, other: &str) -> String {
    let declared: HashSet<&str> = own
        .lines()
        .filter_map(|l| l.strip_prefix("# TYPE "))
        .filter_map(|l| l.split(' ').next())
        .collect();
    let mut out = own.to_string();
    if !out.ends_with('\n') {
        out.push('\n');
    }
    let mut skipping = false;
    for line in other.lines() {
        let name = line
            .strip_prefix("# TYPE ")
            .or_else(|| line.strip_prefix("# HELP "))
            .and_then(|l| l.split(' ').next());
        if let Some(name) = name {
            skipping = declared.contains(name);
        }
        if !skipping {
            out.push_str(line);
            out.push('\n');
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_counters_render_as_prometheus_text() {
        let m = Metrics::default();
        m.connections_open.store(3, Relaxed);
        m.hold(HoldReason::Moving);
        m.resubscribed(120);
        let text = m.render();
        assert!(text.contains("ad4m_gateway_connections_open 3\n"), "{text}");
        assert!(text.contains("ad4m_gateway_holds_total{reason=\"moving\"} 1\n"));
        assert!(text.contains("ad4m_gateway_holds_total{reason=\"waking\"} 0\n"));
        assert!(text.contains("ad4m_gateway_resubscribe_ms_last 120\n"));
        assert_eq!(text.matches("# TYPE ad4m_gateway_holds_total").count(), 1);
    }

    #[test]
    fn a_merge_keeps_each_metric_declared_once() {
        let own = "# HELP a x\n# TYPE a counter\na 1\n";
        let other = "# HELP a y\n# TYPE a counter\na 5\n# HELP b z\n# TYPE b gauge\nb 2\n";
        let merged = merge(own, other);
        assert_eq!(merged.matches("# TYPE a ").count(), 1, "{merged}");
        assert!(merged.contains("b 2\n"));
        assert!(
            !merged.contains("a 5"),
            "the gateway's own series wins: {merged}"
        );
    }
}
