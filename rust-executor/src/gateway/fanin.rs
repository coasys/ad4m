//! `/metrics` of the gateway: its own counters in the Prometheus text format.

use super::router::HoldReason;
use std::fmt::Write;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// What the gateway counts. All fields count since the process started.
#[derive(Default)]
pub struct Metrics {
    pub connections_open: AtomicU64,
    pub connections_total: AtomicU64,
    pub http_requests: AtomicU64,
    pub route_cache_hits: AtomicU64,
    pub route_lookups: AtomicU64,
    pub retries: AtomicU64,
    pub holds_starting: AtomicU64,
    pub holds_moving: AtomicU64,
    pub holds_failed_over: AtomicU64,
    pub overloaded: AtomicU64,
}

impl Metrics {
    pub fn hold(&self, reason: HoldReason) {
        let counter = match reason {
            HoldReason::Starting => &self.holds_starting,
            HoldReason::Moving => &self.holds_moving,
            HoldReason::FailedOver => &self.holds_failed_over,
        };
        counter.fetch_add(1, Relaxed);
    }

    pub fn render(&self) -> String {
        let mut out = String::new();
        let mut line = |name: &str, kind: &str, help: &str, value: u64| {
            let _ = writeln!(out, "# HELP ad4m_gateway_{name} {help}");
            let _ = writeln!(out, "# TYPE ad4m_gateway_{name} {kind}");
            let _ = writeln!(out, "ad4m_gateway_{name} {value}");
        };
        line(
            "connections_open",
            "gauge",
            "WebSocket sessions open",
            self.connections_open.load(Relaxed),
        );
        line(
            "connections_total",
            "counter",
            "WebSocket sessions opened",
            self.connections_total.load(Relaxed),
        );
        line(
            "http_requests_total",
            "counter",
            "HTTP requests proxied",
            self.http_requests.load(Relaxed),
        );
        line(
            "route_lookups_total",
            "counter",
            "Route lookups",
            self.route_lookups.load(Relaxed),
        );
        line(
            "route_cache_hits_total",
            "counter",
            "Route lookups answered from the cache",
            self.route_cache_hits.load(Relaxed),
        );
        line(
            "retries_total",
            "counter",
            "Attempts repeated after a 421 or a lost node",
            self.retries.load(Relaxed),
        );
        line(
            "overloaded_total",
            "counter",
            "Calls that ended Overloaded at the hold deadline",
            self.overloaded.load(Relaxed),
        );
        // One metric, three labels: HELP and TYPE once.
        let _ = writeln!(
            out,
            "# HELP ad4m_gateway_holds_total Hold rounds (one per wait before a retry), by reason"
        );
        let _ = writeln!(out, "# TYPE ad4m_gateway_holds_total counter");
        for (reason, counter) in [
            ("starting", &self.holds_starting),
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_counters_render_as_prometheus_text() {
        let m = Metrics::default();
        m.connections_open.store(3, Relaxed);
        m.hold(HoldReason::Moving);
        let text = m.render();
        assert!(text.contains("ad4m_gateway_connections_open 3\n"), "{text}");
        assert!(text.contains("ad4m_gateway_holds_total{reason=\"moving\"} 1\n"));
        assert!(text.contains("ad4m_gateway_holds_total{reason=\"starting\"} 0\n"));
        assert_eq!(text.matches("# TYPE ad4m_gateway_holds_total").count(), 1);
    }
}
