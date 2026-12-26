//! Tells the Coasys platform when a person joins or leaves an instance of this node.
//!
//! Inside an instance executor a person is the executor's own tenant (`host.tenants`). The
//! platform keeps one state per account: `active` once the person joined, `detached` once the
//! person left or was removed. The reporter looks at every running instance each
//! [`POLL_EVERY`], compares what it sees with what the platform last accepted, and sends one
//! `POST /v1/internal/tenant-state` for each difference ([`super::platform`]).
//!
//! What the platform accepted is kept in `platform-reports.json` in the data root, so a restart
//! sends nothing twice and loses nothing: a report that did not arrive is still a difference
//! after the restart. A person that was `active` and is no longer listed (the executor deletes
//! the row of a removed person) counts as `detached`.
//!
//! The platform decides `held` and `released` itself (it asks the directory), so the node never
//! reports them. A report the platform refuses for good (a transition it does not allow, bad
//! credentials) is kept as accepted, so it is not sent again. A report that failed because the
//! platform was not reachable, or got a 404 (`unknown-account` and `no-executor` can change
//! later, and a wrong URL must not count as answered), is not kept: it is sent again with a
//! growing pause, up to five minutes. Every
//! refusal is logged at `warn` with the instance, the DID, the state and the platform's answer.

use super::platform::{PlatformClient, PlatformLink, ReportError};
use super::supervisor::Supervisor;
use crate::shard::rpc::ShardRpc;
use crate::svc_kit::Backoff;
use serde_json::json;
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};

const FILE: &str = "platform-reports.json";
const CALL_LIMIT: Duration = Duration::from_secs(15);
/// How often the node looks at the people on its instances.
const POLL_EVERY: Duration = Duration::from_secs(5);

/// Per instance, per person (the account DID): the state the platform last answered for.
pub type Acked = BTreeMap<String, BTreeMap<String, String>>;

/// A person as `host.tenants` lists them: the account DID and the state.
pub type Seen = (String, String);

/// The states to report for one instance: the people whose state differs from `acked`.
pub fn due(seen: &[Seen], acked: &BTreeMap<String, String>) -> Vec<Seen> {
    let mut wanted: BTreeMap<&str, &str> = BTreeMap::new();
    for (did, state) in seen {
        match state.as_str() {
            "active" => {
                wanted.insert(did, "active");
            }
            "detached" => {
                wanted.insert(did, "detached");
            }
            // Pending, held and leaving: the person is not yet or no longer in a state the
            // platform tracks from the node. `deleted` rows are not listed at all.
            _ => {}
        }
    }
    for (did, state) in acked {
        if state == "active" && !seen.iter().any(|(d, _)| d == did) {
            wanted.insert(did, "detached");
        }
    }
    wanted
        .into_iter()
        .filter(|(did, state)| acked.get(*did).map(String::as_str) != Some(*state))
        .map(|(did, state)| (did.to_string(), state.to_string()))
        .collect()
}

struct Retry {
    failures: u32,
    not_before: Instant,
}

pub struct Reporter {
    client: PlatformClient,
    file: PathBuf,
    acked: Acked,
    retry: BTreeMap<(String, String), Retry>,
    backoff: Backoff,
}

impl Reporter {
    /// Reads `platform-reports.json` of `data_root`; a missing or unreadable file starts empty.
    pub fn new(link: PlatformLink, data_root: &Path, backoff: Backoff) -> Reporter {
        let file = data_root.join(FILE);
        let acked = std::fs::read(&file)
            .ok()
            .and_then(|bytes| serde_json::from_slice(&bytes).ok())
            .unwrap_or_default();
        Reporter {
            client: PlatformClient::new(link),
            file,
            acked,
            retry: BTreeMap::new(),
            backoff,
        }
    }

    fn save(&self) {
        let tmp = self.file.with_extension("json.tmp");
        let written = serde_json::to_vec(&self.acked)
            .map_err(|e| e.to_string())
            .and_then(|bytes| std::fs::write(&tmp, bytes).map_err(|e| e.to_string()))
            .and_then(|()| std::fs::rename(&tmp, &self.file).map_err(|e| e.to_string()));
        if let Err(e) = written {
            log::warn!("node: could not store {}: {e}", self.file.display());
        }
    }

    /// One pass over what the instances list: sends every report that is due and not waiting
    /// for a retry. Returns how many reports the platform answered.
    pub async fn pass(&mut self, observed: &[(String, Vec<Seen>)]) -> usize {
        let mut answered = 0;
        for (instance, seen) in observed {
            let acked = self.acked.get(instance).cloned().unwrap_or_default();
            for (did, state) in due(seen, &acked) {
                let key = (instance.clone(), did.clone());
                if self
                    .retry
                    .get(&key)
                    .is_some_and(|r| r.not_before > Instant::now())
                {
                    continue;
                }
                match self.client.report_tenant_state(&did, &state).await {
                    Ok(()) => {}
                    Err(ReportError::Rejected(why)) => {
                        log::warn!(
                            "node: the platform refused the report for good: instance {instance}, did {did}, state {state}: {why}"
                        );
                    }
                    Err(ReportError::Retry(why)) => {
                        let failures = self.retry.get(&key).map_or(0, |r| r.failures) + 1;
                        let pause = self.backoff.delay(failures);
                        log::warn!(
                            "node: the platform did not take the report: instance {instance}, did {did}, state {state}, again in {pause:?}: {why}"
                        );
                        self.retry.insert(
                            key,
                            Retry {
                                failures,
                                not_before: Instant::now() + pause,
                            },
                        );
                        continue;
                    }
                }
                self.retry.remove(&key);
                self.acked
                    .entry(instance.clone())
                    .or_default()
                    .insert(did, state);
                self.save();
                answered += 1;
            }
        }
        answered
    }
}

/// The people on one running instance, as its executor lists them.
async fn list_people(api_port: u16, credential: &str) -> Result<Vec<Seen>, String> {
    let url = format!(
        "ws://127.0.0.1:{api_port}/api/v1/ws?token={}",
        urlencoding::encode(credential)
    );
    let mut socket = ShardRpc::open(&url).await?;
    let listed = socket.call("host.tenants", json!({}), CALL_LIMIT).await;
    socket.close().await;
    let listed = listed?;
    Ok(listed
        .as_array()
        .map(|all| {
            all.iter()
                .filter_map(|p| {
                    Some((
                        p["didScid"].as_str()?.to_string(),
                        p["state"].as_str()?.to_string(),
                    ))
                })
                .collect()
        })
        .unwrap_or_default())
}

/// Runs for the life of the node agent.
pub async fn run(supervisor: Arc<Supervisor>, link: PlatformLink, data_root: PathBuf) {
    let backoff = Backoff {
        first_ms: 1_000,
        max_ms: 300_000,
        stable_run_ms: 0,
    };
    let mut reporter = Reporter::new(link, &data_root, backoff);
    loop {
        let mut observed = Vec::new();
        for (instance, api_port, credential) in supervisor.endpoints() {
            match list_people(api_port, &credential).await {
                Ok(people) => observed.push((instance, people)),
                Err(e) => log::debug!("node: could not list the people of {instance}: {e}"),
            }
        }
        reporter.pass(&observed).await;
        tokio::time::sleep(POLL_EVERY).await;
    }
}

#[cfg(test)]
mod tests;
