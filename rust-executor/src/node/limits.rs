//! Limits per tenant: memory, threads and file descriptors.
//!
//! A limit is enforced by the kernel or it is reported as not enforced. Nothing here watches a
//! child and kills it for being big.
//!
//! - **Memory and threads** are cgroup v2 limits (`memory.max`, `memory.swap.max`, `pids.max`)
//!   of a transient user scope (`systemd-run --user --scope`). They need a systemd user manager
//!   that delegates the `memory` and `pids` controllers. [`Capability::probe`] proves it by
//!   starting a scope and reading the limits back from the cgroup files; if that fails, the
//!   limits are reported as not enforced, with the reason.
//! - **File descriptors** are `RLIMIT_NOFILE` set by `prlimit` before it execs the executor.
//!   They need no cgroup.
//!
//! Both wrappers exec the executor, so the tenant unit's child pid stays the executor's. A
//! tenant over its memory limit is killed by the kernel; systemd keeps the scope as `failed`
//! with `Result=oom-kill`, which [`take_unit_result`] reads.

use serde::{Deserialize, Serialize};
use std::process::Stdio;
use tokio::process::Command;

/// What one tenant may use. `None` is no limit.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TenantLimits {
    /// Resident memory plus page cache of the tenant's process tree, in MiB. Swap is off.
    pub memory_mb: Option<u64>,
    /// Tasks (threads and processes) the tenant may have.
    pub threads: Option<u32>,
    /// Open file descriptors per process.
    pub fds: Option<u64>,
}

impl TenantLimits {
    pub fn is_empty(&self) -> bool {
        self.memory_mb.is_none() && self.threads.is_none() && self.fds.is_none()
    }
}

/// Which limits a launch enforces, and why not.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Enforcement {
    pub memory: bool,
    pub threads: bool,
    pub fds: bool,
    /// Why a limit that was asked for is not enforced.
    pub not_enforced: Vec<String>,
}

/// What this machine and user can enforce.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Capability {
    /// `Ok` when a probe scope read its `memory.max` and `pids.max` back.
    pub cgroups: Result<(), String>,
    pub prlimit: bool,
}

impl Capability {
    /// Starts a scope with a memory and a task limit and reads both back from its cgroup.
    pub async fn probe() -> Capability {
        Capability {
            cgroups: probe_cgroups().await,
            prlimit: which("prlimit").await,
        }
    }

    /// A machine that enforces nothing, for tests of the report.
    pub fn none(reason: &str) -> Capability {
        Capability {
            cgroups: Err(reason.to_string()),
            prlimit: false,
        }
    }
}

async fn which(program: &str) -> bool {
    Command::new(program)
        .arg("--version")
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .await
        .map(|s| s.success())
        .unwrap_or(false)
}

async fn probe_cgroups() -> Result<(), String> {
    let script = "p=$(sed 's/^0:://' /proc/self/cgroup); \
                  echo \"$(cat /sys/fs/cgroup$p/memory.max) $(cat /sys/fs/cgroup$p/pids.max) \
                  $(cat /sys/fs/cgroup$p/memory.swap.max)\"";
    let out = Command::new("systemd-run")
        .args([
            "--user",
            "--scope",
            "-q",
            "-p",
            "MemoryMax=64M",
            "-p",
            "MemorySwapMax=0",
            "-p",
            "TasksMax=64",
            "--",
            "sh",
            "-c",
            script,
        ])
        .stdin(Stdio::null())
        .stderr(Stdio::piped())
        .output()
        .await
        .map_err(|e| format!("systemd-run is not available: {e}"))?;
    if !out.status.success() {
        return Err(format!(
            "systemd-run --user --scope failed ({}): {}",
            out.status,
            String::from_utf8_lossy(&out.stderr).trim()
        ));
    }
    let text = String::from_utf8_lossy(&out.stdout);
    if text.trim() == "67108864 64 0" {
        Ok(())
    } else {
        Err(format!(
            "the probe scope did not carry the limits (memory.max, pids.max, memory.swap.max read back as {:?})",
            text.trim()
        ))
    }
}

/// How to start one tenant's executor under `limits`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Launch {
    /// The wrapper command, program first. Empty: no wrapper.
    pub launcher: Vec<String>,
    /// The scope's unit name, when the launch makes one.
    pub unit: Option<String>,
    pub enforcement: Enforcement,
}

/// The wrapper that enforces what `capability` can of `limits`. `unit` names the scope
/// (`<unit>.scope`), unique per start.
pub fn launch(limits: &TenantLimits, capability: &Capability, unit: &str) -> Launch {
    let mut launcher: Vec<String> = Vec::new();
    let mut enforcement = Enforcement::default();
    let mut scope_unit = None;

    if limits.memory_mb.is_some() || limits.threads.is_some() {
        match &capability.cgroups {
            Ok(()) => {
                launcher.extend(
                    ["systemd-run", "--user", "--scope", "-q", "--unit", unit]
                        .iter()
                        .map(|s| s.to_string()),
                );
                if let Some(mb) = limits.memory_mb {
                    launcher.extend([
                        "-p".to_string(),
                        format!("MemoryMax={mb}M"),
                        "-p".to_string(),
                        "MemorySwapMax=0".to_string(),
                        // One killed process takes the whole scope down: a tenant that hit
                        // its limit is stopped, not left half alive.
                        "-p".to_string(),
                        "OOMPolicy=kill".to_string(),
                    ]);
                    enforcement.memory = true;
                }
                if let Some(threads) = limits.threads {
                    launcher.extend(["-p".to_string(), format!("TasksMax={threads}")]);
                    enforcement.threads = true;
                }
                launcher.push("--".to_string());
                scope_unit = Some(unit.to_string());
            }
            Err(reason) => {
                for (asked, name) in [
                    (limits.memory_mb.is_some(), "memory"),
                    (limits.threads.is_some(), "threads"),
                ] {
                    if asked {
                        enforcement.not_enforced.push(format!(
                            "{name}: not enforced, cgroups are not usable: {reason}"
                        ));
                    }
                }
            }
        }
    }
    if let Some(fds) = limits.fds {
        if capability.prlimit {
            launcher.extend(["prlimit".to_string(), format!("--nofile={fds}")]);
            enforcement.fds = true;
        } else {
            enforcement
                .not_enforced
                .push("fds: not enforced, prlimit is not installed".to_string());
        }
    }
    Launch {
        launcher,
        unit: scope_unit,
        enforcement,
    }
}

/// What systemd recorded of a finished scope (`Result`: `success`, `oom-kill`, `signal`, ...),
/// and forget the unit. `None` when systemd holds no such unit (a scope that ended cleanly is
/// gone).
pub async fn take_unit_result(unit: &str) -> Option<String> {
    let name = format!("{unit}.scope");
    let shown = Command::new("systemctl")
        .args(["--user", "show", &name, "-p", "LoadState", "-p", "Result"])
        .stdin(Stdio::null())
        .stderr(Stdio::null())
        .output()
        .await
        .ok()?;
    let text = String::from_utf8_lossy(&shown.stdout).into_owned();
    let field = |key: &str| {
        text.lines()
            .find_map(|l| l.strip_prefix(&format!("{key}=")))
            .map(|v| v.trim().to_string())
    };
    if field("LoadState").as_deref() == Some("not-found") {
        return None;
    }
    let result = field("Result");
    // A failed scope stays loaded until it is reset.
    let _ = Command::new("systemctl")
        .args(["--user", "reset-failed", &name])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .await;
    result
}

/// The resident set of a process, in KiB, from `/proc/<pid>/status`.
pub fn rss_kb(pid: u32) -> Option<u64> {
    let status = std::fs::read_to_string(format!("/proc/{pid}/status")).ok()?;
    status
        .lines()
        .find_map(|l| l.strip_prefix("VmRSS:"))
        .and_then(|v| v.trim().trim_end_matches("kB").trim().parse().ok())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cgroups_ok() -> Capability {
        Capability {
            cgroups: Ok(()),
            prlimit: true,
        }
    }

    #[test]
    fn limits_become_a_scope_and_a_prlimit_when_the_machine_can() {
        let l = launch(
            &TenantLimits {
                memory_mb: Some(512),
                threads: Some(300),
                fds: Some(2048),
            },
            &cgroups_ok(),
            "ad4m-tenant-a-1",
        );
        assert_eq!(
            l.launcher.join(" "),
            "systemd-run --user --scope -q --unit ad4m-tenant-a-1 -p MemoryMax=512M \
             -p MemorySwapMax=0 -p OOMPolicy=kill -p TasksMax=300 -- prlimit --nofile=2048"
        );
        assert_eq!(l.unit.as_deref(), Some("ad4m-tenant-a-1"));
        assert!(l.enforcement.memory && l.enforcement.threads && l.enforcement.fds);
        assert!(l.enforcement.not_enforced.is_empty());
    }

    #[test]
    fn a_limit_the_machine_cannot_enforce_is_reported_and_not_faked() {
        let l = launch(
            &TenantLimits {
                memory_mb: Some(512),
                threads: Some(300),
                fds: Some(2048),
            },
            &Capability::none("no user manager"),
            "u",
        );
        assert!(l.launcher.is_empty());
        assert_eq!(l.unit, None);
        assert!(!l.enforcement.memory && !l.enforcement.threads && !l.enforcement.fds);
        assert_eq!(l.enforcement.not_enforced.len(), 3);
        assert!(l.enforcement.not_enforced[0].contains("no user manager"));
    }

    #[test]
    fn no_limits_mean_no_wrapper() {
        let l = launch(&TenantLimits::default(), &cgroups_ok(), "u");
        assert!(l.launcher.is_empty() && l.unit.is_none());
        assert_eq!(l.enforcement, Enforcement::default());
    }
}
