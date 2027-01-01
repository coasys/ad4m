//! Bound mount reads before any mirror writes (initial mount, sync and restore).
use std::{collections::HashMap, future::Future, sync::Arc, time::Duration};

use anyhow::Result;
use serde::Serialize;

use super::error::LanguageError;
use super::LanguageController;

/// The language API does not expose a cell id. Name the language, not a guessed cell.
#[derive(Debug, Serialize, thiserror::Error)]
#[serde(
    tag = "kind",
    rename_all = "camelCase",
    rename_all_fields = "camelCase"
)]
pub(crate) enum MountError {
    #[error("CellError(InitTimeout): language {language_address} did not initialize after {after_ms} ms ({attempts} attempts)")]
    CellInitTimeout {
        language_address: String,
        after_ms: u64,
        attempts: usize,
    },
    #[error("MountReadTimeout: language {language_address} timed out reading the mount after {after_ms} ms")]
    ReadTimeout {
        language_address: String,
        after_ms: u64,
    },
    /// Review finding 6: a read that timed out has not settled yet; no
    /// second read starts beside it.
    #[error("MountReadStillRunning: language {language_address} is still answering a mount read started {since_ms} ms ago")]
    ReadStillRunning {
        language_address: String,
        since_ms: u64,
    },
}

/// The mount reads and installs in flight, keyed by language address
/// (review finding 6: single flight per language). A read that times out
/// keeps its entry until the underlying call settles: the timeout does not
/// cancel a language or Holochain call, so the next tick must not start
/// another one beside it. The read task owns the entry even when its caller
/// is cancelled. Owned by `LanguageController` (its `mount_flights` field),
/// not process-wide statics.
#[derive(Clone, Default)]
pub(super) struct MountFlights {
    /// Languages with a mount read in flight, and when it started.
    reads: Arc<std::sync::Mutex<HashMap<String, std::time::Instant>>>,
    /// Languages with a mount install in flight.
    installs: Arc<std::sync::Mutex<HashMap<String, InstallFlight>>>,
    /// Ids the join/forget protocol tells two flights of one address apart.
    next_id: Arc<std::sync::atomic::AtomicU64>,
    /// A test plants the next flight for one address in the moment a waiter
    /// has observed its result and has not yet dropped the flight it joined.
    #[cfg(test)]
    before_forget: Arc<std::sync::Mutex<Option<(String, fn(&MountFlights, &str))>>>,
}

/// Clears a language's in-flight entry when dropped.
struct InFlight {
    language: String,
    reads: Arc<std::sync::Mutex<HashMap<String, std::time::Instant>>>,
}

impl InFlight {
    fn begin(flights: &MountFlights, language: &str) -> Result<Self> {
        let mut reads = flights.reads.lock().unwrap();
        if let Some(started) = reads.get(language) {
            log::debug!(
                "mount read for {language} is still running after {} ms; no second read started",
                started.elapsed().as_millis()
            );
            return Err(MountError::ReadStillRunning {
                language_address: language.to_owned(),
                since_ms: started.elapsed().as_millis() as u64,
            }
            .into());
        }
        reads.insert(language.to_owned(), std::time::Instant::now());
        Ok(InFlight {
            language: language.to_owned(),
            reads: flights.reads.clone(),
        })
    }
}

impl Drop for InFlight {
    fn drop(&mut self) {
        self.reads.lock().unwrap().remove(&self.language);
    }
}

// One end-to-end budget for shapes plus snapshot, on every mount read path.
// Activation waits the same length for a language install.
pub(crate) const MOUNT_READ_TIMEOUT: Duration = Duration::from_secs(75);

/// Why [`load_language_for_mount`] did not finish.
#[derive(Debug)]
pub(crate) enum MountInstallWait {
    /// The install is still running. The next call joins that same task.
    StillLoading,
    /// The install finished with `message`. The next call starts another.
    Failed(String),
}

struct InstallFlight {
    id: u64,
    rx: tokio::sync::watch::Receiver<Option<Result<(), String>>>,
}

impl MountFlights {
    fn next_flight_id(&self) -> u64 {
        self.next_id
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }

    /// Drop `address` only while it still names flight `id`. A waiter that
    /// finishes must not delete a newer flight another caller already started.
    fn forget_flight(&self, address: &str, id: u64) {
        #[cfg(test)]
        {
            let hook = self.before_forget.lock().unwrap().take();
            if let Some((hook_address, hook)) = hook {
                if hook_address == address {
                    hook(self, address);
                } else {
                    *self.before_forget.lock().unwrap() = Some((hook_address, hook));
                }
            }
        }
        let mut installs = self.installs.lock().unwrap();
        if installs.get(address).is_some_and(|flight| flight.id == id) {
            installs.remove(address);
        }
    }

    async fn join_language_install<F, Fut>(
        &self,
        address: &str,
        budget: Duration,
        start: F,
    ) -> Result<(), MountInstallWait>
    where
        F: FnOnce() -> Fut + Send + 'static,
        Fut: std::future::Future<Output = Result<(), String>> + Send + 'static,
    {
        let (flight_id, mut rx) = {
            let mut installs = self.installs.lock().unwrap();
            if let Some(flight) = installs.get(address) {
                let joined = (flight.id, flight.rx.clone());
                drop(start);
                joined
            } else {
                let id = self.next_flight_id();
                let (tx, rx) = tokio::sync::watch::channel(None);
                tokio::spawn(async move {
                    // A panicking install must still report through `tx`:
                    // dropped unsent, the flight's waiters would see no result
                    // and every later call would join the dead flight forever.
                    let outcome = match tokio::spawn(start()).await {
                        Ok(result) => result,
                        Err(_) => Err("language install panicked".to_string()),
                    };
                    let _ = tx.send(Some(outcome));
                });
                installs.insert(address.to_string(), InstallFlight { id, rx: rx.clone() });
                (id, rx)
            }
        };
        let sleep = tokio::time::sleep(budget);
        tokio::pin!(sleep);
        loop {
            if let Some(result) = rx.borrow().clone() {
                self.forget_flight(address, flight_id);
                return result.map_err(MountInstallWait::Failed);
            }
            tokio::select! {
                _ = rx.changed() => {}
                _ = &mut sleep => {
                    if let Some(result) = rx.borrow().clone() {
                        self.forget_flight(address, flight_id);
                        return result.map_err(MountInstallWait::Failed);
                    }
                    return Err(MountInstallWait::StillLoading);
                }
            }
        }
    }

    /// [`LanguageController::read_mount`] with its budget: one read per
    /// language at a time. The read runs in a task with no deadline of its
    /// own. That task holds the in-flight entry until it settles, even if
    /// the caller is cancelled or its budget ends first. The budget limits
    /// the caller's wait (`ReadTimeout`).
    async fn read_single_flight<T, F, Fut>(
        &self,
        language: &str,
        read: F,
        budget: Duration,
        backoff: Duration,
    ) -> Result<T>
    where
        F: FnMut() -> Fut + Send + 'static,
        Fut: Future<Output = Result<T, LanguageError>> + Send + 'static,
        T: Send + 'static,
    {
        let in_flight = InFlight::begin(self, language)?;
        let saw_init_timeout = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let attempts = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let running_read = read_retrying(
            language.to_owned(),
            read,
            backoff,
            saw_init_timeout.clone(),
            attempts.clone(),
        );
        let mut running = tokio::spawn(async move {
            let _in_flight = in_flight;
            running_read.await
        });
        match tokio::time::timeout(budget, &mut running).await {
            Ok(result) => result?,
            Err(_) => {
                // Dropping a JoinHandle detaches the read; only its completion releases admission.
                log::warn!(
                    "mount read for {language} exceeded its wait budget; keeping it in flight"
                );
                let after_ms = budget.as_millis() as u64;
                let attempts = attempts.load(std::sync::atomic::Ordering::SeqCst);
                Err(
                    if saw_init_timeout.load(std::sync::atomic::Ordering::SeqCst) {
                        MountError::CellInitTimeout {
                            language_address: language.to_owned(),
                            after_ms,
                            attempts,
                        }
                    } else {
                        MountError::ReadTimeout {
                            language_address: language.to_owned(),
                            after_ms,
                        }
                    }
                    .into(),
                )
            }
        }
    }
}

impl LanguageController {
    /// Install `address` if it is not loaded, waiting at most
    /// [`MOUNT_READ_TIMEOUT`]. A call that times out leaves the install in
    /// flight; the next call joins it instead of starting another. A finished
    /// error is dropped from the map so the next call retries.
    pub(crate) async fn load_language_for_mount(
        &self,
        address: &str,
    ) -> Result<(), MountInstallWait> {
        let this = self.clone();
        let address_owned = address.to_string();
        self.mount_flights
            .join_language_install(address, MOUNT_READ_TIMEOUT, move || {
                let (this, address_owned) = (this.clone(), address_owned.clone());
                async move {
                    this.language_by_ref(&address_owned)
                        .await
                        .map(|_| ())
                        .map_err(|e| e.to_string())
                }
            })
            .await
    }

    pub(crate) async fn read_mount<T, F, Fut>(&self, language: &str, read: F) -> Result<T>
    where
        F: FnMut() -> Fut + Send + 'static,
        Fut: Future<Output = Result<T, LanguageError>> + Send + 'static,
        T: Send + 'static,
    {
        self.mount_flights
            .read_single_flight(language, read, MOUNT_READ_TIMEOUT, Duration::from_secs(1))
            .await
    }
}

/// The retry loop of a mount read, with no deadline (`read_single_flight`
/// sets it): a `CellError(InitTimeout)` is retried up to three times.
async fn read_retrying<T, F, Fut>(
    language: String,
    mut read: F,
    backoff: Duration,
    saw_init_timeout: std::sync::Arc<std::sync::atomic::AtomicBool>,
    attempts: std::sync::Arc<std::sync::atomic::AtomicUsize>,
) -> Result<T>
where
    F: FnMut() -> Fut,
    Fut: Future<Output = Result<T, LanguageError>>,
{
    use std::sync::atomic::Ordering;
    let start = tokio::time::Instant::now();
    loop {
        let attempt = attempts.fetch_add(1, Ordering::SeqCst) + 1;
        match read().await {
            Ok(value) => return Ok(value),
            Err(LanguageError::RuntimeError { message, .. })
                if message.contains("CellError(InitTimeout)") =>
            {
                saw_init_timeout.store(true, Ordering::SeqCst);
                if attempt == 3 {
                    return Err(MountError::CellInitTimeout {
                        language_address: language,
                        after_ms: start.elapsed().as_millis() as u64,
                        attempts: attempt,
                    }
                    .into());
                }
                tokio::time::sleep(backoff * attempt as u32).await;
            }
            Err(error) => return Err(error.into()),
        }
    }
}

/// The retry and deadline policy of [`read_single_flight`] without the
/// single-flight entry, for the policy tests: on the deadline the read is
/// dropped.
#[cfg(test)]
async fn read_with_policy<T, F, Fut>(
    language: &str,
    read: F,
    budget: Duration,
    backoff: Duration,
) -> Result<T>
where
    F: FnMut() -> Fut,
    Fut: Future<Output = Result<T, LanguageError>>,
{
    let saw_init_timeout = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    let attempts = std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let running = read_retrying(
        language.to_owned(),
        read,
        backoff,
        saw_init_timeout.clone(),
        attempts.clone(),
    );
    match tokio::time::timeout(budget, running).await {
        Ok(result) => result,
        Err(_) => {
            let after_ms = budget.as_millis() as u64;
            Err(
                if saw_init_timeout.load(std::sync::atomic::Ordering::SeqCst) {
                    MountError::CellInitTimeout {
                        language_address: language.to_owned(),
                        after_ms,
                        attempts: attempts.load(std::sync::atomic::Ordering::SeqCst),
                    }
                } else {
                    MountError::ReadTimeout {
                        language_address: language.to_owned(),
                        after_ms,
                    }
                }
                .into(),
            )
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::{cell::Cell, future::pending};
    use tokio::time::{sleep, timeout, Instant};

    fn init_error() -> LanguageError {
        LanguageError::RuntimeError {
            address: "acorn".into(),
            message: "Conductor API error: CellError(InitTimeout)".into(),
        }
    }

    #[tokio::test(start_paused = true)]
    async fn pending_cell_read_returns_typed_deadline() {
        let calls = Cell::new(0);
        let result = timeout(
            Duration::from_secs(2),
            read_with_policy(
                "acorn",
                || {
                    calls.set(calls.get() + 1);
                    pending::<Result<(), LanguageError>>()
                },
                Duration::from_secs(1),
                Duration::from_millis(10),
            ),
        )
        .await
        .expect("mount read must settle before the outer watchdog");
        assert_eq!(calls.get(), 1, "an unsettled call must never be retried");
        assert!(matches!(
            result.unwrap_err().downcast_ref::<MountError>(),
            Some(MountError::ReadTimeout { after_ms: 1000, .. })
        ));
    }

    #[tokio::test(start_paused = true)]
    async fn transient_init_timeout_retries_then_succeeds() {
        let calls = Cell::new(0);
        let start = Instant::now();
        let result = read_with_policy(
            "acorn",
            || {
                calls.set(calls.get() + 1);
                std::future::ready(if calls.get() < 3 {
                    Err(init_error())
                } else {
                    Ok(42)
                })
            },
            Duration::from_secs(10),
            Duration::from_secs(1),
        )
        .await
        .unwrap();
        assert_eq!(result, 42);
        assert_eq!(calls.get(), 3);
        assert_eq!(start.elapsed(), Duration::from_secs(3));
    }

    #[tokio::test(start_paused = true)]
    async fn init_timeout_exhaustion_is_typed_and_capped() {
        let calls = Cell::new(0);
        let error = read_with_policy::<(), _, _>(
            "acorn",
            || {
                calls.set(calls.get() + 1);
                std::future::ready(Err(init_error()))
            },
            Duration::from_secs(10),
            Duration::from_secs(1),
        )
        .await
        .unwrap_err();
        assert_eq!(calls.get(), 3);
        let typed = error.downcast_ref::<MountError>().unwrap();
        assert_eq!(
            serde_json::to_value(typed).unwrap(),
            serde_json::json!({
                "kind": "cellInitTimeout", "languageAddress": "acorn", "afterMs": 3000, "attempts": 3
            })
        );
    }

    #[tokio::test(start_paused = true)]
    async fn deadline_is_shared_by_attempts_and_backoff() {
        let calls = Cell::new(0);
        let start = Instant::now();
        let error = read_with_policy::<(), _, _>(
            "acorn",
            || {
                calls.set(calls.get() + 1);
                async {
                    sleep(Duration::from_secs(2)).await;
                    Err(init_error())
                }
            },
            Duration::from_secs(4),
            Duration::from_secs(1),
        )
        .await
        .unwrap_err();
        assert!(matches!(
            error.downcast_ref::<MountError>(),
            Some(MountError::CellInitTimeout {
                after_ms: 4000,
                attempts: 2,
                ..
            })
        ));
        assert_eq!(calls.get(), 2);
        assert_eq!(start.elapsed(), Duration::from_secs(4));
    }

    #[tokio::test(start_paused = true)]
    async fn other_failures_are_not_retried_or_reclassified() {
        let calls = Cell::new(0);
        let error = read_with_policy::<(), _, _>(
            "acorn",
            || {
                calls.set(calls.get() + 1);
                std::future::ready(Err(LanguageError::SerializationError {
                    message: "invalid snapshot".into(),
                }))
            },
            Duration::from_secs(10),
            Duration::from_secs(1),
        )
        .await
        .unwrap_err();
        assert_eq!(calls.get(), 1);
        assert!(matches!(
            error.downcast_ref::<LanguageError>(),
            Some(LanguageError::SerializationError { .. })
        ));
    }

    /// Review finding 6: a read that never returns blocks no tick, and no
    /// later read starts beside it until it settles.
    #[tokio::test]
    async fn a_stuck_read_starts_no_second_read() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::sync::Arc;
        let language = format!("stuck-{}", uuid::Uuid::new_v4());
        let calls = Arc::new(AtomicUsize::new(0));
        let (release, released) = tokio::sync::oneshot::channel::<()>();
        let released = Arc::new(tokio::sync::Mutex::new(Some(released)));
        let read = {
            let calls = calls.clone();
            let released = released.clone();
            move || {
                let calls = calls.clone();
                let released = released.clone();
                async move {
                    calls.fetch_add(1, Ordering::SeqCst);
                    if let Some(rx) = released.lock().await.take() {
                        let _ = rx.await;
                    }
                    Ok::<u32, LanguageError>(1)
                }
            }
        };
        let flights = MountFlights::default();
        let first = flights
            .read_single_flight(
                &language,
                read.clone(),
                Duration::from_millis(50),
                Duration::from_millis(1),
            )
            .await
            .unwrap_err();
        assert!(matches!(
            first.downcast_ref::<MountError>(),
            Some(MountError::ReadTimeout { .. })
        ));
        for _ in 0..3 {
            let next = flights
                .read_single_flight(
                    &language,
                    read.clone(),
                    Duration::from_millis(50),
                    Duration::from_millis(1),
                )
                .await
                .unwrap_err();
            assert!(
                matches!(
                    next.downcast_ref::<MountError>(),
                    Some(MountError::ReadStillRunning { .. })
                ),
                "{next}"
            );
        }
        assert_eq!(calls.load(Ordering::SeqCst), 1, "a second read started");

        // Once the stuck call settles, the next read runs.
        release.send(()).unwrap();
        for _ in 0..100 {
            if !flights.reads.lock().unwrap().contains_key(&language) {
                break;
            }
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        let value = flights
            .read_single_flight(
                &language,
                read,
                Duration::from_secs(1),
                Duration::from_millis(1),
            )
            .await
            .unwrap();
        assert_eq!(value, 1);
        assert_eq!(calls.load(Ordering::SeqCst), 2);
    }

    /// A caller that runs out of budget leaves the install running. The next
    /// caller joins that task. Once the install finishes, the flight is
    /// gone and a later call may start another attempt.
    #[tokio::test]
    async fn a_timed_out_install_stays_in_flight_until_it_finishes() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::sync::Arc;

        let flights = MountFlights::default();
        let address = format!("install-{}", uuid::Uuid::new_v4());
        let starts = Arc::new(AtomicUsize::new(0));
        let gate = Arc::new(tokio::sync::Notify::new());
        let started = starts.clone();
        let release = gate.clone();
        let waiting = address.clone();
        let joining = flights.clone();
        let first = tokio::spawn(async move {
            joining
                .join_language_install(&waiting, Duration::from_secs(2), move || {
                    let started = started.clone();
                    let release = release.clone();
                    async move {
                        started.fetch_add(1, Ordering::SeqCst);
                        release.notified().await;
                        Ok(())
                    }
                })
                .await
        });
        tokio::time::timeout(Duration::from_secs(2), async {
            while starts.load(Ordering::SeqCst) == 0 {
                tokio::time::sleep(Duration::from_millis(5)).await;
            }
        })
        .await
        .expect("the install task did not start");

        let joined = address.clone();
        let second = flights
            .join_language_install(&joined, Duration::from_millis(40), || async {
                Err("a second install started".into())
            })
            .await;
        assert!(
            matches!(second, Err(super::MountInstallWait::StillLoading)),
            "a timed-out join started another install: {second:?}"
        );
        assert_eq!(starts.load(Ordering::SeqCst), 1);

        gate.notify_one();
        let finished = tokio::time::timeout(Duration::from_secs(2), first)
            .await
            .expect("the first caller did not settle")
            .unwrap();
        assert!(finished.is_ok(), "{finished:?}");
        // A finished install is not in flight: the map entry is gone, and
        // the next call may start another attempt.
        assert!(
            !flights.installs.lock().unwrap().contains_key(&address),
            "a finished install stayed in the map"
        );

        let again = address.clone();
        let restarted = Arc::new(AtomicUsize::new(0));
        let counted = restarted.clone();
        let next = flights
            .join_language_install(&again, Duration::from_secs(1), move || {
                let counted = counted.clone();
                async move {
                    counted.fetch_add(1, Ordering::SeqCst);
                    Ok(())
                }
            })
            .await;
        assert!(next.is_ok(), "{next:?}");
        assert_eq!(restarted.load(Ordering::SeqCst), 1);
    }

    /// An install whose task panics reports `Failed` through the result
    /// channel — dropped unsent, the waiters and every later call would join
    /// a dead flight. The cleared flight lets the next call install anew.
    #[tokio::test]
    async fn a_panicked_install_reports_failed_and_clears_the_flight() {
        let flights = MountFlights::default();
        let address = format!("install-panic-{}", uuid::Uuid::new_v4());
        let outcome = flights
            .join_language_install(&address, Duration::from_secs(1), || async {
                panic!("install died")
            })
            .await;
        assert!(
            matches!(outcome, Err(super::MountInstallWait::Failed(ref message)) if message.contains("panicked")),
            "{outcome:?}"
        );
        assert!(
            !flights.installs.lock().unwrap().contains_key(&address),
            "the panicked flight stayed in the map"
        );
        let retried = flights
            .join_language_install(&address, Duration::from_secs(1), || async { Ok(()) })
            .await;
        assert!(retried.is_ok(), "{retried:?}");
    }

    #[tokio::test]
    async fn a_failed_install_is_retried_by_the_next_call() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::sync::Arc;

        let flights = MountFlights::default();
        let address = format!("install-fail-{}", uuid::Uuid::new_v4());
        let failed = flights
            .join_language_install(&address, Duration::from_secs(1), || async {
                Err("nope".into())
            })
            .await;
        assert!(matches!(
            failed,
            Err(super::MountInstallWait::Failed(message)) if message == "nope"
        ));
        let starts = Arc::new(AtomicUsize::new(0));
        let counted = starts.clone();
        let retried = flights
            .join_language_install(&address, Duration::from_secs(1), move || {
                let counted = counted.clone();
                async move {
                    counted.fetch_add(1, Ordering::SeqCst);
                    Ok(())
                }
            })
            .await;
        assert!(retried.is_ok(), "{retried:?}");
        assert_eq!(starts.load(Ordering::SeqCst), 1);
    }

    static PLANTED_FLIGHT: std::sync::Mutex<Option<(String, u64)>> = std::sync::Mutex::new(None);

    /// Runs while a waiter has observed its result and has not yet dropped
    /// the flight it joined. Stores a different flight at the same address.
    fn plant_newer_flight(flights: &MountFlights, address: &str) {
        let id = flights.next_flight_id();
        let (_tx, rx) = tokio::sync::watch::channel(None::<Result<(), String>>);
        flights
            .installs
            .lock()
            .unwrap()
            .insert(address.to_string(), InstallFlight { id, rx });
        *PLANTED_FLIGHT.lock().unwrap() = Some((address.to_string(), id));
    }

    /// A waiter must drop only the flight it joined. A newer flight stored
    /// for the same address while that waiter finishes stays in the map.
    #[tokio::test]
    async fn a_finished_waiter_does_not_drop_a_newer_flight() {
        let flights = MountFlights::default();
        let address = format!("install-flight-{}", uuid::Uuid::new_v4());
        *flights.before_forget.lock().unwrap() = Some((address.clone(), plant_newer_flight));
        let failed = flights
            .join_language_install(&address, Duration::from_secs(1), || async {
                Err("gone".into())
            })
            .await;
        *flights.before_forget.lock().unwrap() = None;
        assert!(
            matches!(failed, Err(super::MountInstallWait::Failed(ref message)) if message == "gone"),
            "{failed:?}"
        );
        let planted = PLANTED_FLIGHT.lock().unwrap().clone();
        let still = flights
            .installs
            .lock()
            .unwrap()
            .get(&address)
            .map(|flight| flight.id);
        flights.installs.lock().unwrap().remove(&address);
        *PLANTED_FLIGHT.lock().unwrap() = None;
        let (planted_address, planted_id) = planted.expect("the hook did not run");
        assert_eq!(planted_address, address);
        assert_eq!(
            still,
            Some(planted_id),
            "the waiter removed the flight planted while it was finishing"
        );
    }
}
