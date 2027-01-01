//! Test seam for the mount engine's races: a test arms a gate at one
//! point of one language's mount work, the first run that reaches it
//! stops there, and the test lets it go when it has run what it wants
//! in between. Compiled to nothing outside tests.

/// Where a mount run can be stopped.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum MountPoint {
    /// Reconcile, before taking an obsolete mount's apply lock.
    BeforeRetirement,
    /// `sync_mount`, after `mountSnapshot()` answered, before the apply.
    SnapshotFetched,
    /// Inside the snapshot read waiter, before the language answers.
    #[cfg(test)]
    SnapshotReading,
    /// The first mount, after its snapshot read and before any writes.
    InitialSnapshotFetched,
    /// A pushed delta observed a non-active slot, before taking its queue lock.
    DeltaQueue,
    /// A delta (pushed or a call's result), before it is applied.
    DeltaReceived,
    /// The per-record diff, after it read the record's current links and
    /// before it writes.
    EntryRead,
    /// The shape install, after the class ownership check and before the
    /// claim and the install.
    OwnershipChecked,
    /// Shape install, before the install lock, so a test can change the
    /// entry the install is about to claim.
    #[cfg(test)]
    BeforeShapeInstall,
    /// Unmount, after the same-millisecond wait and before the shape write.
    #[cfg(test)]
    UnmountWriting,
    /// Unmount, inside the shape lock: after the mount log recheck and
    /// before the removal write.
    #[cfg(test)]
    UnmountRechecked,
    /// A mount or unmount, inside the same-millisecond wait and before its
    /// sleep.
    #[cfg(test)]
    SameMsWait,
    /// `mount_purpose`, after the caller's authorise and before the
    /// membership lock the owner check holds.
    #[cfg(test)]
    BeforeMembershipLock,
}

/// Stop here if a test armed a gate for `(lang, point)`.
pub(crate) async fn pause(lang: &str, point: MountPoint) {
    #[cfg(test)]
    gates::reach(lang, point).await;
    #[cfg(not(test))]
    let _ = (lang, point);
}

/// `message` at `level`; a test records it through [`gates`], so it can
/// assert what a reconcile said and at which level.
pub(crate) fn mount_message(level: log::Level, message: std::fmt::Arguments<'_>) {
    #[cfg(test)]
    gates::record_message(level, &message.to_string());
    log::log!(level, "{message}");
}

#[cfg(test)]
pub(crate) mod gates {
    use super::MountPoint;
    use std::sync::{Arc, Mutex};
    use tokio::sync::Semaphore;

    /// One armed stop: `arrived` gets a permit when a run reaches it,
    /// `release` lets that run go on.
    pub(crate) struct Gate {
        arrived: Semaphore,
        release: Semaphore,
    }

    impl Gate {
        /// Wait until a run stops at the gate.
        pub(crate) async fn arrived(&self) {
            self.arrived.acquire().await.unwrap().forget();
        }

        /// Let the stopped run go on.
        pub(crate) fn release(&self) {
            self.release.add_permits(1);
        }
    }

    /// The frozen mount clock (`mount_now`), while a test holds its guard.
    static MOUNT_CLOCK: Mutex<Option<chrono::DateTime<chrono::Utc>>> = Mutex::new(None);

    /// `mount_now`'s answer while a `MountClockFreeze` guard is held.
    pub(crate) fn mount_now_override() -> Option<chrono::DateTime<chrono::Utc>> {
        *MOUNT_CLOCK.lock().unwrap()
    }

    /// Freeze the clock the mount log rule reads at `at` until the guard
    /// drops. The sleep in the same-millisecond wait is still real, so an
    /// entry signed after it is dated after `at` for real.
    pub(crate) fn freeze_mount_clock(at: chrono::DateTime<chrono::Utc>) -> MountClockFreeze {
        *MOUNT_CLOCK.lock().unwrap() = Some(at);
        MountClockFreeze
    }

    /// [`freeze_mount_clock`]'s guard: restores the real clock on drop.
    pub(crate) struct MountClockFreeze;
    impl Drop for MountClockFreeze {
        fn drop(&mut self) {
            *MOUNT_CLOCK.lock().unwrap() = None;
        }
    }

    static ARMED: Mutex<Vec<(String, MountPoint, Arc<Gate>)>> = Mutex::new(Vec::new());

    static FAIL_CLEANUP: Mutex<Vec<String>> = Mutex::new(Vec::new());

    static REMOVAL_FAILS: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

    /// The next non-batch `remove_links` fails once, before it writes.
    pub(crate) fn fail_next_removal() {
        REMOVAL_FAILS.store(true, std::sync::atomic::Ordering::SeqCst);
    }

    pub(crate) fn removal_fails() -> bool {
        REMOVAL_FAILS.swap(false, std::sync::atomic::Ordering::SeqCst)
    }

    pub(crate) fn fail_next_cleanup(lang: &str) {
        FAIL_CLEANUP.lock().unwrap().push(lang.to_string());
    }

    pub(crate) fn cleanup_fails(lang: &str) -> bool {
        let mut failures = FAIL_CLEANUP.lock().unwrap();
        let Some(i) = failures.iter().position(|l| l == lang) else {
            return false;
        };
        failures.remove(i);
        true
    }

    /// A reconcile's mount messages, kept for a test that asserts what was
    /// said and at which level.
    static MESSAGES: Mutex<Vec<(log::Level, String)>> = Mutex::new(Vec::new());

    /// Record a reconcile's mount message for a test.
    pub(crate) fn record_message(level: log::Level, message: &str) {
        MESSAGES.lock().unwrap().push((level, message.to_string()));
    }

    /// The recorded mount messages (level, text), drained.
    pub(crate) fn recorded_messages() -> Vec<(log::Level, String)> {
        std::mem::take(&mut *MESSAGES.lock().unwrap())
    }

    /// Arm a gate: the next run of `lang`'s mount work to reach `point`
    /// stops there (later runs pass).
    pub(crate) fn arm(lang: &str, point: MountPoint) -> Arc<Gate> {
        let gate = Arc::new(Gate {
            arrived: Semaphore::new(0),
            release: Semaphore::new(0),
        });
        ARMED
            .lock()
            .unwrap()
            .push((lang.to_string(), point, gate.clone()));
        gate
    }

    pub(super) async fn reach(lang: &str, point: MountPoint) {
        let gate = {
            let mut armed = ARMED.lock().unwrap();
            let Some(i) = armed.iter().position(|(l, p, _)| l == lang && *p == point) else {
                return;
            };
            armed.remove(i).2
        };
        gate.arrived.add_permits(1);
        gate.release.acquire().await.unwrap().forget();
    }
}
