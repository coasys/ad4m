//! Reconciliation (design §4): `reconcile_mounts` makes this node follow
//! the mount entries in force — activating each language they name
//! (`activate_as`, with `install_mount_shapes` for the entry's shapes) and
//! deactivating every language nothing in force names. `restore_mounts` is
//! the startup pass; `mount_resync_loop` the periodic one.
use super::*;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::perspective_instance::shapes::RegisterWrite;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::perspective_instance::sign_link_batch;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::perspective_instance::LinksChanged;
#[cfg(not(target_arch = "wasm32"))]
use crate::types::LinkStatus;

impl PerspectiveInstance {
    /// Make this node follow the mount entries in force (design §4.1): each
    /// language a purpose in force names is activated, unless its slot is
    /// active already or a note says why not (pending the user's approval:
    /// until its author is trusted; refused: until a new entry). Each
    /// language that is active here or owns mirror links, and that no
    /// purpose in force names, is deactivated and its mirror removed. Never
    /// fails; what does not work is logged, noted on the slot and retried on
    /// the next run.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn reconcile_mounts(&mut self) {
        let in_force = match self.purposes_in_force().await {
            Ok(in_force) => in_force,
            Err(e) => {
                log::warn!(
                    "perspective {}: reading the mount entries failed: {e}",
                    self.uuid
                );
                return;
            }
        };
        let mut desired: BTreeMap<String, EntryLink> = BTreeMap::new();
        for purpose in in_force.values() {
            if let (Some(lang), Some(entry)) = (purpose.language(), &purpose.entry) {
                desired.insert(lang.to_string(), entry.clone());
            }
        }
        let mut owning: BTreeSet<String> = self
            .mount_lifecycles
            .phases()
            .await
            .into_iter()
            .map(|(lang, _)| lang)
            .collect();
        match self
            .mirror_view()
            .and_then(|v| v.sparql_store.mounted_languages())
        {
            Ok(langs) => owning.extend(langs),
            Err(e) => log::warn!(
                "perspective {}: reading the mount ledger failed: {e}",
                self.uuid
            ),
        }
        for lang in owning {
            pause(&lang, MountPoint::BeforeRetirement).await;
            if let Err(e) = self.deactivate_if_obsolete(&lang).await {
                log::warn!(
                    "perspective {}: removing the mirror of {lang} failed (retried next tick): {e}",
                    self.uuid
                );
            }
        }
        // Retire obsolete mirrors before a replacement's language read can wait.
        for (lang, entry) in &desired {
            if self.is_teardown.load(Ordering::Acquire) {
                return;
            }
            self.activate(lang, entry).await;
        }
    }

    /// Activate `lang` for `entry` if its slot is inactive and no note holds
    /// it back. A failure moves the slot back to inactive with a note.
    #[cfg(not(target_arch = "wasm32"))]
    async fn activate(&mut self, lang_address: &str, entry: &EntryLink) {
        let (generation, last_note) = {
            let _membership = self.mount_membership_lock().await;
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            if slot.phase != MountPhase::Inactive
                || !self.mount_entry_is_current(entry).await.unwrap_or(false)
            {
                return;
            }
            match &slot.note {
                Some((MountState::PendingApproval { author, .. }, _))
                    if !author_is_trusted(author) =>
                {
                    return
                }
                Some((MountState::Refused { .. }, hash)) if *hash == entry.hash => return,
                _ => {}
            }
            // `enter` clears the note; keep the last recorded outcome of
            // this entry to tell a repeated failure from a first one.
            let last_note = slot.note.clone();
            let generation = self.mount_lifecycles.enter(&mut slot, MountPhase::Mounting);
            slot.entry_revision = Some(entry.hash.clone());
            (generation, last_note)
        };
        register_mount(lang_address, &self.uuid);
        // A dropped reconcile leaves the slot `Mounting` unless this runs.
        // Disarm before the error path so Drop does not clean up twice.
        let mut abandoned = AbandonedMount {
            perspective: Some(self.clone()),
            lang_address: lang_address.to_string(),
            generation,
        };
        let outcome = self.activate_as(lang_address, entry, generation).await;
        abandoned.perspective = None;
        if let Err(state) = outcome {
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            // A reconcile retries a waiting mount on every pass: `info` for
            // a state the note does not record yet, `debug` for the repeats.
            mount_message(
                if last_note
                    .as_ref()
                    .is_some_and(|(s, hash)| s == &state && hash == &entry.hash)
                {
                    log::Level::Debug
                } else {
                    log::Level::Info
                },
                format_args!(
                    "perspective {}: mount of {lang_address} is not active: {state:?}",
                    self.uuid
                ),
            );
            if slot.generation == generation && slot.phase == MountPhase::Mounting {
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                slot.note = Some((state, entry.hash.clone()));
            }
            if slot.phase != MountPhase::Active {
                unregister_mount(lang_address, &self.uuid);
            }
        }
    }

    /// `activate`'s work for the slot `generation` names: install the
    /// language under the trust rule (an untrusted author waits for the
    /// user's answer to the install prompt, `PendingApproval`), read it as
    /// this perspective's owner, check that the shapes the entry lists have
    /// arrived, and mirror the snapshot.
    #[cfg(not(target_arch = "wasm32"))]
    async fn activate_as(
        &mut self,
        lang_address: &str,
        entry: &EntryLink,
        generation: u64,
    ) -> Result<(), MountState> {
        let waiting = |reason: String| MountState::Waiting { reason };
        let controller = LanguageController::global_instance();
        if !controller.is_language_loaded(lang_address).await {
            // The install path joining a neighbourhood uses: a trusted
            // author, or a template of a trusted source, installs with no
            // prompt; anything else publishes the "agent is untrusted"
            // exception the UI turns into the install prompt. A bundle
            // left on disk by a failed load is retried; a load that is
            // still running is joined, not started again.
            match controller.load_language_for_mount(lang_address).await {
                Ok(()) => {}
                Err(crate::languages::mount_init::MountInstallWait::StillLoading) => {
                    return Err(waiting("the language is still loading".to_string()));
                }
                Err(crate::languages::mount_init::MountInstallWait::Failed(message)) => {
                    return Err(match untrusted_author(&message) {
                        Some(author) => MountState::PendingApproval {
                            language: lang_address.to_string(),
                            author,
                        },
                        None => waiting(format!("installing the language failed: {message}")),
                    });
                }
            }
        }
        let owner = self
            .mount_owner()
            .await
            .map_err(|e| waiting(e.to_string()))?;
        let seq = next_mount_seq();
        let (shapes, snapshot) = read_language(lang_address, &owner)
            .await
            .map_err(|e| waiting(format!("reading the language failed: {e}")))?;
        pause(lang_address, MountPoint::SnapshotFetched).await;
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation {
            // Unmounted meanwhile: that wins.
            return Ok(());
        }
        if entry.entry.shapes_version.as_deref() != Some(shapes.version.as_str()) {
            // `note_observed_shapes` records the reported version below:
            // `info` when it changes, `debug` for the repeats a reconcile
            // logs every pass while it stays.
            mount_message(
                if slot.observed_shapes_version.as_deref() == Some(shapes.version.as_str()) {
                    log::Level::Debug
                } else {
                    log::Level::Info
                },
                format_args!(
                    "perspective {}: {lang_address} reports shapes version {}, the entry names {:?}; \
                     keeping the neighbourhood's shapes",
                    self.uuid,
                    shapes.version,
                    entry.entry.shapes_version
                ),
            );
        }
        // Recorded before the class check: a pass that fails below observed
        // the version too, so its next pass demotes to `debug`.
        slot.note_observed_shapes(seq, &shapes.version);
        for class in &entry.entry.classes {
            if self.get_shape(class).is_err() {
                return Err(waiting(format!(
                    "the shapes of {class} have not arrived yet"
                )));
            }
        }
        if !self
            .mount_entry_is_current(entry)
            .await
            .map_err(|e| waiting(e.to_string()))?
        {
            return Err(waiting("mount entry changed during activation".into()));
        }
        let needs_sync = self
            .write_first_snapshot(lang_address, &mut slot, &snapshot.entries, seq)
            .await
            .map_err(|e| waiting(format!("writing the mirror failed: {e}")))?;
        // Mirror writes await event delivery; intent may change during those awaits too.
        if !self
            .mount_entry_is_current(entry)
            .await
            .map_err(|e| waiting(e.to_string()))?
        {
            self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
            unregister_mount(lang_address, &self.uuid);
            self.remove_written_under(lang_address)
                .await
                .map_err(|e| waiting(e.to_string()))?;
            return Ok(());
        }
        drop(slot);
        if needs_sync {
            if let Err(e) = self.sync_mount(lang_address).await {
                log::warn!(
                    "perspective {}: sync after activating {lang_address} failed: {e}",
                    self.uuid
                );
            }
        }
        Ok(())
    }

    /// Deactivate `lang` here: a new generation (whatever is in flight
    /// writes nothing), no more pushed deltas, and every mirror link it wrote
    /// removed. An unmount wins over a mount in progress.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn deactivate(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        self.remove_written_under(lang_address).await
    }

    /// Re-check intent under the apply lock before cleanup. Only unpublished local
    /// preparation has no entry revision and is left for its own lifecycle to finish.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn deactivate_if_obsolete(
        &mut self,
        lang_address: &str,
    ) -> Result<(), AnyError> {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if (slot.phase == MountPhase::Mounting && slot.entry_revision.is_none())
            || self.purpose_of(lang_address).await?.is_some()
        {
            return Ok(());
        }
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        self.remove_written_under(lang_address).await
    }

    /// Revision check against the single decision point, never a second log rule.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn mount_entry_is_current(&self, entry: &EntryLink) -> Result<bool, AnyError> {
        Ok(self
            .purposes_in_force()
            .await?
            .get(&entry.entry.purpose)
            .and_then(|p| p.entry.as_ref())
            .is_some_and(|current| current.hash == entry.hash))
    }

    /// Startup: make this node follow the entries in force
    /// (`reconcile_mounts`). A language that is still loading is retried on
    /// the next tick. Never fails.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn restore_mounts(&mut self) {
        self.reconcile_mounts().await;
    }

    /// The web executor's `restore_mounts`: no mount engine runs there, so
    /// there is nothing to restore.
    #[cfg(target_arch = "wasm32")]
    pub(crate) async fn restore_mounts(&mut self) {}

    /// Every `mount_resync_interval()` (design §1.5: pushed deltas are best
    /// effort, the timer catches what a signal missed), or sooner when a
    /// remote diff brought a mount entry: reconcile the mounts with the
    /// entries in force, then re-run the snapshot of every active mount.
    /// A wake runs the reconcile and does not postpone a snapshot that is
    /// already due.
    /// Joined into `start_background_tasks`; exits on `is_teardown` like the
    /// other perspective loops. A failed sync logs one warning and the loop
    /// continues.
    #[cfg(not(target_arch = "wasm32"))]
    pub(in crate::perspectives::perspective_instance) async fn mount_resync_loop(&self) {
        let uuid = self.uuid.clone();
        log::debug!("Starting mount resync loop for perspective {}", uuid);
        let wake = self.mount_lifecycles.reconcile.clone();
        // A wake reconciles at once and does not move this deadline.
        let mut snapshot_due = tokio::time::Instant::now() + mount_resync_interval();

        while !self.is_teardown.load(Ordering::Acquire) {
            // Sleep in slices so teardown is observed promptly even at the
            // 15 s interval; a reconcile request ends the sleep early.
            let mut woken = false;
            loop {
                if self.is_teardown.load(Ordering::Acquire) {
                    log::debug!("Mount resync loop ended for perspective {}", uuid);
                    return;
                }
                let now = tokio::time::Instant::now();
                if now >= snapshot_due {
                    break;
                }
                let step = std::cmp::min(
                    Duration::from_secs(1),
                    snapshot_due.saturating_duration_since(now),
                );
                if tokio::time::timeout(step, wake.notified()).await.is_ok() {
                    woken = true;
                    break;
                }
            }
            if self.is_teardown.load(Ordering::Acquire) {
                break;
            }

            let mut p = self.clone();
            p.reconcile_mounts().await;
            let now = tokio::time::Instant::now();
            if woken && now < snapshot_due {
                continue;
            }
            snapshot_due = now + mount_resync_interval();
            // In the order of the purposes in force: deterministic.
            let in_force = match self.mounts().await {
                Ok(langs) => langs,
                Err(e) => {
                    log::warn!("mount resync for perspective {uuid}: reading mounts failed: {e}");
                    continue;
                }
            };
            for lang in in_force {
                if self.active_mount_generation(&lang).await.is_none() {
                    continue;
                }
                if let Err(e) = p.sync_mount(&lang).await {
                    // A still-running read is expected single-flight
                    // contention, not a failure worth a warning.
                    match e.downcast_ref::<crate::languages::mount_init::MountError>() {
                        Some(crate::languages::mount_init::MountError::ReadStillRunning {
                            ..
                        }) => log::debug!(
                            "resync of mount {lang} for perspective {uuid} skipped: {e}"
                        ),
                        _ => {
                            log::warn!("resync of mount {lang} for perspective {uuid} failed: {e}")
                        }
                    }
                }
                if self.is_teardown.load(Ordering::Acquire) {
                    break;
                }
            }
            #[cfg(test)]
            RESYNC_PASSES.fetch_add(1, Ordering::Relaxed);
        }

        log::debug!("Mount resync loop ended for perspective {}", uuid);
    }

    /// The web executor's `mount_resync_loop`: no language runtime runs
    /// there, so there is nothing to reconcile or resync. Returns at once;
    /// `start_background_tasks` joins it.
    #[cfg(target_arch = "wasm32")]
    pub(in crate::perspectives::perspective_instance) async fn mount_resync_loop(&self) {}

    /// Write `shapes` and the entry that mounts `lang_address` in `purpose`
    /// in one diff (design §2.4): each class is named after the last
    /// segment of its target class, the links are Shared and signed by
    /// `context`, the agent that mounts. Classes the purpose's previous entry
    /// listed and this one does not lose their shapes in the same diff.
    /// Before that, `check_class_ownership` must find every class free or
    /// held by `purpose`. The check and the write hold the perspective's
    /// install lock and its `sdna_change_mutex`, so no other mount or
    /// `register_shapes` lands in between.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn install_mount_shapes(
        &mut self,
        lang_address: &str,
        purpose: &str,
        shapes: &MountShapes,
        context: &AgentContext,
        expected_revision: Option<&str>,
    ) -> Result<EntryLink, AnyError> {
        let parsed = parse_mount_shapes(lang_address, shapes)?;
        let classes: Vec<String> = parsed.iter().map(|s| s.target_class.clone()).collect();
        let entry = SharedMount::mount(
            purpose,
            lang_address,
            Some(shapes.version.clone()),
            classes.clone(),
        );
        #[cfg(test)]
        pause(lang_address, MountPoint::BeforeShapeInstall).await;
        // An entry dated inside `future_slack` is already in force. Writing
        // shapes for a replacement that loses to it would remove the shapes
        // the neighbourhood still uses. Entries are signed in whole
        // milliseconds, and a tie goes to the greater hash: wait until the
        // new entry is dated after one signed in this same millisecond — the
        // rule `unmount_purpose_if` applies, read before the locks and
        // rechecked under them.
        if let Some(dated) = self
            .purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.entry.as_ref())
            .map(|e| e.timestamp)
        {
            if dated > mount_now() {
                return Err(anyhow!(
                    "cannot mount {lang_address} in purpose {purpose}: the entry in force is dated \
                     in the future ({dated}); retry after {dated}"
                ));
            }
            let after = dated + chrono::Duration::milliseconds(1);
            if let Ok(wait) = (after - mount_now()).to_std() {
                #[cfg(test)]
                pause(lang_address, MountPoint::SameMsWait).await;
                tokio::time::sleep(wait).await;
            }
        }
        let lifecycles = self.mount_lifecycles.clone();
        let _installing = lifecycles.install_lock().await;
        let sdna = self.sdna_change_mutex.clone();
        let sdna_changing = sdna.lock().await;
        let now = mount_now();
        // Sign the entry once: each try below replays this expression, its
        // real timestamp and hash deciding where the log lands it.
        let link = entry.to_link()?;
        link.validate()?;
        let anchor = crate::identity::anchor_for(&crate::agent::did_for_context(context)?);
        let signed = sign_link_batch(vec![link], context, anchor)
            .await?
            .into_iter()
            .next()
            .unwrap();
        let candidate = EntryLink::from_link(&DecoratedLinkExpression::from((
            signed.clone(),
            LinkStatus::Shared,
        )))
        .ok_or_else(|| anyhow!("the mount entry does not read back"))?;
        // A peer diff commits under `persist_lock` alone, so the log a try
        // replays can change before its write lands. The write goes in only
        // where the replayed entry links still stand (`persist_link_diff_if`
        // checks `expected` under that lock); on a change the same signed
        // entry is replayed against the log as it is then — a claim that
        // landed in between refuses it there, and nothing is written.
        for attempt in 0..4 {
            let (entries, expected_log) = self.mount_log().await?;
            let in_force = mounts_in_force(entries.clone(), now);
            let current = in_force.get(purpose).and_then(|p| p.entry.as_ref());
            if let Some(dated) = current.map(|e| e.timestamp) {
                if dated > mount_now() {
                    return Err(anyhow!(
                        "cannot mount {lang_address} in purpose {purpose}: the entry in force is dated \
                         in the future ({dated}); retry after {dated}"
                    ));
                }
            }
            if let Some(expected) = expected_revision {
                if current.map(|e| e.hash.as_str()) != Some(expected) {
                    return Err(anyhow!(
                        "cannot install shapes for {lang_address}: the mount entry in purpose {purpose} changed"
                    ));
                }
            }
            self.check_class_ownership(lang_address, purpose, &parsed, &in_force)
                .await?;
            pause(lang_address, MountPoint::OwnershipChecked).await;
            let mut log = entries.clone();
            log.push(candidate.clone());
            let judged = mounts_in_force(log, now);
            if judged.get(purpose).and_then(|p| p.entry.as_ref()) != Some(&candidate) {
                let why = judged
                    .get(purpose)
                    .and_then(|p| {
                        p.refused
                            .iter()
                            .find(|(e, _)| e.hash == candidate.hash)
                            .map(|(_, r)| r.to_string())
                    })
                    .unwrap_or_else(|| "a newer entry owns the purpose".to_string());
                return Err(anyhow!(
                    "cannot mount {lang_address} in purpose {purpose}: the entry would be \
                     refused: {why}"
                ));
            }
            let dropped: Vec<String> = in_force
                .get(purpose)
                .map(|p| {
                    p.classes()
                        .iter()
                        .filter(|c| !classes.contains(c))
                        .cloned()
                        .collect()
                })
                .unwrap_or_default();
            match self
                .register_shapes_holding_sdna_lock(
                    parsed.clone(),
                    LinkMutations::default(),
                    RegisterWrite {
                        presigned: vec![signed.clone()],
                        drop_classes: &dropped,
                        expected: std::slice::from_ref(&expected_log),
                    },
                    context,
                )
                .await
            {
                Err(e) if e.is::<LinksChanged>() && attempt < 3 => continue,
                res => {
                    res?;
                    break;
                }
            }
        }
        drop(sdna_changing);
        self.purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.entry.clone())
            .filter(|current| current.entry == entry)
            .ok_or_else(|| anyhow!("mount entry is no longer in force"))
    }
}
