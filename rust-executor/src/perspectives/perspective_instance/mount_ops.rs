//! Mount and unmount (design §2): the verbs — `mount`, `mount_purpose*`,
//! `unmount*` — and the first mirror write (`write_first_snapshot`).
//! Native-only: the web executor has no language runtime.
use super::*;
use crate::perspectives::perspective_instance::shapes::RegisterWrite;
use crate::perspectives::perspective_instance::LinksChanged;

impl PerspectiveInstance {
    /// `perspective.mount` for `caller`: refused unless `caller` is the perspective's single
    /// owner (`mount_owner`), the agent the mount reads its language as.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount_by(
        &mut self,
        lang_address: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        self.mount_purpose_by(lang_address, None, caller).await
    }

    /// `perspective.mount` with a purpose (`None`: the language's name).
    /// Hook H1 (`authorise_mount_change`) decides whether `caller` may
    /// write the entry; the caller must
    /// also be the perspective's single owner (`mount_owner`).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount_purpose_by(
        &mut self,
        lang_address: &str,
        purpose: Option<&str>,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        let purpose = match purpose {
            Some(p) => p.to_string(),
            None => default_purpose(lang_address).await,
        };
        self.authorise_mount_change(caller, &SharedMount::empty(purpose.clone()))
            .await?;
        self.mount_purpose(lang_address, &purpose, Some(caller))
            .await
    }

    /// Mount a language as this perspective's single owner, in the purpose that
    /// already holds it or else its default purpose ([`Self::mount_purpose`]).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn mount(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let purpose = match self.purpose_of(lang_address).await? {
            Some(purpose) => purpose,
            None => default_purpose(lang_address).await,
        };
        self.mount_purpose(lang_address, &purpose, None).await
    }

    /// [`Self::mount`] in `purpose`: read the language as this
    /// perspective's owner, refuse a language that does not answer or whose
    /// classes are not free (`check_class_ownership`), write the shapes and
    /// the entry in one diff, then mirror the snapshot it read. While it
    /// runs the mount is `Mounting`: no sync or delta applies, and an
    /// `unmount` meanwhile wins. A dropped `mount` future is cleaned up like
    /// a failed mount (`AbandonedMount`). `caller`, when given, must still
    /// be the single owner when the membership lock is taken: an owner that
    /// joins after the caller was authorised refuses the mount.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn mount_purpose(
        &mut self,
        lang_address: &str,
        purpose: &str,
        caller: Option<&AgentContext>,
    ) -> Result<(), AnyError> {
        #[cfg(test)]
        pause(lang_address, MountPoint::BeforeMembershipLock).await;
        let (generation, owner) = {
            let _membership = self.mount_membership_lock().await;
            let owner = self.mount_owner().await?;
            if let Some(caller) = caller {
                if &owner != caller {
                    return Err(anyhow!(
                        "only the owner of perspective {} may mount {lang_address} in it",
                        self.uuid
                    ));
                }
            }
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            let generation = match slot.phase {
                MountPhase::Active => None,
                MountPhase::Mounting => {
                    return Err(anyhow!("{lang_address} is already being mounted"))
                }
                MountPhase::Inactive => {
                    Some(self.mount_lifecycles.enter(&mut slot, MountPhase::Mounting))
                }
            };
            (generation, owner)
        };
        if generation.is_some() {
            // Deltas reach a `Mounting` slot and queue (review finding 5).
            register_mount(lang_address, &self.uuid);
        }
        let Some(generation) = generation else {
            return match self.purpose_of(lang_address).await? {
                Some(p) if p == purpose => self.adopt_shapes(lang_address, purpose).await,
                Some(p) => Err(anyhow!(
                    "{lang_address} is mounted in purpose {p}; unmount it first"
                )),
                None => Err(anyhow!("{lang_address} is being unmounted")),
            };
        };
        let mut abandoned = AbandonedMount {
            perspective: Some(self.clone()),
            lang_address: lang_address.to_string(),
            generation,
        };
        let result = self
            .mount_as(lang_address, purpose, generation, &owner)
            .await;
        abandoned.perspective = None;
        if result.is_err() {
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            if slot.generation == generation && slot.phase == MountPhase::Mounting {
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
            }
            if slot.phase != MountPhase::Active {
                unregister_mount(lang_address, &self.uuid);
            }
        } else {
            // The same path as on every peer (design §2.5 step 6): a language
            // this entry replaced in its purpose is deactivated.
            self.reconcile_mounts().await;
        }
        result
    }

    /// A `mount` at `generation` was dropped before it finished: if it is
    /// still `Mounting`, make it `Inactive` and remove what it wrote under
    /// `<lang>://`, as a failed mount does.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn abandon_mount(&mut self, lang_address: &str, generation: u64) {
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation || slot.phase != MountPhase::Mounting {
            return;
        }
        self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
        unregister_mount(lang_address, &self.uuid);
        if let Err(e) = self.remove_written_under(lang_address).await {
            log::warn!(
                "perspective {}: cleaning up the abandoned mount of {lang_address} failed: {e}",
                self.uuid
            );
        }
    }

    /// Mounting an active language again: when it reports another shapes
    /// version than the entry in force, write its shapes and a new entry in
    /// the same purpose (one diff). This is how a member adopts a new
    /// version; a sync never writes shapes.
    #[cfg(not(target_arch = "wasm32"))]
    async fn adopt_shapes(&mut self, lang_address: &str, purpose: &str) -> Result<(), AnyError> {
        let owner = self.mount_owner().await?;
        // The entry this adoption is about, taken before the language read.
        // A replacement or an unmount that lands during the read must not
        // be written over.
        let revision = self
            .purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.entry.as_ref())
            .map(|e| e.hash.clone());
        let Some(revision) = revision else {
            return Err(anyhow!(
                "{lang_address} is no longer mounted in purpose {purpose}"
            ));
        };
        // Taken before the read, same as a sync, so an older read cannot
        // overwrite a newer observation.
        let seq = next_mount_seq();
        let shapes = {
            let (l, o) = (lang_address.to_string(), owner.clone());
            LanguageController::global_instance()
                .read_mount(lang_address, move || {
                    let (l, o) = (l.clone(), o.clone());
                    async move {
                        LanguageController::global_instance()
                            .mount_shapes(&l, &o)
                            .await
                    }
                })
                .await?
        };
        self.note_shapes_behind(lang_address, seq, &shapes.version)
            .await;
        let in_force = self.purposes_in_force().await?;
        let current = in_force.get(purpose).and_then(|p| p.entry.as_ref());
        if current.map(|e| e.hash.as_str()) != Some(revision.as_str()) {
            return Err(anyhow!(
                "cannot adopt shapes for {lang_address}: the mount entry changed"
            ));
        }
        if current.and_then(|e| e.entry.shapes_version.as_deref()) == Some(shapes.version.as_str())
        {
            return Ok(());
        }
        self.install_mount_shapes(lang_address, purpose, &shapes, &owner, Some(&revision))
            .await
            .map(|_| ())
    }

    /// `mount`'s work for the mount `generation` names (design §2.5), as
    /// the `owner` the membership lock read.
    #[cfg(not(target_arch = "wasm32"))]
    async fn mount_as(
        &mut self,
        lang_address: &str,
        purpose: &str,
        generation: u64,
        owner: &AgentContext,
    ) -> Result<(), AnyError> {
        let seq = next_mount_seq();
        // Only preparation is retried: never replay local writes or user actions.
        let (shapes, snapshot) = read_language(lang_address, owner).await?;
        pause(lang_address, MountPoint::InitialSnapshotFetched).await;

        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        if slot.generation != generation {
            return Err(anyhow!(
                "{lang_address} was unmounted while it was being mounted"
            ));
        }
        slot.note_observed_shapes(seq, &shapes.version);
        // From here the mount is in force: the entry is written.
        let entry = self
            .install_mount_shapes(lang_address, purpose, &shapes, owner, None)
            .await?;
        slot.entry_revision = Some(entry.hash.clone());
        match self
            .write_first_snapshot(lang_address, &mut slot, &snapshot.entries, seq)
            .await
        {
            Ok(needs_sync) => {
                if !self.mount_entry_is_current(&entry).await? {
                    self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                    unregister_mount(lang_address, &self.uuid);
                    self.remove_written_under(lang_address).await?;
                    return Err(anyhow!("mount entry changed during activation"));
                }
                drop(slot);
                if needs_sync {
                    self.sync_mount(lang_address).await?;
                }
                Ok(())
            }
            Err(e) => {
                // The entry stands; reconcile retries the mirror each tick.
                self.mount_lifecycles.enter(&mut slot, MountPhase::Inactive);
                unregister_mount(lang_address, &self.uuid);
                slot.note = Some((
                    MountState::Waiting {
                        reason: format!("writing the mirror failed: {e}"),
                    },
                    String::new(),
                ));
                Err(e)
            }
        }
    }

    /// Mirror the first snapshot of a mount, apply the deltas that arrived
    /// while it was `Mounting` and are newer than the snapshot (review
    /// finding 5), and make it `Active`. On failure what it wrote is removed
    /// again. Returns whether a sync should follow (the delta queue
    /// overflowed).
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn write_first_snapshot(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        entries: &[MountEntry],
        seq: u64,
    ) -> Result<bool, AnyError> {
        let written = async {
            let own = self.mount_own_classes(lang_address).await?;
            let (records, skipped) = self.stage_records(lang_address, &own, entries);
            // The mount's own removals must not invalidate the digests this
            // snapshot stores. A caller that already set the task local nests.
            super::super::mount_lifecycle::within_mount_apply(self.write_snapshot(
                lang_address,
                slot,
                records,
                skipped,
                seq,
            ))
            .await?;
            Ok::<(), AnyError>(())
        }
        .await;
        if let Err(e) = written {
            if let Err(cleanup) = self.remove_written_under(lang_address).await {
                log::warn!(
                    "perspective {}: cleaning up the failed mount of {lang_address} failed: {cleanup}",
                    self.uuid
                );
            }
            return Err(e);
        }
        let mut queued = std::mem::take(&mut slot.queued);
        queued.sort_by_key(|(_, seq)| *seq);
        let overflowed = std::mem::replace(&mut slot.queue_overflowed, false);
        for (delta, delta_seq) in queued {
            if let Err(e) = super::super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
                lang_address,
                slot,
                &delta,
                delta_seq,
            ))
            .await
            {
                log::warn!(
                    "perspective {}: a delta queued while {lang_address} mounted failed: {e}",
                    self.uuid
                );
            }
        }
        slot.phase = MountPhase::Active;
        slot.note = None;
        register_mount(lang_address, &self.uuid);
        Ok(overflowed)
    }

    /// Unmount `lang` as this perspective's owner: see
    /// [`Self::unmount_purpose_by`]. With no entry in force, retries local
    /// mirror cleanup under the same owner check.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount(&mut self, lang_address: &str) -> Result<(), AnyError> {
        let owner = self.mount_owner().await?;
        self.unmount_by(lang_address, &owner).await
    }

    /// `perspective.unmount` of a language for `caller`.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount_by(
        &mut self,
        lang_address: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        let in_force = self.purposes_in_force().await?;
        let Some(held) = in_force
            .values()
            .find(|p| p.language() == Some(lang_address))
        else {
            // Cleanup can still remove private mirror data after intent is gone.
            self.authorise_mount_change(caller, &SharedMount::empty(lang_address))
                .await?;
            self.deactivate(lang_address).await?;
            return Ok(());
        };
        let purpose = held.purpose.clone();
        let hash = held
            .entry
            .as_ref()
            .map(|e| e.hash.clone())
            .ok_or_else(|| anyhow!("{lang_address} has no mount entry"))?;
        self.unmount_purpose_if(&purpose, caller, Some(hash.as_str()))
            .await
    }

    /// Empty `purpose` (design §4.3): one diff with an entry `{purpose,
    /// language: null}` and the removal of the shape links of the classes
    /// the purpose held, signed by `caller` (hook H1 decides). Then this
    /// node deactivates the language at once; every other node does when its
    /// reconcile reads the entry. The cleanup is retried each tick until no
    /// mirror link of the language is left, and the language is never
    /// activated again while no entry names it (finding 3).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn unmount_purpose_by(
        &mut self,
        purpose: &str,
        caller: &AgentContext,
    ) -> Result<(), AnyError> {
        self.unmount_purpose_if(purpose, caller, None).await
    }

    /// [`Self::unmount_purpose_by`]. `expected`, when set, is the entry hash
    /// `unmount` of a language resolved: if that entry no longer owns the
    /// purpose, nothing is written.
    #[cfg(not(target_arch = "wasm32"))]
    async fn unmount_purpose_if(
        &mut self,
        purpose: &str,
        caller: &AgentContext,
        expected: Option<&str>,
    ) -> Result<(), AnyError> {
        let entry = SharedMount::empty(purpose);
        self.authorise_mount_change(caller, &entry).await?;
        let in_force = self.purposes_in_force().await?;
        let held = in_force.get(purpose);
        // The log rule takes the newest entry, and counts one dated up to
        // `future_slack` ahead. An empty entry signed now would lose to
        // such an entry, yet its diff would remove the purpose's shapes
        // (final review P2-1): refuse before writing anything.
        if let Some(dated) = held.and_then(|p| p.entry.as_ref()).map(|e| e.timestamp) {
            if dated > mount_now() {
                return Err(anyhow!(
                    "cannot unmount purpose {purpose}: the entry in force is dated in the future \
                     ({dated}); retry after {dated}"
                ));
            }
            // Entries are signed in whole milliseconds, and a tie goes to
            // the greater hash: wait until the empty entry is dated after
            // an entry signed in this same millisecond. Not while holding
            // the shape lock.
            let after = dated + chrono::Duration::milliseconds(1);
            if let Ok(wait) = (after - mount_now()).to_std() {
                #[cfg(test)]
                pause(purpose, MountPoint::SameMsWait).await;
                tokio::time::sleep(wait).await;
            }
        }
        #[cfg(test)]
        pause(purpose, MountPoint::UnmountWriting).await;
        let sdna = self.sdna_change_mutex.clone();
        let sdna_changing = sdna.lock().await;
        let now = mount_now();
        let link = entry.to_link()?;
        // A peer diff commits under `persist_lock` alone, so the log a try
        // reads can change before its write lands. The write goes in only
        // where the entry links the classes were read from still stand
        // (`persist_link_diff_if` checks `expected` under that lock); on a
        // change the log is read again — an entry that took the purpose
        // over is refused, because removing the classes the first read
        // named would strip the replacement's shapes — and any other
        // change is retried a bounded number of times.
        let mut first_held: Option<Option<String>> = None;
        let mut language = None;
        for attempt in 0..4 {
            let (entries, expected_log) = self.mount_log().await?;
            let in_force = mounts_in_force(entries, now);
            let held = in_force.get(purpose);
            let in_force_hash = held.and_then(|p| p.entry.as_ref()).map(|e| e.hash.as_str());
            if let Some(expected) = expected {
                if in_force_hash != Some(expected) {
                    return Err(anyhow!(
                        "cannot unmount {purpose}: the entry that was in force no longer owns it"
                    ));
                }
            }
            match &first_held {
                None => first_held = Some(in_force_hash.map(str::to_string)),
                Some(first) if first.as_deref() != in_force_hash => {
                    return Err(anyhow!(
                        "cannot unmount {purpose}: the entry that was in force no longer owns it"
                    ));
                }
                _ => {}
            }
            if let Some(dated) = held.and_then(|p| p.entry.as_ref()).map(|e| e.timestamp) {
                if dated > mount_now() {
                    return Err(anyhow!(
                        "cannot unmount purpose {purpose}: the entry in force is dated in the future \
                         ({dated}); retry after {dated}"
                    ));
                }
            }
            language = held.and_then(|p| p.language().map(str::to_string));
            let classes: Vec<String> = held.map(|p| p.classes().to_vec()).unwrap_or_default();
            #[cfg(test)]
            pause(purpose, MountPoint::UnmountRechecked).await;
            match self
                .register_shapes_holding_sdna_lock(
                    Vec::new(),
                    LinkMutations {
                        additions: vec![link.clone().into()],
                        removals: Vec::new(),
                    },
                    RegisterWrite {
                        presigned: Vec::new(),
                        drop_classes: &classes,
                        expected: std::slice::from_ref(&expected_log),
                    },
                    caller,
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
        // Check that the empty entry won: an entry dated up to
        // `future_slack` ahead can arrive between the read above and the
        // write. Then the shapes are already gone; the error says so.
        if let Some(still) = self
            .purposes_in_force()
            .await?
            .get(purpose)
            .and_then(|p| p.language().map(str::to_string))
        {
            return Err(anyhow!(
                "unmount of purpose {purpose} did not take effect: a newer entry keeps \
                 {still} in force, but the shapes of its classes were removed; register \
                 them again"
            ));
        }
        if let Some(lang) = language {
            self.deactivate_if_obsolete(&lang).await?;
        }
        Ok(())
    }
}
