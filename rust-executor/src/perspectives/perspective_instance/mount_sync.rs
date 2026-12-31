//! Snapshots, deltas and record expansion (design §2.3, §6): `sync_mount`
//! re-reads a mount's snapshot and diffs it against the mirror;
//! `apply_mount_delta` applies one pushed delta; `expand_entry` and
//! `write_record` are the per-record machinery both share.
use super::*;

/// A digest of a record's wanted links, independent of their order.
fn digest_of(record: &StagedRecord) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut keys: Vec<(&str, &str, &str)> = record
        .links
        .iter()
        .map(|l| {
            (
                l.source.as_str(),
                l.predicate.as_deref().unwrap_or(""),
                l.target.as_str(),
            )
        })
        .collect();
    keys.sort_unstable();
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    keys.hash(&mut hasher);
    record.author.hash(&mut hasher);
    record.timestamp.hash(&mut hasher);
    hasher.finish()
}

impl PerspectiveInstance {
    /// Re-read the snapshot and diff every record against the store.
    /// Addresses the snapshot no longer lists are removed. Refused for a
    /// language this perspective has not activated. The language is asked
    /// first; the result is applied under the mount's apply lock only if the
    /// mount is still the one the sync started on. Shapes are never written
    /// here: only the member who mounts writes shapes, so a language that
    /// now reports another shapes version than the entry in force is logged
    /// and keeps the neighbourhood's shapes.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn sync_mount(&mut self, lang_address: &str) -> Result<MountSyncReport, AnyError> {
        let Some(generation) = self.active_mount_generation(lang_address).await else {
            return Err(anyhow!(
                "language {lang_address} is not mounted in perspective {}",
                self.uuid
            ));
        };
        let seq = next_mount_seq();
        let owner = self.mount_owner().await?;
        let (shapes, snapshot) = read_language(lang_address, &owner).await?;
        pause(lang_address, MountPoint::SnapshotFetched).await;

        let Some(mut slot) = self
            .mount_lifecycles
            .lock_current(lang_address, generation)
            .await
        else {
            return Err(anyhow!(
                "language {lang_address} was unmounted while it synced"
            ));
        };
        if slot.snapshot_is_stale(seq) {
            return Ok(MountSyncReport::default());
        }
        // A stale sync returned above and left the observation alone. A
        // newer sync records the version it read even if the snapshot write
        // then fails. An older sync does not overwrite that.
        slot.note_observed_shapes(seq, &shapes.version);
        let observed = slot.observed_shapes_version.clone().unwrap_or_default();
        self.log_shapes_behind(lang_address, &observed).await;
        let own = self.mount_own_classes(lang_address).await?;
        let (records, skipped) = self.stage_records(lang_address, &own, &snapshot.entries);
        super::super::mount_lifecycle::within_mount_apply(self.write_snapshot(
            lang_address,
            &mut slot,
            records,
            skipped,
            seq,
        ))
        .await
    }

    /// Log once per sync when `lang`'s language reports a shapes version
    /// the entry in force does not name (design §2.4: `shapesBehind`; a
    /// member adopts the new version with a new entry).
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn note_shapes_behind(&self, lang_address: &str, seq: u64, version: &str) {
        let observed = {
            let mut slot = self.mount_lifecycles.lock(lang_address).await;
            slot.note_observed_shapes(seq, version);
            slot.observed_shapes_version.clone().unwrap_or_default()
        };
        self.log_shapes_behind(lang_address, &observed).await;
    }

    /// Log when `version` is not the one the entry in force names. Does not
    /// take the apply lock: `sync_mount` already holds it.
    #[cfg(not(target_arch = "wasm32"))]
    async fn log_shapes_behind(&self, lang_address: &str, version: &str) {
        let in_force = match self.purposes_in_force().await {
            Ok(in_force) => in_force,
            Err(_) => return,
        };
        let Some(entry) = in_force
            .values()
            .find(|p| p.language() == Some(lang_address))
            .and_then(|p| p.entry.as_ref())
        else {
            return;
        };
        if let Some(expected) = &entry.entry.shapes_version {
            if expected != version {
                log::debug!(
                    "perspective {}: {lang_address} reports shapes version {version}, the \
                     neighbourhood's entry names {expected}; keeping the neighbourhood's shapes",
                    self.uuid
                );
            }
        }
    }

    /// Expand `entries` into the records they want, before any is written.
    /// An entry that does not expand is skipped and reported (review
    /// finding 2), not a reason to fail the others: an entry's `class` must
    /// be one of `own`, the classes its purpose holds (`mount_own_classes`),
    /// so a language writes no flag or property links for another app's
    /// class or a core one; and its data must expand.
    pub(super) fn stage_records(
        &self,
        lang_address: &str,
        own: &ClaimedClasses,
        entries: &[MountEntry],
    ) -> (Vec<StagedRecord>, Vec<SkippedRecord>) {
        let mut staged = Vec::with_capacity(entries.len());
        let mut skipped = Vec::new();
        for entry in entries {
            let skip = |reason: String| SkippedRecord {
                address: entry.address.clone(),
                class: entry.r#class.clone(),
                reason,
            };
            if entry.address.is_empty() {
                skipped.push(skip("record address is empty".to_string()));
                continue;
            }
            if own.is_ambiguous(&entry.r#class) {
                skipped.push(skip(format!(
                    "class {} matches more than one class; name it by its IRI",
                    entry.r#class
                )));
                continue;
            }
            let Some(class_iri) = own.get(&entry.r#class) else {
                skipped.push(skip(format!(
                    "class {} is not a class {lang_address} installed",
                    entry.r#class
                )));
                continue;
            };
            let source = format!("{lang_address}://{}", entry.address);
            match self.expand_entry(class_iri, entry, &source) {
                Ok(links) => staged.push(StagedRecord {
                    address: entry.address.clone(),
                    source,
                    links,
                    author: entry.author.clone(),
                    timestamp: entry.timestamp.clone(),
                }),
                Err(e) => skipped.push(skip(e.to_string())),
            }
        }
        for s in &skipped {
            log::warn!(
                "perspective {}: mounted record {} of {lang_address} skipped: {}",
                self.uuid,
                s.address,
                s.reason
            );
        }
        (staged, skipped)
    }

    /// Write a snapshot taken at `seq` (its `records` staged), under the
    /// mount's apply lock (`slot`). A record whose links have the digest it
    /// last wrote is left alone with no store read; the others share one
    /// batched link read (non-IRI source IDs use individual index reads)
    /// and are diffed in snapshot order (`write_record`).
    /// An address that left the snapshot is swept. The first successful sweep
    /// of a generation reads every marked link; a failed removal is retried
    /// on the next snapshot, even if this one stored a digest. Later snapshots
    /// sweep only the addresses the slot knows (review finding 1). A snapshot
    /// older than the last one applied writes
    /// nothing, and a record a delta newer than this snapshot wrote keeps the
    /// delta's state: the snapshot may have been read before the change.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn write_snapshot(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        records: Vec<StagedRecord>,
        skipped: Vec<SkippedRecord>,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        if slot.snapshot_is_stale(seq) {
            return Ok(MountSyncReport::default());
        }
        let mut report = MountSyncReport::default();
        // A skipped record keeps its last mirrored version: the sweep below
        // leaves it alone. An empty address is not a record to keep.
        let mut wanted: HashSet<String> = skipped
            .iter()
            .filter(|record| !record.address.is_empty())
            .map(|record| record.address.clone())
            .collect();
        report.skipped = skipped;
        // Captured before this snapshot stores a digest. Judging the sweep
        // from the map afterwards would skip records the language deleted
        // while this slot had not yet swept.
        let sweep_ledger = !slot.ledger_swept;
        // The ledger is read at most once per snapshot, and only when a
        // record changed; `write_record` adds what it writes.
        for address in self.mount_lifecycles.take_digest_drops(lang_address) {
            slot.digests.remove(&address);
            slot.partial.insert(address);
        }
        let mut written: Option<MountWritten> = None;
        let mut changed = Vec::new();
        // Track the digests this pass will write without advancing the slot
        // before those writes succeed. Repeated addresses must still apply
        // in order, including a later entry restoring the original digest.
        let mut staged_digests = BTreeMap::new();
        for mut record in records {
            wanted.insert(record.address.clone());
            if slot.newer_than_snapshot(&record.address, seq) {
                continue;
            }
            record.resolve_provenance(lang_address, slot);
            let digest = digest_of(&record);
            if staged_digests
                .get(&record.address)
                .or_else(|| slot.digests.get(&record.address))
                == Some(&digest)
            {
                continue;
            }
            staged_digests.insert(record.address.clone(), digest);
            changed.push((record, digest));
        }
        let sources: Vec<_> = changed.iter().map(|(r, _)| r.source.clone()).collect();
        #[cfg(test)]
        if !sources.is_empty() {
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
        }
        let mut current_by_source = self
            .mirror_view()?
            .sparql_store
            .query_links_by_sources(&EvalStop::none(), &sources)?;
        for (record, digest) in changed {
            let address = record.address.clone();
            let ledger = match written.as_mut() {
                Some(w) => w,
                None => written.insert(self.mount_written(lang_address)?),
            };
            let current = current_by_source.entry(record.source.clone()).or_default();
            let (r, complete) = self
                .write_record(lang_address, ledger, record, current)
                .await?;
            slot.remember_record(&address, digest, complete, !current.is_empty());
            report.added += r.added;
            report.removed += r.removed;
        }

        let prefix = format!("{lang_address}://");
        let keep =
            |address: &str| wanted.contains(address) || slot.newer_than_snapshot(address, seq);
        // Addresses whose marked links were removed. Their digests go only
        // after that removal commits, so a failed removal is retried.
        let mut swept = Vec::new();
        // A skipped record this sweep keeps has no digest. Remember it after
        // the removal commits, so a later snapshot that omits it can sweep it.
        let mut retained_without_digest = HashSet::new();
        let doomed: Vec<LinkExpression> = if sweep_ledger {
            let mut doomed = Vec::new();
            for link in self.owned_links(lang_address).await? {
                match link.data.source.strip_prefix(&prefix) {
                    Some(address)
                        if wanted.contains(address) || slot.newer_than_snapshot(address, seq) =>
                    {
                        if !slot.digests.contains_key(address) {
                            retained_without_digest.insert(address.to_string());
                        }
                    }
                    _ => doomed.push(LinkExpression::from(link)),
                }
            }
            doomed
        } else {
            let mut gone: Vec<String> = slot
                .digests
                .keys()
                .chain(slot.partial.iter())
                .filter(|address| !keep(address))
                .cloned()
                .collect();
            gone.sort();
            gone.dedup();
            let mut doomed = Vec::new();
            for address in &gone {
                let ledger = match written.as_mut() {
                    Some(w) => w,
                    None => written.insert(self.mount_written(lang_address)?),
                };
                #[cfg(test)]
                MIRROR_READS.fetch_add(1, Ordering::SeqCst);
                let marked: Vec<LinkExpression> = self
                    .mirror_view()?
                    .get_links(&LinkQuery {
                        source: Some(format!("{prefix}{address}")),
                        ..Default::default()
                    })
                    .await?
                    .into_iter()
                    .filter(|l| ledger.contains(l))
                    .map(LinkExpression::from)
                    .collect();
                // Nothing left to restore: the address can leave the slot.
                if marked.is_empty() {
                    slot.forget_record(address);
                    continue;
                }
                doomed.extend(marked);
                swept.push(address.clone());
            }
            doomed
        };
        if !doomed.is_empty() {
            report.removed += self.remove_mirror_links(lang_address, doomed).await?;
        }
        for address in swept {
            slot.forget_record(&address);
        }
        // A failed `remove_links` returned above, so the next snapshot
        // sweeps the ledger again and these addresses are not remembered yet.
        if sweep_ledger {
            for address in retained_without_digest {
                if !slot.digests.contains_key(&address) {
                    slot.partial.insert(address);
                }
            }
        }
        slot.ledger_swept = true;
        slot.snapshot_applied(seq);
        Ok(report)
    }

    /// Apply one delta (`changed` records re-expanded, `removed` addresses
    /// swept) — the same per-address diff `sync_mount` runs — under the
    /// mount's apply lock. A delta for a mount that is no longer the one
    /// at `generation` (unmounted since) is dropped, and so is each record
    /// of it that something newer than `seq` already wrote.
    pub async fn apply_mount_delta(
        &mut self,
        lang_address: &str,
        delta: &MountDelta,
        generation: u64,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        self.mount_owner().await?;
        pause(lang_address, MountPoint::DeltaReceived).await;
        let Some(mut slot) = self
            .mount_lifecycles
            .lock_current(lang_address, generation)
            .await
        else {
            log::debug!(
                "perspective {}: {lang_address} is no longer mounted; delta dropped",
                self.uuid
            );
            return Ok(MountSyncReport::default());
        };
        super::super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
            lang_address,
            &mut slot,
            delta,
            seq,
        ))
        .await
    }

    /// Queue a pushed delta during mounting, or apply it if activation finished
    /// while routing waited for the slot. Decide and write under the same lock.
    pub(crate) async fn queue_or_apply_mount_delta(
        &mut self,
        lang_address: &str,
        delta: &MountDelta,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        pause(lang_address, MountPoint::DeltaQueue).await;
        let mut slot = self.mount_lifecycles.lock(lang_address).await;
        match slot.phase {
            MountPhase::Mounting => slot.queue_delta(delta, seq),
            MountPhase::Active => {
                return super::super::mount_lifecycle::within_mount_apply(self.apply_delta_in(
                    lang_address,
                    &mut slot,
                    delta,
                    seq,
                ))
                .await;
            }
            MountPhase::Inactive => {}
        }
        Ok(MountSyncReport::default())
    }

    /// [`Self::apply_mount_delta`]'s work, under the apply lock `slot`.
    /// `removed` runs before `changed`, as a diff's removals run before its
    /// additions (`SparqlStore::apply_diff`): an address that is removed and
    /// written again in one delta keeps the record the change reports.
    pub(super) async fn apply_delta_in(
        &mut self,
        lang_address: &str,
        slot: &mut MountSlot,
        delta: &MountDelta,
        seq: u64,
    ) -> Result<MountSyncReport, AnyError> {
        let mut report = MountSyncReport::default();
        for address in self.mount_lifecycles.take_digest_drops(lang_address) {
            slot.digests.remove(&address);
            slot.partial.insert(address);
        }
        let own = self.mount_own_classes(lang_address).await?;
        let mut written = self.mount_written(lang_address)?;
        let (records, skipped) = self.stage_records(lang_address, &own, &delta.changed);
        report.skipped = skipped;
        // One seq names the whole delta, so freshness is judged once per
        // address against the state before it: the delta's own write must
        // not make a later record of the same address look old.
        let applies: HashSet<String> = delta
            .removed
            .iter()
            .chain(delta.changed.iter().map(|entry| &entry.address))
            .filter(|address| slot.delta_applies(address, seq))
            .cloned()
            .collect();
        for address in &delta.removed {
            if !applies.contains(address) {
                continue;
            }
            #[cfg(test)]
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
            let doomed: Vec<LinkExpression> = self
                .mirror_view()?
                .get_links(&LinkQuery {
                    source: Some(format!("{lang_address}://{address}")),
                    ..Default::default()
                })
                .await?
                .into_iter()
                .filter(|l| written.contains(l))
                .map(LinkExpression::from)
                .collect();
            if !doomed.is_empty() {
                report.removed += self.remove_mirror_links(lang_address, doomed).await?;
            }
            // A failed removal leaves the sequence unapplied and the digest
            // in place, so the next sync removes the address again.
            slot.delta_applied(address, seq);
            slot.forget_record(address);
        }
        for mut record in records {
            if !applies.contains(&record.address) {
                continue;
            }
            let address = record.address.clone();
            record.resolve_provenance(lang_address, slot);
            let digest = digest_of(&record);
            // Deltas still read per record: a later changed entry can name
            // the same source, and must see the preceding write.
            #[cfg(test)]
            MIRROR_READS.fetch_add(1, Ordering::SeqCst);
            let mut current = self
                .mirror_view()?
                .get_links(&LinkQuery {
                    source: Some(record.source.clone()),
                    ..Default::default()
                })
                .await?;
            let (r, complete) = self
                .write_record(lang_address, &mut written, record, &mut current)
                .await?;
            slot.delta_applied(&address, seq);
            slot.remember_record(&address, digest, complete, !current.is_empty());
            report.added += r.added;
            report.removed += r.removed;
        }
        Ok(report)
    }

    /// Every record link the mount wrote under `<lang>://`, read through the
    /// ledger mark (review finding 1: no scan of the perspective's links).
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn owned_links(
        &self,
        lang_address: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        #[cfg(test)]
        MIRROR_READS.fetch_add(1, Ordering::SeqCst);
        let prefix = format!("{lang_address}://");
        Ok(self
            .mirror_view()?
            .sparql_store
            .mount_marked_links(lang_address)?
            .into_iter()
            .filter(|l| {
                l.status == Some(crate::types::LinkStatus::Local)
                    && l.data.source.starts_with(&prefix)
            })
            .collect())
    }

    /// Diff one record against its read: current = the links the mount
    /// wrote with exactly this source, wanted = the expansion. `current −
    /// wanted` is removed, `wanted − current` added; equal links stay
    /// untouched (no subscription noise). Anyone else's link under the
    /// source is neither adopted nor removed. `written` is the mount's
    /// ledger, read once by the caller; the links this writes join it.
    /// Update `current` so another snapshot entry for this source sees the
    /// result of this write without another store read.
    pub(super) async fn write_record(
        &mut self,
        lang_address: &str,
        written: &mut MountWritten,
        record: StagedRecord,
        current: &mut Vec<DecoratedLinkExpression>,
    ) -> Result<(MountSyncReport, bool), AnyError> {
        let StagedRecord {
            links: wanted,
            author,
            timestamp,
            ..
        } = record;
        let wanted_set: HashSet<(Option<String>, String)> = wanted
            .iter()
            .map(|l| (l.predicate.clone(), l.target.clone()))
            .collect();

        current.retain(|l| written.contains(l));
        // Keep the oldest copy, breaking ties independently of the reader's
        // row order so snapshots and deltas retain the same provenance.
        current.sort_by_cached_key(|l| {
            (
                chrono::DateTime::parse_from_rfc3339(&l.timestamp).unwrap_or_default(),
                l.author.clone(),
                SparqlStore::reifier_of(&LinkExpression::from(l.clone())),
            )
        });
        pause(lang_address, MountPoint::EntryRead).await;

        // A wanted link already in the store stays; `claimed` also dedupes
        // surplus identical links so a doubled link loses its copy.
        let mut claimed = HashSet::new();
        let mut doomed = Vec::new();
        let mut kept = Vec::new();
        for link in current.iter() {
            let key = (link.data.predicate.clone(), link.data.target.clone());
            if wanted_set.contains(&key)
                && author.as_deref() == Some(link.author.as_str())
                && timestamp.as_deref() == Some(link.timestamp.as_str())
                && claimed.insert(key)
            {
                kept.push(link.clone());
                continue;
            }
            doomed.push(LinkExpression::from(link.clone()));
        }

        let mut additions = Vec::new();
        let mut added = HashSet::new();
        for link in wanted {
            let key = (link.predicate.clone(), link.target.clone());
            if !claimed.contains(&key) && added.insert(key) {
                additions.push(link);
            }
        }

        let mut report = MountSyncReport::default();
        let asked = additions.len();
        let (added, removed) = if doomed.is_empty() && additions.is_empty() {
            (Vec::new(), Vec::new())
        } else {
            self.replace_mount_record(
                lang_address,
                doomed,
                additions,
                author.as_deref(),
                timestamp.as_deref(),
            )
            .await?
        };
        report.removed += removed.len();
        report.added += added.len();
        written.extend(&added);
        let complete = added.len() == asked;
        *current = kept;
        current.extend(
            added
                .into_iter()
                .map(|l| DecoratedLinkExpression::from((l, crate::types::LinkStatus::Local))),
        );
        // A link left in place because its reifier already belonged to
        // someone else is not this record's digest: the next sync tries again.
        Ok((report, complete))
    }

    /// Expand one snapshot/delta record into the links it wants under
    /// `source` (design §2.3): every shape flag property writes its
    /// `has_value` link (a model query finds the record by the class's flags
    /// and required properties, read from these links); every other property
    /// reads `data[name]` — missing or null writes nothing, a collection
    /// array writes one link per element, and a scalar (an array or object
    /// included) is one literal. A string that is an absolute IRI writes that
    /// IRI, anything else lands at its deterministic `literal:` IRI. A
    /// predicate in the store's metadata vocabulary fails the record before
    /// any link is returned.
    /// `class_iri` is the IRI of the class the purpose claims; a bare
    /// name could match another app's class (final review P2-2).
    pub(super) fn expand_entry(
        &self,
        class_iri: &str,
        entry: &MountEntry,
        source: &str,
    ) -> Result<Vec<Link>, AnyError> {
        let shape = self.get_shape(class_iri)?;
        let mut links = Vec::new();
        let mut resolve_logged = false;
        {
            let mut push = |predicate: &str, target: String| -> Result<(), AnyError> {
                if is_link_metadata(predicate) {
                    return Err(anyhow!(
                        "property uses the store's metadata predicate {predicate}"
                    ));
                }
                links.push(Link {
                    source: source.to_string(),
                    predicate: Some(predicate.to_string()),
                    target,
                });
                Ok(())
            };
            for prop in &shape.properties {
                if prop.is_flag {
                    if let Some(target) = &prop.initial_value {
                        push(&prop.predicate, target.clone())?;
                    }
                    continue;
                }
                // `resolve_language` mints provenance expressions for links an
                // app writes; a mount mirrors the language's values and writes
                // the deterministic literal — log once per expansion.
                if prop.resolve_language.is_some() && !resolve_logged {
                    log::warn!(
                        "mounted shape {} uses resolve_language on some properties; \
                     mounts ignore it and store deterministic literals",
                        entry.r#class
                    );
                    resolve_logged = true;
                }
                let Some(value) = entry.data.get(&prop.name) else {
                    continue;
                };
                if !prop.is_collection {
                    if value.is_null() {
                        continue;
                    }
                    push(&prop.predicate, literal_target(value)?)?;
                    continue;
                }
                let values: &[Value] = match value {
                    Value::Array(items) => items,
                    _ => std::slice::from_ref(value),
                };
                let mut targets = Vec::with_capacity(values.len());
                let mut seen_targets = HashSet::new();
                for item in values {
                    if item.is_null() {
                        continue;
                    }
                    let target = literal_target(item)?;
                    if seen_targets.insert(target.clone()) {
                        targets.push(target.clone());
                    }
                    push(&prop.predicate, target)?;
                }
                // An array is a sequence, but hydration restores only an order it
                // can read back: a collection the shape declares ordered is
                // reordered from `ad4m://collection_order` entries on the parent.
                // The mount is the sole writer under this source, so it restates
                // the whole linked list and lets the per-address diff drop the
                // stale half (single-writer needs none of the additive-only care
                // `apply_collection_ordering` takes for concurrent peers). The
                // `now_ms` pids embed is fixed at 0 so an unchanged array
                // expands to byte-identical entries and diffs to nothing.
                if let (Value::Array(_), Some(strategy_name)) = (value, &prop.ordering) {
                    match crate::perspectives::ordering::create_strategy(strategy_name) {
                        Ok(strategy) => {
                            for ordering_entry in strategy.generate_full(
                                &targets,
                                &prop.predicate,
                                entry.author.as_deref().unwrap_or(source),
                                0,
                            ) {
                                match crate::perspectives::ordering::encode_ordering_entry(
                                    &ordering_entry,
                                ) {
                                    Ok(target) => push(
                                        crate::perspectives::ordering::COLLECTION_ORDER_PREDICATE,
                                        target,
                                    )?,
                                    Err(e) => {
                                        log::warn!("mount: could not encode ordering entry: {e}")
                                    }
                                }
                            }
                        }
                        Err(e) => log::warn!(
                            "mounted shape {} declares ordering '{strategy_name}': {e}",
                            entry.r#class
                        ),
                    }
                }
            }
        }
        Ok(links)
    }
}
