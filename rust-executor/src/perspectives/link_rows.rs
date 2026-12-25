//! The web executor's durable links (phase A3).
//!
//! On wasm32 a perspective's Oxigraph store is in memory: a Worker restart (a page reload)
//! would bring the perspective back from SQLite without a single link. So every link write
//! that lands in the store is also written to SQLite's `link` table, one transaction per write
//! ([`mirror`]), and a booting executor rebuilds each perspective's store from those rows
//! ([`restore`]). The rows are the durable copy; Oxigraph is the index rebuilt from them.
//!
//! A row holds the link as the store kept it ([`SparqlStore::kept_link`]): the proof the
//! store accepted (a resubmission with another proof does not replace a kept one), the signed
//! target bytes, the status, the proof's anchor, whether the write that stored that proof
//! signed it (`own`, never downgraded by a later write of the same proof), when the store
//! first received the proof (`received_at`: the time a revoke's `since` is judged against;
//! a legacy row without it restores as "time unknown", never as the restart's clock — see
//! [`crate::perspectives::sparql_store::RowReceipt`]), and the verdict the store last kept for it, versioned with the judge that wrote it
//! ([`crate::identity::verdict::VERIFIER_VERSION`]). A row is keyed on the target as the
//! store normalises it, so a removal by any spelling of the target finds it. The rebuild
//! trusts the persisted verdict — it is the store's own judgement of that proof — so
//! [`restore`] re-judges only a row whose verdict is missing or another version's, and
//! writes the verdict it computes back with the row. A persisted verdict is not final for
//! a listed signer: the judge's inputs (the signer's key log) change while the executor
//! runs and between runs, the re-check judges the link again when they do, what the
//! re-check writes is mirrored back to the row, and once after boot every link stored
//! with a person is re-judged on a refreshed log.
//!
//! A row write that fails is returned to the caller and latched: the next
//! [`crate::web::db::flush`] (the host's `files.flush`, which `terminate` runs) reports it,
//! once. Before it returns, the perspective's live store is rebuilt from its committed rows
//! ([`restore`]), so the failed write is undone in memory too and reads, Prolog, live queries
//! and the neighbourhood (which the caller skips on the error) all agree with the rows. Only
//! when that rebuild fails too does the live store keep the write until the next restart.
//!
//! On native builds the store is RocksDB on disk and is its own durable copy: [`mirror`] does
//! nothing and [`restore`] is not called.

use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkExpression;

#[cfg(target_arch = "wasm32")]
thread_local! {
    /// The first row write that failed since the last flush reported one.
    static FIRST_ERROR: std::cell::RefCell<Option<String>> = const { std::cell::RefCell::new(None) };
}

/// The first latched row-write failure, taken (each is reported once).
pub fn take_error() -> Option<String> {
    #[cfg(target_arch = "wasm32")]
    {
        FIRST_ERROR.with(|e| e.borrow_mut().take())
    }
    #[cfg(not(target_arch = "wasm32"))]
    None
}

#[cfg(target_arch = "wasm32")]
fn latched<T>(
    perspective_uuid: &str,
    store: &SparqlStore,
    what: &str,
    result: Result<T, anyhow::Error>,
) -> Result<T, anyhow::Error> {
    result.map_err(|e| {
        // The store already took the write; put it back to the committed rows so it serves
        // what a restart would, and the caller's early return leaves nothing half-published.
        let rolled_back = match restore(perspective_uuid, store, None) {
            Ok(_) => "the live store was rolled back to the stored rows".to_string(),
            Err(r) => format!(
                "rolling the live store back to the stored rows also failed, so it holds the write until the next restart: {r}"
            ),
        };
        let text = format!(
            "links of perspective {perspective_uuid} not written to SQLite ({what}); {rolled_back}: {e}"
        );
        log::error!("{text}");
        FIRST_ERROR.with(|first| {
            first.borrow_mut().get_or_insert_with(|| text.clone());
        });
        anyhow::anyhow!(text)
    })
}

/// The row of `link` as `store` keeps it, with the verdict the store keeps for it; `None`
/// when the store does not hold it.
#[cfg(target_arch = "wasm32")]
fn row(
    store: &SparqlStore,
    link: &LinkExpression,
    own: bool,
) -> Result<Option<crate::db::LinkRow>, anyhow::Error> {
    let Some(kept) = store.kept_link(link)? else {
        return Ok(None);
    };
    Ok(Some(crate::db::LinkRow {
        target_key: crate::perspectives::sparql_store::canonical_target(&kept.data.target),
        // `own` belongs to the proof this write signed; a kept older proof is not it.
        own: own && kept.proof == link.proof,
        verdict: store
            .kept_verdict(&kept)?
            .map(|v| crate::identity::verdict::LinkVerdict::versioned(&v)),
        received_at: store.received_at(&kept)?,
        link: kept,
    }))
}

#[cfg(target_arch = "wasm32")]
fn key(link: &LinkExpression) -> crate::db::LinkRowKey {
    crate::db::LinkRowKey {
        source: link.data.source.clone(),
        predicate: link.data.predicate.clone().unwrap_or_default(),
        target_key: crate::perspectives::sparql_store::canonical_target(&link.data.target),
        author: link.author.clone(),
        timestamp: link.timestamp.clone(),
    }
}

/// Write one store write to the perspective's rows, after `store` committed it: `removals`
/// deleted, `additions` written as `store` now keeps them (replacing the row of the same
/// link). `own`: as the store write took it. A failure rolls `store` back to the stored rows
/// and is returned and latched for [`crate::web::db::flush`].
pub fn mirror(
    perspective_uuid: &str,
    store: &SparqlStore,
    removals: &[LinkExpression],
    additions: &[LinkExpression],
    own: bool,
) -> Result<(), anyhow::Error> {
    #[cfg(target_arch = "wasm32")]
    {
        if removals.is_empty() && additions.is_empty() {
            return Ok(());
        }
        let what = format!("{} removed, {} added", removals.len(), additions.len());
        let result = (|| {
            let keys: Vec<_> = removals.iter().map(key).collect();
            let mut rows = Vec::with_capacity(additions.len());
            for link in additions {
                rows.extend(row(store, link, own)?);
            }
            crate::db_backend::db_backend().apply_link_rows(perspective_uuid, &keys, &rows)?;
            Ok(())
        })();
        latched(perspective_uuid, store, &what, result)
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let _ = (perspective_uuid, store, removals, additions, own);
        Ok(())
    }
}

/// Replace every row of the perspective with the links `store` holds (an import), in one
/// transaction, keeping `own` where the stored row has it for the same proof. A failure
/// leaves the rows as they were, rolls `store` back to them, and is returned and latched.
pub fn resync(perspective_uuid: &str, store: &SparqlStore) -> Result<(), anyhow::Error> {
    #[cfg(target_arch = "wasm32")]
    {
        let result = (|| {
            let links = store.get_all_links(&crate::perspectives::sparql_store::EvalStop::none())?;
            let mut rows = Vec::with_capacity(links.len());
            for link in links {
                rows.extend(row(store, &LinkExpression::from(link), false)?);
            }
            crate::db_backend::db_backend().replace_link_rows(perspective_uuid, &rows)?;
            Ok(())
        })();
        latched(perspective_uuid, store, "an import", result)
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let _ = (perspective_uuid, store);
        Ok(())
    }
}

/// What a [`restore`] paid: the rows it read, and where its rebuild's time went — for the
/// per-perspective boot log (`initialize_from_db`, the `[ad4m boot]` lines).
#[cfg(target_arch = "wasm32")]
pub struct RestoreStats {
    /// The rows the perspective stored.
    pub rows: usize,
    /// `get_link_rows`.
    pub read_ms: u64,
    /// `reload_rows`: the quads of every row written, with a signature check only for the
    /// rows whose verdict was missing or another judge's.
    pub rebuild_ms: u64,
    /// Signature checks the rebuild ran, and their total time.
    pub verified: u64,
    pub verify_ms: u64,
    /// Rows judged again for a verdict they did not carry (missing or another
    /// [`crate::identity::verdict::VERIFIER_VERSION`]); their new verdict was persisted
    /// with them.
    pub rejudged: usize,
}

/// The rows a rebuild needs and the rows it must judge again — the shared
/// head of [`restore`] and [`restore_boot`]. Reads the perspective's link
/// rows, pairs each with the verdict the row kept (trusted only when this
/// judge's version wrote it, [`crate::identity::verdict::LinkVerdict::from_versioned`])
/// and its receipt, and builds the rebuild's own verify meter (the rejudged
/// rows are its goal) — a local [`crate::agent::signatures::verify_meter::Meter`],
/// never the thread's, so another restore's plan cannot reset its counts or
/// goal. `progress_label` becomes the boot phase (`perspective <name>`)
/// the `restoring`/`verifying` counters post under.
#[cfg(target_arch = "wasm32")]
fn plan_restore(
    perspective_uuid: &str,
    store: &SparqlStore,
    progress_label: Option<&str>,
) -> Result<
    (
        u64,
        Vec<(
            LinkExpression,
            bool,
            Option<crate::identity::verdict::LinkVerdict>,
            crate::perspectives::sparql_store::RowReceipt,
        )>,
        Vec<(LinkExpression, bool)>,
        Option<String>,
        crate::agent::signatures::verify_meter::Meter,
    ),
    anyhow::Error,
> {
    let read_at = crate::rt::time::Instant::now();
    let rows = crate::db_backend::db_backend().get_link_rows(perspective_uuid)?;
    // Removed links' receipts first: a proof received again after its link was deleted is
    // judged against its first receipt, not the restart's clock.
    let receipts: Vec<(String, String, u64)> = crate::db_backend::db_backend()
        .get_link_receipts(perspective_uuid)?
        .into_iter()
        .map(|r| (r.key, r.signature, r.received_at))
        .collect();
    store.restore_receipts(&receipts)?;
    let read_ms = read_at.elapsed().as_millis() as u64;

    let mut rejudged = Vec::new();
    let mut reloads = Vec::with_capacity(rows.len());
    for row in rows {
        let verdict = crate::identity::verdict::LinkVerdict::from_versioned(row.verdict.as_deref());
        if verdict.is_none() {
            rejudged.push((row.link.clone(), row.own));
        }
        // The receipt the row kept goes back with it; a legacy row's is unknown, never the
        // restart's clock (a revoke's `since` would then flag what was received long before).
        let receipt = match row.received_at {
            Some(at) => crate::perspectives::sparql_store::RowReceipt::At(at),
            None => crate::perspectives::sparql_store::RowReceipt::Unknown,
        };
        reloads.push((row.link, row.own, verdict, receipt));
    }
    let phase = progress_label.map(|label| format!("perspective {label}"));
    let mut meter = crate::agent::signatures::verify_meter::Meter::default();
    if let Some(phase) = &phase {
        if !rejudged.is_empty() {
            meter.goal(rejudged.len() as u64, phase);
        }
    }
    Ok((read_ms, reloads, rejudged, phase, meter))
}

/// The shared tail of [`restore`] and [`restore_boot`]: `result` is the
/// rebuild's return; then the rows the rebuild had to judge get their verdict
/// persisted, so the next start trusts them too. A reload-skipped link (the
/// metadata vocabulary) has no row update.
#[cfg(target_arch = "wasm32")]
fn finish_restore(
    perspective_uuid: &str,
    store: &SparqlStore,
    rebuild_at: crate::rt::time::Instant,
    read_ms: u64,
    count: usize,
    rejudged: Vec<(LinkExpression, bool)>,
    meter: crate::agent::signatures::verify_meter::Meter,
    result: Result<(), anyhow::Error>,
) -> Result<RestoreStats, anyhow::Error> {
    result?;
    let rebuild_ms = rebuild_at.elapsed().as_millis() as u64;
    let (verified, verify_ns) = meter.counts();

    if !rejudged.is_empty() {
        let mut updates = Vec::with_capacity(rejudged.len());
        for (link, own) in &rejudged {
            updates.extend(row(store, link, *own)?);
        }
        crate::db_backend::db_backend().apply_link_rows(perspective_uuid, &[], &updates)?;
    }

    Ok(RestoreStats {
        rows: count,
        read_ms,
        rebuild_ms,
        verified,
        verify_ms: (verify_ns / 1_000_000) as u64,
        rejudged: rejudged.len(),
    })
}

/// The boot-progress `restoring` reporter both restores pass the store.
#[cfg(target_arch = "wasm32")]
fn restore_progress(phase: &String, count: usize) -> impl Fn(usize) + '_ {
    move |done: usize| {
        crate::language_host::install::emit_step(
            phase,
            Some("restoring"),
            Some(done as u32),
            Some(count as u32),
            None,
        );
    }
}

/// Runs `f` with this restore's meter installed in the thread's slot, taking
/// it back before returning: the meter is never the thread's across an
/// `await`, so restores interleaved on the Worker's one thread keep their own
/// counts and goals (the thread's tally between their slices is nobody's).
#[cfg(target_arch = "wasm32")]
fn with_meter<T>(
    meter: &mut crate::agent::signatures::verify_meter::Meter,
    f: impl FnOnce() -> T,
) -> T {
    meter.swap();
    let out = f();
    meter.swap();
    out
}

/// Rebuild `store` from the perspective's rows in one transaction; answers
/// what it paid ([`RestoreStats`]). `latched`'s live-store rollback needs the
/// atomicity: the rebuild the boot runs per perspective is [`restore_boot`].
///
/// `progress_label` is the perspective's name for the boot progress events: with it, the
/// rebuild posts its row count (`status: restoring`) and, while rows are judged again,
/// the proofs checked (`status: verifying`, through `verify_meter`). `latched` passes
/// `None`: it is no boot step.
#[cfg(target_arch = "wasm32")]
pub fn restore(
    perspective_uuid: &str,
    store: &SparqlStore,
    progress_label: Option<&str>,
) -> Result<RestoreStats, anyhow::Error> {
    let (read_ms, reloads, rejudged, phase, mut meter) =
        plan_restore(perspective_uuid, store, progress_label)?;
    let count = reloads.len();
    let rebuild_at = crate::rt::time::Instant::now();
    let result = with_meter(&mut meter, move || {
        store.reload_rows_progress(
            reloads,
            phase.as_ref().map(|phase| restore_progress(phase, count)),
        )
    });
    finish_restore(
        perspective_uuid,
        store,
        rebuild_at,
        read_ms,
        count,
        rejudged,
        meter,
        result,
    )
}

/// [`restore`] for the perspective opens at boot: the same rows and the same
/// verdict handling, but the rebuild is sliced ([`SparqlStore::sliced_reload`])
/// so a several-hundred-thousand-row perspective does not hold the Worker's
/// single thread for seconds while RPC frames and the other opens wait. The
/// restore's verify meter is installed only across each synchronous slice,
/// never an `await`, so the opens interleaved on the one thread keep their
/// own counts and goals.
#[cfg(target_arch = "wasm32")]
pub async fn restore_boot(
    perspective_uuid: &str,
    store: &SparqlStore,
    progress_label: Option<&str>,
) -> Result<RestoreStats, anyhow::Error> {
    /// One slice of the boot rebuild: a ~30 ms transaction lets the
    /// Worker's queued frames and other tasks run between slices.
    const RESTORE_SLICE: std::time::Duration = std::time::Duration::from_millis(30);
    restore_boot_sliced(perspective_uuid, store, progress_label, RESTORE_SLICE).await
}

/// [`restore_boot`] with the slice length given: a test runs one row per
/// slice (`Duration::ZERO`) so restores interleaved on the thread's tasks are
/// deterministic.
#[cfg(target_arch = "wasm32")]
pub async fn restore_boot_sliced(
    perspective_uuid: &str,
    store: &SparqlStore,
    progress_label: Option<&str>,
    slice: std::time::Duration,
) -> Result<RestoreStats, anyhow::Error> {
    let (read_ms, reloads, rejudged, phase, mut meter) =
        plan_restore(perspective_uuid, store, progress_label)?;
    let count = reloads.len();
    let rebuild_at = crate::rt::time::Instant::now();
    let progress = phase.as_ref().map(|phase| restore_progress(phase, count));
    let mut reload = store.sliced_reload(reloads, slice);
    let result = loop {
        let finished = match with_meter(&mut meter, || reload.run_slice()) {
            Ok(finished) => finished,
            Err(e) => break Err(e),
        };
        if let Some(report) = &progress {
            report(reload.done());
        }
        if finished {
            break Ok(());
        }
        crate::rt::time::yield_now().await;
    };
    finish_restore(
        perspective_uuid,
        store,
        rebuild_at,
        read_ms,
        count,
        rejudged,
        meter,
        result,
    )
}

/// Drop every row of a perspective (it was removed).
pub fn forget(perspective_uuid: &str) -> Result<(), anyhow::Error> {
    crate::db_backend::db_backend().delete_all_links_for_perspective(perspective_uuid)?;
    Ok(())
}
