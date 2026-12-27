//! The link scope: the admitted links of one source and predicate, by time.
//!
//! The entry of a link is `E | scope | time | reifier IRI`. The reifier IRI is
//! a function of the link (`make_reifier_iri`), so a write, a remove and a
//! re-check of the link all find the same key and no per-link record exists.
//! The link write path hands the links it touched to [`Upkeep::apply_links`],
//! which makes each entry agree with the reifier in the transaction: present
//! while the link is admitted (its `rdf:reifies` statement is in the default
//! graph), gone otherwise. The same call keeps the `Under` entries of the
//! link's target in step ([`Upkeep::sync_pair`]).

use anyhow::Error;
use oxigraph::model::*;
use oxigraph::store::{Store, Transaction};

use super::writer::{time_of, Upkeep};
use super::Scope;
use crate::perspectives::sparql_store::{annotation_values, ONT_TIMESTAMP, RDF_REIFIES};

/// A link a write touched.
#[derive(Clone, Debug)]
pub struct Touch {
    pub source: NamedNode,
    pub predicate: NamedNode,
    pub target: Term,
    pub reifier: NamedNode,
    /// The link's timestamp as the wire carries it.
    pub timestamp: String,
}

impl Upkeep {
    /// Make the link scopes and the `Under` entries agree with `touches`, in
    /// `tx`, whose quads are already written. Call it before the type
    /// index's refresh of the same transaction.
    pub fn apply_links(
        &mut self,
        tx: &mut Transaction<'_>,
        touches: &[Touch],
    ) -> Result<(), Error> {
        for touch in touches {
            self.set_link(
                tx,
                &touch.source,
                &touch.predicate,
                &touch.reifier,
                &touch.timestamp,
            )?;
            if let Term::NamedNode(target) = &touch.target {
                self.sync_pair(tx, &touch.source, &touch.predicate, target)?;
            }
        }
        Ok(())
    }

    /// Put the entry of every admitted link of `store` into the link scopes
    /// (they are empty). `tx` is a transaction of `store` that has written
    /// nothing before.
    pub(crate) fn fill_links(
        &mut self,
        store: &Store,
        tx: &mut Transaction<'_>,
    ) -> Result<(), Error> {
        for link in admitted_links(store) {
            let (scope, time_ns, exact, reifier) = link?;
            self.put_link(tx, &scope, time_ns, exact, &reifier);
        }
        Ok(())
    }

    /// [`Self::fill_links`] in committed transactions of at most `chunk` links each, for a store
    /// whose links are too many for one.
    pub(crate) fn fill_links_committed(
        &mut self,
        store: &Store,
        chunk: usize,
    ) -> Result<(), Error> {
        let mut tx = store.start_transaction()?;
        let mut scan = scanned_links(store);
        loop {
            let mut links = Vec::with_capacity(chunk);
            for link in scan.by_ref().take(chunk) {
                links.push(link?);
            }
            if links.is_empty() {
                break;
            }
            let times = times_of(store, &links)?;
            for ((scope, reifier), (time_ns, exact)) in links.iter().zip(times) {
                self.put_link(&mut tx, scope, time_ns, exact, reifier);
            }
            tx.commit()?;
            tx = store.start_transaction()?;
        }
        tx.commit()?;
        Ok(())
    }
}

/// The link scope entry of every admitted link of `store`: its scope, key time, whether the time
/// is exact, and its reifier.
fn admitted_links(
    store: &Store,
) -> impl Iterator<Item = Result<(Scope, u64, bool, NamedNode), Error>> + '_ {
    scanned_links(store).map(move |link| {
        let (scope, reifier) = link?;
        let (time_ns, exact) = time_of_reifier(store, &reifier)?;
        Ok((scope, time_ns, exact, reifier))
    })
}

/// The key time of `reifier` and whether it is exact: the greatest of its timestamps.
fn time_of_reifier(store: &Store, reifier: &NamedNode) -> Result<(u64, bool), Error> {
    let timestamp = annotation_values(store, reifier, ONT_TIMESTAMP)?
        .into_iter()
        .max()
        .unwrap_or_default();
    Ok(time_of(&timestamp))
}

/// The scope and reifier of every admitted link of `store`, without its time.
fn scanned_links(store: &Store) -> impl Iterator<Item = Result<(Scope, NamedNode), Error>> + '_ {
    store
        .quads_for_pattern(
            None,
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            Some(GraphNameRef::DefaultGraph),
        )
        .filter_map(|quad| {
            let quad = match quad {
                Ok(quad) => quad,
                Err(e) => return Some(Err(Error::from(e))),
            };
            let (NamedOrBlankNode::NamedNode(reifier), Term::Triple(triple)) =
                (quad.subject, quad.object)
            else {
                return None;
            };
            let NamedOrBlankNode::NamedNode(source) = triple.subject else {
                return None;
            };
            let scope = Scope::Links {
                source: source.into_string(),
                predicate: triple.predicate.into_string(),
            };
            Some(Ok((scope, reifier)))
        })
}

/// The key times of `links`, in their order, read in one share for each core. The reads of a
/// link do not depend on another's.
fn times_of(store: &Store, links: &[(Scope, NamedNode)]) -> Result<Vec<(u64, bool)>, Error> {
    // The wasm32 build has no threads.
    #[cfg(target_arch = "wasm32")]
    let parts: Vec<Result<Vec<(u64, bool)>, Error>> = vec![links
        .iter()
        .map(|(_, reifier)| time_of_reifier(store, reifier))
        .collect()];
    #[cfg(not(target_arch = "wasm32"))]
    let parts: Vec<Result<Vec<(u64, bool)>, Error>> = {
        let threads = std::thread::available_parallelism().map_or(1, |n| n.get());
        let share = links.len().div_ceil(threads).max(1);
        std::thread::scope(|scope| {
            let handles: Vec<_> = links
                .chunks(share)
                .map(|part| {
                    scope.spawn(move || {
                        part.iter()
                            .map(|(_, reifier)| time_of_reifier(store, reifier))
                            .collect()
                    })
                })
                .collect();
            handles
                .into_iter()
                .map(|handle| {
                    handle.join().unwrap_or_else(|_| {
                        Err(anyhow::anyhow!("link scope fill: a worker panicked"))
                    })
                })
                .collect()
        })
    };
    let mut out = Vec::with_capacity(links.len());
    for part in parts {
        out.append(&mut part?);
    }
    Ok(out)
}
