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
        for quad in store.quads_for_pattern(
            None,
            Some(NamedNodeRef::new_unchecked(RDF_REIFIES)),
            None,
            Some(GraphNameRef::DefaultGraph),
        ) {
            let quad = quad?;
            let (NamedOrBlankNode::NamedNode(reifier), Term::Triple(triple)) =
                (quad.subject, quad.object)
            else {
                continue;
            };
            let NamedOrBlankNode::NamedNode(source) = triple.subject else {
                continue;
            };
            let timestamp = annotation_values(store, &reifier, ONT_TIMESTAMP)?
                .into_iter()
                .max()
                .unwrap_or_default();
            let (time_ns, exact) = time_of(&timestamp);
            let scope = Scope::Links {
                source: source.into_string(),
                predicate: triple.predicate.into_string(),
            };
            self.put_link(tx, &scope, time_ns, exact, &reifier);
        }
        Ok(())
    }
}
