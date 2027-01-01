//! The ordering entry for members just appended to an ordered collection.

use super::PerspectiveInstance;
use crate::agent::AgentContext;
use crate::types::{DecoratedLinkExpression, LinkStatus};
use anyhow::Error as AnyError;
use std::collections::HashMap;

impl PerspectiveInstance {
    /// Write the ordering entry for `added` members just appended to `source`'s `predicate`
    /// collection, whose members before the append were `members` (target, timestamp). A
    /// collection whose class declares no ordering gets nothing. The members keep their order
    /// and the new ones follow, so this is `apply_collection_ordering` for an append.
    #[allow(clippy::too_many_arguments)]
    pub(crate) async fn order_appended(
        &mut self,
        source: &str,
        predicate: &str,
        members: &[(String, String)],
        added: &[String],
        status: LinkStatus,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        let mut desired: Vec<String> = members.iter().map(|(target, _)| target.clone()).collect();
        for target in added {
            if !desired.contains(target) {
                desired.push(target.clone());
            }
        }
        self.apply_collection_ordering(
            source, predicate, members, &desired, true, status, batch_id, context,
        )
        .await
    }
}

/// Whether `effective` counts for a later add in its batch.
///
/// A staged link counts even when [`DecoratedLinkExpression::counts`] is
/// false. The ordinary check of a staged addition is `cantCheck` while the
/// local signer's head is outside the admit window, and the commit signs
/// that addition again.
pub(crate) fn counts_or_staged(effective: &super::batch_view::EffectiveLink) -> bool {
    effective.staged || effective.link.counts()
}

/// Members an append that stores its entries as `status` may chain onto.
///
/// Each item of `links` is the expression and whether this batch staged it,
/// and the result items are `(target, timestamp)`. A staged link counts here
/// the way [`counts_or_staged`] counts it. A Shared append leaves out a member
/// whose counting links are all [`LinkStatus::Local`]: peers receive the new
/// entry and never that member, so `after` must not name it. A stored Local
/// link this batch has staged again as Shared is passed with that Shared
/// status, so the member stays. A member that also has a Shared counting
/// link stays, once, with the earliest timestamp
/// among its counting links that are not Local (a tie keeps the first). A
/// link that does not count, and a Local link, do not supply that timestamp.
/// `reconstruct` places an unpositioned member by that timestamp, and this
/// list is not sorted by it: a batch lists committed links before staged
/// additions. A Local append keeps every link, in the order they were given.
pub(crate) fn members_for_append(
    links: &[(DecoratedLinkExpression, bool)],
    status: &LinkStatus,
) -> Vec<(String, String)> {
    if *status != LinkStatus::Shared {
        return links
            .iter()
            .map(|(link, _staged)| (link.data.target.clone(), link.timestamp.clone()))
            .collect();
    }
    let counts = |link: &DecoratedLinkExpression, staged: bool| staged || link.counts();
    let mut on_chain: HashMap<&str, bool> = HashMap::new();
    for (link, staged) in links {
        if !counts(link, *staged) {
            continue;
        }
        let shared = link.status.as_ref() != Some(&LinkStatus::Local);
        on_chain
            .entry(link.data.target.as_str())
            .and_modify(|flag| *flag |= shared)
            .or_insert(shared);
    }
    let mut index_of: HashMap<&str, usize> = HashMap::new();
    let mut out: Vec<(String, String)> = Vec::new();
    for (link, staged) in links {
        if !on_chain
            .get(link.data.target.as_str())
            .copied()
            .unwrap_or(false)
        {
            continue;
        }
        // The same cut as the `shared` flag above. The target stays on the
        // chain; only a counting link that is not Local moves its timestamp.
        if !counts(link, *staged) || link.status.as_ref() == Some(&LinkStatus::Local) {
            continue;
        }
        let target = link.data.target.as_str();
        if let Some(&i) = index_of.get(target) {
            if link.timestamp.as_str() < out[i].1.as_str() {
                out[i].1 = link.timestamp.clone();
            }
        } else {
            index_of.insert(target, out.len());
            out.push((link.data.target.clone(), link.timestamp.clone()));
        }
    }
    out
}

/// The order of a collection after an append: the members in the order the ordering entries
/// give them now (not the order the links were listed in), then those of `desired` that are
/// new.
pub(super) fn appended_order(
    strategy: &dyn crate::perspectives::ordering::OrderingStrategy,
    members: &[(String, String)],
    entries: &[crate::perspectives::ordering::OrderingEntry],
    desired: &[String],
) -> Vec<String> {
    let mut order = strategy.reconstruct(members, entries);
    let new: Vec<String> = desired
        .iter()
        .filter(|t| !order.contains(t))
        .cloned()
        .collect();
    order.extend(new);
    order
}
