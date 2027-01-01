//! `link_mutations` — the write path for a caller's link additions and
//! removals: sign what the caller did not, resolve each removal to the
//! stored expression (its status stands), write the diff to the store
//! under `persist_lock`, and send the shared links to the link language.

use anyhow::Error as AnyError;

use super::expected_links::ExpectedLinks;
use super::{sign_link_batch, PerspectiveInstance};
use crate::agent::{did_for_context, AgentContext};
use crate::perspectives::monotonic::{committable, refuse_monotonic_removal};
use crate::perspectives::shacl_parser::check_consensus_rule_links;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::prefixes;
use crate::types::{
    DecoratedLinkExpression, DecoratedPerspectiveDiff, Link, LinkExpression, LinkMutations,
    LinkStatus, PerspectiveDiff,
};

impl PerspectiveInstance {
    /// [`Self::link_mutations`], with `presigned`: already signed
    /// expressions committed among the additions as they are — the
    /// caller's signature stands, none is made again. A mount's shape
    /// install signs its entry before the write so the log rule can
    /// refuse it before anything is committed; the diff then commits the
    /// same expression. `expected`, when given, is checked under
    /// `persist_lock` (`persist_link_diff_if`): the diff commits only
    /// while the expected links still stand.
    pub(crate) async fn link_mutations_presigned(
        &mut self,
        mutations: LinkMutations,
        presigned: Vec<LinkExpression>,
        status: LinkStatus,
        context: &AgentContext,
        expected: &[ExpectedLinks],
    ) -> Result<DecoratedPerspectiveDiff, AnyError> {
        if !mutations.additions.is_empty() || !presigned.is_empty() {
            if let Some(agent_did) = context.managed_did() {
                crate::billing::check_compute_credits(agent_did)?;
            }
        }
        let addition_links: Vec<Link> = mutations
            .additions
            .into_iter()
            .map(|input| prefixes::expand_link(Link::from(input)))
            .collect();
        for link in &addition_links {
            link.validate()?;
        }
        check_consensus_rule_links(&addition_links)?;
        let anchor = crate::identity::anchor_for(&did_for_context(context)?);
        let additions = sign_link_batch(addition_links, context, anchor).await?;
        // `status` applies to the additions. A removal keeps the status of the
        // link as stored, so removing a Local link never reaches the link
        // language, and it commits the stored expression, as `remove_link`
        // does. A removal that matches no stored link is dropped, as
        // `remove_links` drops it: nothing is removed, so nothing is
        // persisted, published, committed or returned. The lookup is exact on
        // author and timestamp, so a Local link sent back with its timestamp
        // spelled differently must not go out under the call's status.
        let removals: Vec<LinkExpression> = mutations
            .removals
            .into_iter()
            .map(|removal| {
                let link = LinkExpression::try_from(removal)?;
                let stored = self.sparql_store.get_link(
                    &EvalStop::none(),
                    &link.data.source,
                    link.data.predicate.as_deref(),
                    &link.data.target,
                    &link.author,
                    &link.timestamp,
                )?;
                if stored.is_none() {
                    // Not held, so dropped below; under a monotonic predicate
                    // the call's status decides, and Shared is refused (#1176).
                    refuse_monotonic_removal(&link, &status)?;
                }
                Ok(stored.map(|stored| {
                    let link_status = stored.status.clone().unwrap_or(LinkStatus::Local);
                    let mut stored = LinkExpression::from(stored);
                    stored.status = Some(link_status);
                    stored
                }))
            })
            .collect::<Result<Vec<Option<LinkExpression>>, AnyError>>()?
            .into_iter()
            .flatten()
            .collect();
        // A held link's stored status decides (#1176): a Shared monotonic
        // link ends only as its `monotonic` table entry allows, never by a
        // removal.
        for link in &removals {
            refuse_monotonic_removal(link, link.status.as_ref().unwrap_or(&LinkStatus::Local))?;
        }
        let additions: Vec<LinkExpression> = additions
            .into_iter()
            .chain(presigned)
            .map(|mut l| {
                l.status = Some(status.clone());
                l
            })
            .collect();

        let store_diff = PerspectiveDiff::from(additions.clone(), removals.clone());
        let decorated = |l: LinkExpression| {
            let link_status = l.status.clone().unwrap_or(LinkStatus::Local);
            DecoratedLinkExpression::from((l, link_status))
        };
        let mut decorated_diff = DecoratedPerspectiveDiff {
            additions: additions.into_iter().map(decorated).collect(),
            removals: removals.into_iter().map(decorated).collect(),
        };

        // Write to SPARQL store (primary storage for links)
        self.persist_link_diff_if(&store_diff, true, expected)
            .await?
            .fold_into(&mut decorated_diff);

        // The reply and the link-added event carry the judgement the store wrote.
        decorated_diff.additions = self.stored_judgements(decorated_diff.additions);

        self.record_write(decorated_diff.clone(), None);
        self.pubsub_publish_diff(&decorated_diff).await;

        let shared = |links: &[LinkExpression]| -> Vec<LinkExpression> {
            links
                .iter()
                .filter(|l| l.status == Some(LinkStatus::Shared))
                .cloned()
                .collect()
        };
        let shared_diff =
            PerspectiveDiff::from(shared(&store_diff.additions), shared(&store_diff.removals));
        if !shared_diff.additions.is_empty() || !shared_diff.removals.is_empty() {
            self.spawn_commit_and_handle_error(&committable(&shared_diff));
            // Reset fallback sync interval when new shared links are added
            self.reset_fallback_sync_interval().await;
        }

        // Bill for additions only (removals are free)
        let additions_count = decorated_diff.additions.len();
        if additions_count > 0 {
            if let Some(agent_did) = context.managed_did() {
                let uuid = self.uuid.clone();
                if let Err(e) = crate::billing::bill_compute(
                    agent_did,
                    additions_count as f64 * crate::billing::get_link_write_rate(),
                    "link_write",
                    Some(&format!(
                        "{} additions in perspective {}",
                        additions_count, uuid
                    )),
                ) {
                    log::warn!(
                        "Call exceeded compute credits (link_mutations, additions={}): {:?}",
                        additions_count,
                        e
                    );
                }
            }
        }

        Ok(decorated_diff)
    }
}
