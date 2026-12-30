//! The links a mount writes, told apart from everyone else's by a ledger
//! in the store: every `Local` record link a mount writes is stored together with an
//! `ad4m://ontology/mountedBy <lang>` mark on its reifier
//! (`SparqlStore::replace_mount_links`), in one transaction. The mark is in the
//! store's own metadata vocabulary, which every link write and import
//! refuses (`is_link_metadata`), so only the mount engine can set it; it
//! goes with the reifier when the link is removed.
//!
//! A mount removes only links it marked ([`MountWritten`]). A user's or
//! app's own link under `<lang>://` — any author, any timestamp, even the
//! same triple as a mounted value — is never swept or adopted, and a
//! `Shared` link on a bookkeeping predicate is never touched.

use std::collections::HashSet;

use anyhow::Error as AnyError;

use super::PerspectiveInstance;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{
    DecoratedLinkExpression, DecoratedPerspectiveDiff, ExpressionProof, Link, LinkExpression,
    LinkStatus,
};

/// How often a test's mounts read the ledger (`mount_written`).
#[cfg(test)]
pub(super) static LEDGER_READS: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

/// The reifiers one mount wrote, as the ledger lists them.
pub(super) struct MountWritten(HashSet<String>);

impl MountWritten {
    /// Record that the mount wrote `links` (`replace_mount_links`' result).
    pub(super) fn extend(&mut self, links: &[LinkExpression]) {
        self.0.extend(links.iter().map(SparqlStore::reifier_of));
    }

    /// Whether the mount wrote `link` (and it is still `Local`).
    pub(super) fn contains(&self, link: &DecoratedLinkExpression) -> bool {
        link.status == Some(LinkStatus::Local)
            && self
                .0
                .contains(&SparqlStore::reifier_of(&LinkExpression::from(
                    link.clone(),
                )))
    }
}

impl PerspectiveInstance {
    /// The links the mount of `lang` wrote.
    pub(super) fn mount_written(&self, lang: &str) -> Result<MountWritten, AnyError> {
        #[cfg(test)]
        LEDGER_READS.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        Ok(MountWritten(
            self.mirror_view()?.sparql_store.mount_written(lang)?,
        ))
    }

    /// `(language, address)` when `link` is a marked mirror link, read before
    /// the store deletes the mark with the link.
    pub(super) fn mirror_drop_of(&self, link: &LinkExpression) -> Option<(String, String)> {
        let decorated = DecoratedLinkExpression::from((link.clone(), LinkStatus::Local));
        if !self.sparql_store.is_mount_link(&decorated).unwrap_or(false) {
            return None;
        }
        let (lang, address) = link.data.source.split_once("://")?;
        // `lang://` is a stored source, so an empty address still counts.
        if lang.is_empty() {
            return None;
        }
        Some((lang.to_string(), address.to_string()))
    }

    /// [`Self::add_mount_links_by`] with the language as the author and now
    /// as the time.
    #[cfg(test)]
    pub(super) async fn add_mount_links(
        &mut self,
        lang: &str,
        links: Vec<Link>,
    ) -> Result<Vec<LinkExpression>, AnyError> {
        self.add_mount_links_by(lang, links, None, None).await
    }

    /// Write `links` as the mount of `lang`'s own `Local` links with the
    /// record's provenance (mount design §6.2): `author` (absent or empty:
    /// the language address) and `timestamp` (absent or empty: now), and no signature.
    /// The executor never signs a mirror link as an agent: it only repeats
    /// what the language said, so the stored verdict is false, which is
    /// true. Stored and marked in one transaction (under `persist_lock`, as
    /// every store write), then Prolog facts and the link events as for any
    /// write (`Local`: no commit). Returns the links it wrote.
    #[cfg(test)]
    pub(super) async fn add_mount_links_by(
        &mut self,
        lang: &str,
        links: Vec<Link>,
        author: Option<&str>,
        timestamp: Option<&str>,
    ) -> Result<Vec<LinkExpression>, AnyError> {
        let author = author
            .filter(|value| !value.is_empty())
            .map(str::to_string)
            .unwrap_or_else(|| lang.to_string());
        let timestamp = timestamp
            .filter(|value| !value.is_empty())
            .map(str::to_string)
            .unwrap_or_else(|| {
                chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
            });
        let mut expressions = Vec::with_capacity(links.len());
        for link in links {
            link.validate()?;
            expressions.push(LinkExpression {
                author: author.clone(),
                timestamp: timestamp.clone(),
                data: link.normalize(),
                proof: ExpressionProof::default(),
                status: Some(LinkStatus::Local),
            });
        }
        let mirror = self.mirror_view()?;
        let (written, _removed) = {
            let _persisting = self
                .persist_lock
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            mirror
                .sparql_store
                .replace_mount_links(&[], &expressions, lang)?
        };
        let decorated = DecoratedPerspectiveDiff::from_additions(
            written
                .iter()
                .cloned()
                .map(|l| DecoratedLinkExpression::from((l, LinkStatus::Local)))
                .collect(),
        );
        self.record_write(decorated.clone(), None);
        // On the owner handle: a `Local` link's event goes to the agent whose
        // private store holds it — the mount's owner — which is who its
        // queries can widen to see it.
        mirror.pubsub_publish_diff(&decorated).await;
        Ok(written)
    }

    /// Remove `removals` and write `links` in one store transaction
    /// ([`SparqlStore::replace_mount_links`]), then the same Prolog facts
    /// and link events each half would publish on its own. Returns the
    /// links actually stored and the links actually removed. An addition
    /// whose reifier already belongs to someone else is not in the stored
    /// list.
    pub(super) async fn replace_mount_record(
        &mut self,
        lang: &str,
        removals: Vec<LinkExpression>,
        links: Vec<Link>,
        author: Option<&str>,
        timestamp: Option<&str>,
    ) -> Result<(Vec<LinkExpression>, Vec<LinkExpression>), AnyError> {
        let author = author
            .filter(|value| !value.is_empty())
            .map(str::to_string)
            .unwrap_or_else(|| lang.to_string());
        let timestamp = timestamp
            .filter(|value| !value.is_empty())
            .map(str::to_string)
            .unwrap_or_else(|| {
                chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true)
            });
        let mut expressions = Vec::with_capacity(links.len());
        for link in links {
            link.validate()?;
            expressions.push(LinkExpression {
                author: author.clone(),
                timestamp: timestamp.clone(),
                data: link.normalize(),
                proof: ExpressionProof::default(),
                status: Some(LinkStatus::Local),
            });
        }
        let mirror = self.mirror_view()?;
        let (written, removed) = {
            let _persisting = self
                .persist_lock
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            mirror
                .sparql_store
                .replace_mount_links(&removals, &expressions, lang)?
        };
        if !removed.is_empty() {
            let decorated = DecoratedPerspectiveDiff::from_removals(
                removed
                    .iter()
                    .cloned()
                    .map(|l| DecoratedLinkExpression::from((l, LinkStatus::Local)))
                    .collect(),
            );
            self.update_prolog_engines(decorated.clone()).await;
            mirror.pubsub_publish_diff(&decorated).await;
        }
        if !written.is_empty() {
            let decorated = DecoratedPerspectiveDiff::from_additions(
                written
                    .iter()
                    .cloned()
                    .map(|l| DecoratedLinkExpression::from((l, LinkStatus::Local)))
                    .collect(),
            );
            self.record_write(decorated.clone(), None);
            mirror.pubsub_publish_diff(&decorated).await;
        }
        Ok((written, removed))
    }
}
