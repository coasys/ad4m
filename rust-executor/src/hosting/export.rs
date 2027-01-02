//! A person's export and import that keep signatures (AR-06 4.10, AR-05 4.9.1).
//!
//! The export holds every perspective the person owns, each link exactly as stored: author,
//! timestamp, data, and the proof (key, signature and anchor). Nothing here signs. The import
//! writes a private perspective's links as they are through [`LinkSink`]; the store checks
//! each signature as it checks a link that arrives by sync, and a link that fails is kept and
//! counted, never dropped and never re-signed. A space's links are not written: its
//! `neighbourhoodUrl` is returned, and the app joins it.

use async_trait::async_trait;
use serde::{Deserialize, Serialize};

use crate::types::{DecoratedLinkExpression, ExpressionProof, LinkExpression};

/// The only format name.
pub const FORMAT: &str = "coasys-export";
/// The only version.
pub const VERSION: u32 = 1;

/// The file a person saves (gzip JSON; plain, with the warning of AR-06 4.14).
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ExportFile {
    pub format: String,
    pub version: u32,
    pub created_at: String,
    pub executor_did: String,
    pub person_did_scid: Option<String>,
    pub device_did: String,
    pub perspectives: Vec<ExportedPerspective>,
}

/// One perspective of the file.
#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ExportedPerspective {
    pub uuid: String,
    pub name: Option<String>,
    /// `private` or `space`.
    pub kind: String,
    pub neighbourhood_url: Option<String>,
    pub links: Vec<LinkExpression>,
}

/// The link as stored, without this executor's verdict: the proof is copied, never made.
pub fn signed_link(link: &DecoratedLinkExpression) -> LinkExpression {
    LinkExpression {
        author: link.author.clone(),
        timestamp: link.timestamp.clone(),
        data: link.data.clone(),
        proof: ExpressionProof {
            key: link.proof.key.clone(),
            signature: link.proof.signature.clone(),
            anchor: link.proof.anchor,
        },
        status: link.status.clone(),
    }
}

/// The export while it is read: its entries, and what they cost so far against `max`. Each
/// entry and each link is charged its JSON size (no shorter than the strings the record holds)
/// plus three times its inline size (a growing vector holds its old buffer beside one twice as
/// large while it moves). The charge bounds the memory the records hold, and the JSON of the
/// file. `tests/export_memory.rs` measures it.
pub struct ExportBuild {
    perspectives: Vec<ExportedPerspective>,
    charged: u64,
    max: u64,
}

impl ExportBuild {
    pub fn new(max: u64) -> Self {
        Self {
            perspectives: Vec::new(),
            charged: 0,
            max,
        }
    }

    fn charge<T: Serialize>(&mut self, record: &T) -> Result<(), ExportError> {
        let json = serde_json::to_vec(record)
            .map(|json| json.len() as u64 + 1)
            .unwrap_or(u64::MAX);
        self.charged = self
            .charged
            .saturating_add(json)
            .saturating_add(3 * std::mem::size_of::<T>() as u64);
        if self.charged > self.max {
            return Err(ExportError::TooLarge {
                bytes: self.charged,
                max: self.max,
            });
        }
        Ok(())
    }

    /// Starts the entry of a perspective. A space carries its URL, and its links are not read.
    pub fn perspective(
        &mut self,
        uuid: &str,
        name: Option<String>,
        neighbourhood_url: Option<String>,
    ) -> Result<(), ExportError> {
        let entry = ExportedPerspective {
            uuid: uuid.to_string(),
            name,
            kind: if neighbourhood_url.is_some() {
                "space"
            } else {
                "private"
            }
            .into(),
            neighbourhood_url,
            links: Vec::new(),
        };
        self.charge(&entry)?;
        self.perspectives.push(entry);
        Ok(())
    }

    /// Adds `link`, as stored, to the entry started last.
    pub fn link(&mut self, link: &DecoratedLinkExpression) -> Result<(), ExportError> {
        let record = signed_link(link);
        self.charge(&record)?;
        if let Some(entry) = self.perspectives.last_mut() {
            entry.links.push(record);
        }
        Ok(())
    }

    /// The file, each entry's links in time order. The sort works in place, so it adds no
    /// buffer.
    pub fn finish(
        mut self,
        executor_did: &str,
        person_did_scid: Option<String>,
        device_did: &str,
        now_iso: String,
    ) -> ExportFile {
        for entry in &mut self.perspectives {
            entry.links.sort_unstable_by(|a, b| {
                let at = chrono::DateTime::parse_from_rfc3339(&a.timestamp).unwrap_or_default();
                let bt = chrono::DateTime::parse_from_rfc3339(&b.timestamp).unwrap_or_default();
                at.cmp(&bt)
            });
        }
        ExportFile {
            format: FORMAT.into(),
            version: VERSION,
            created_at: now_iso,
            executor_did: executor_did.to_string(),
            person_did_scid,
            device_did: device_did.to_string(),
            perspectives: self.perspectives,
        }
    }
}

/// Why a file is refused.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ImportRefusal {
    WrongFormat,
    UnsupportedVersion(u32),
    TooLarge { bytes: u64, max: u64 },
}

impl std::fmt::Display for ImportRefusal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ImportRefusal::WrongFormat => write!(f, "invalid: not a {FORMAT} file"),
            ImportRefusal::UnsupportedVersion(v) => {
                write!(f, "invalid: export version {v} is not {VERSION}")
            }
            ImportRefusal::TooLarge { bytes, max } => {
                write!(f, "too-large: {bytes} bytes is over the limit of {max}")
            }
        }
    }
}

/// Step 1 of the import: the format, the version and the executor's own size limit (no
/// per-tenant limit applies).
pub fn check_file(file: &ExportFile, bytes: u64, max_bytes: u64) -> Result<(), ImportRefusal> {
    if file.format != FORMAT {
        return Err(ImportRefusal::WrongFormat);
    }
    if file.version != VERSION {
        return Err(ImportRefusal::UnsupportedVersion(file.version));
    }
    if bytes > max_bytes {
        return Err(ImportRefusal::TooLarge {
            bytes,
            max: max_bytes,
        });
    }
    Ok(())
}

/// Where an import writes: a new private perspective of the importing person, and its links
/// as they are.
#[async_trait]
pub trait LinkSink: Send {
    /// Makes a perspective named `name`, owned by the importing person; answers its uuid.
    async fn new_perspective(&mut self, name: Option<String>) -> Result<String, String>;
    /// Writes `link` unchanged; answers whether the store judged its signature valid.
    async fn write(&mut self, perspective: &str, link: LinkExpression) -> Result<bool, String>;
}

/// What an import did.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ImportReport {
    /// `(file uuid, new uuid)` per private perspective.
    pub perspectives: Vec<(String, String)>,
    pub links_written: u64,
    /// Written with a failed signature check, and counted.
    pub links_invalid: u64,
    /// The spaces of the file: the app joins each.
    pub neighbourhood_urls: Vec<String>,
}

/// Steps 2 and 3 of the import.
pub async fn import_into(
    sink: &mut dyn LinkSink,
    file: &ExportFile,
) -> Result<ImportReport, String> {
    let mut report = ImportReport::default();
    for p in &file.perspectives {
        if p.kind == "space" {
            if let Some(url) = &p.neighbourhood_url {
                report.neighbourhood_urls.push(url.clone());
            }
            continue;
        }
        let uuid = sink.new_perspective(p.name.clone()).await?;
        for link in &p.links {
            report.links_written += 1;
            if !sink.write(&uuid, link.clone()).await? {
                report.links_invalid += 1;
            }
        }
        report.perspectives.push((p.uuid.clone(), uuid));
    }
    Ok(report)
}

/// The agent whose links an export reads and an import writes: `owner`, or the main agent
/// for the perspectives that have no owner (`None` before a main agent exists).
fn acting_agent(owner: Option<&str>) -> Option<String> {
    owner
        .map(str::to_string)
        .or_else(|| crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()).ok())
}

/// The executor's real sink: perspectives owned by `owner` (`None`: the main agent, whose
/// perspectives have no owner), links through `PerspectiveInstance::add_link_expression` (a
/// proof that arrived with the link is judged as a peer's is).
pub struct LivePerspectives {
    pub owner: Option<String>,
}

#[async_trait]
impl LinkSink for LivePerspectives {
    async fn new_perspective(&mut self, name: Option<String>) -> Result<String, String> {
        let name = name.unwrap_or_default();
        let handle = match &self.owner {
            Some(owner) => crate::types::PerspectiveHandle::new_with_owner(name, owner.clone()),
            None => crate::types::PerspectiveHandle::new(
                uuid::Uuid::new_v4().to_string(),
                Some(name),
                None,
                None,
                crate::types::PerspectiveState::Private,
            ),
        };
        let uuid = handle.uuid.clone();
        crate::perspectives::add_perspective(handle, None).await?;
        Ok(uuid)
    }

    async fn write(&mut self, perspective: &str, link: LinkExpression) -> Result<bool, String> {
        // As the owner, so a `Local` link lands in the owner's private store.
        let mut instance = crate::perspectives::get_perspective(perspective)
            .ok_or_else(|| format!("no perspective {perspective}"))?
            .viewed_as(acting_agent(self.owner.as_deref()).as_deref());
        let status = link
            .status
            .clone()
            .unwrap_or(crate::types::LinkStatus::Local);
        let written = instance
            .add_link_expression(link, status, None)
            .await
            .map_err(|e| e.to_string())?;
        Ok(!matches!(
            written.verdict,
            Some(crate::identity::verdict::LinkVerdict::Invalid(_))
        ))
    }
}

/// The export of every perspective `owner` owns (`None`: the main agent's, which have no
/// owner), as the file holds it. `readable` is the caller's READ scope on perspectives
/// (`None`: all); a perspective outside it is as good as not owned. `only` narrows the export
/// to those uuids; naming one that `owner` does not own, or the caller may not read, is
/// `Err(uuid)`, so an export never holds another's perspective or one the token cannot read.
/// The links are read one by one into an [`ExportBuild`], which charges each record: the read
/// stops with [`ExportError::TooLarge`] as soon as the charge passes `max_bytes`, so an
/// oversized export is never held whole in memory.
#[allow(clippy::too_many_arguments)]
pub async fn export_owned(
    owner: Option<&str>,
    only: Option<&[String]>,
    readable: Option<&std::collections::BTreeSet<String>>,
    executor_did: &str,
    person_did_scid: Option<String>,
    device_did: &str,
    now_iso: String,
    max_bytes: u64,
) -> Result<ExportFile, ExportError> {
    let mut mine = Vec::new();
    for handle in crate::perspectives::all_handles() {
        let owned = match owner {
            Some(owner) => handle.is_owned_by(owner),
            None => handle.is_unowned(),
        };
        if owned && readable.is_none_or(|scope| scope.contains(&handle.uuid)) {
            mine.push(handle);
        }
    }
    if let Some(only) = only {
        if let Some(foreign) = only
            .iter()
            .find(|uuid| !mine.iter().any(|h| &h.uuid == *uuid))
        {
            return Err(ExportError::NotYours(foreign.clone()));
        }
        mine.retain(|h| only.contains(&h.uuid));
    }
    let mut build = ExportBuild::new(max_bytes);
    for handle in mine {
        build.perspective(&handle.uuid, handle.name.clone(), handle.shared_url.clone())?;
        // A space carries its URL and no links: its links are not read.
        if handle.shared_url.is_none() {
            // A closed private perspective opens for its links.
            let instance = crate::perspectives::get_perspective(&handle.uuid).ok_or_else(|| {
                ExportError::Failed(format!("perspective {} did not open", handle.uuid))
            })?;
            let mut over = None;
            // The owner's view with the links that are not admitted: the shared links, the
            // owner's `Local` links, each with its verdict.
            instance
                .viewed_as(acting_agent(owner).as_deref())
                .with_unadmitted()
                .sparql_store
                .for_each_matched_link(
                    &crate::perspectives::sparql_store::EvalStop::none(),
                    None,
                    None,
                    None,
                    None,
                    None,
                    |link| match build.link(&link) {
                        Ok(()) => std::ops::ControlFlow::Continue(()),
                        Err(e) => {
                            over = Some(e);
                            std::ops::ControlFlow::Break(())
                        }
                    },
                )
                .map_err(|e| ExportError::Failed(e.to_string()))?;
            if let Some(e) = over {
                return Err(e);
            }
        }
    }
    Ok(build.finish(executor_did, person_did_scid, device_did, now_iso))
}

/// Why an export is refused.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ExportError {
    /// The caller named a perspective it does not own (or that does not exist).
    NotYours(String),
    Failed(String),
    /// The links are over the size limit: the read stopped at `bytes`.
    TooLarge {
        bytes: u64,
        max: u64,
    },
}

#[cfg(test)]
mod tests;
