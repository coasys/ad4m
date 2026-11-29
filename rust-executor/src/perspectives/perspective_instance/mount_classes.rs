//! Which mount owns which class (design §2.2: one mount per class set).
//! A mount claims every class it installs with links it writes outside
//! its own address space:
//!
//! ```text
//! ad4m://mounted_class/<name> -[ad4m://mounted_by]->     <lang>://project
//! ad4m://mounted_class/<name> -[ad4m://mounted_target]-> <target class IRI>
//! ```
//!
//! A class is its target class IRI, and a mounted class is named after the
//! IRI's last segment (#1981), so the IRI is the only key checked. Before
//! any install `check_class_ownership` refuses a shape set that takes a
//! class IRI this language does not own: another mount's, or a class no
//! mount installed. Claims count only when the claiming mount wrote them
//! (`mount_links`).

use std::collections::{HashMap, HashSet};

use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;

use super::PerspectiveInstance;
use crate::languages::mount_types::MountShapes;
use crate::languages::LanguageController;
use crate::perspectives::shacl_parser::{class_name_of, SHACLShape};
use crate::types::{Link, LinkQuery};

const CLAIM_SOURCE_PREFIX: &str = "ad4m://mounted_class/";
const CLAIM_OWNER: &str = "ad4m://mounted_by";
const CLAIM_TARGET: &str = "ad4m://mounted_target";

/// One class a mount claimed.
struct ClassClaim {
    name: String,
    /// The language that installed it.
    owner: String,
    /// Every target class IRI it was installed with.
    targets: Vec<String>,
}

/// Parse a `mountShapes()` set into the shapes `register_shapes` writes,
/// refusing a shape whose name is not the last segment of its target class
/// (#1981) and a set that names one class twice.
pub(super) fn parse_mount_shapes(
    lang_address: &str,
    shapes: &MountShapes,
) -> Result<Vec<SHACLShape>, AnyError> {
    let mut targets: HashMap<String, String> = HashMap::new();
    let mut parsed = Vec::new();
    for shape in &shapes.shapes {
        let shacl: SHACLShape = serde_json::from_value(shape.shape.clone()).map_err(|e| {
            anyhow!(
                "cannot mount {lang_address}: the shape of class {} does not parse: {e}",
                shape.name
            )
        })?;
        let segment = class_name_of(&shacl.target_class);
        if segment != shape.name {
            return Err(anyhow!(
                "cannot mount {lang_address}: class {} is named {}, but a mounted class \
                 must be named after the last segment of its target class ({segment})",
                shacl.target_class,
                shape.name
            ));
        }
        if let Some(other) = targets.insert(shacl.target_class.clone(), shape.name.clone()) {
            return Err(anyhow!(
                "cannot mount {lang_address}: it declares class {other} ({}) twice",
                shacl.target_class
            ));
        }
        parsed.push(shacl);
    }
    Ok(parsed)
}

impl PerspectiveInstance {
    /// Refuse `shapes` for `lang_address` when one of its classes takes a
    /// class IRI that is in use and not `lang_address`'s own: a class
    /// another mount claimed, or a registered class no mount claimed.
    pub(super) async fn check_class_ownership(
        &self,
        lang_address: &str,
        shapes: &[SHACLShape],
    ) -> Result<(), AnyError> {
        let claims = self.class_claims().await?;
        let installed: HashSet<String> = self.class_nodes().await?.into_iter().collect();
        for shape in shapes {
            let target = shape.target_class.as_str();
            let owner = claims
                .iter()
                .find(|c| c.targets.iter().any(|t| t == target))
                .map(|c| c.owner.as_str());
            let held = match owner {
                Some(owner) if owner == lang_address => continue,
                Some(owner) => format!("it belongs to mounted language {owner}"),
                None if installed.contains(target) => {
                    "it is a class no mount installed".to_string()
                }
                None => continue,
            };
            return Err(anyhow!(
                "cannot mount {lang_address}: class {} ({target}) is already in this \
                 perspective and {held}",
                class_name_of(target)
            ));
        }
        Ok(())
    }

    /// Claim every class of `shapes` for `lang_address` (the links this
    /// language does not hold yet).
    ///
    /// Spike limit: claims are permanent. Neither `unmount` nor a refresh
    /// that drops a class or moves it to a new IRI or node releases
    /// anything, and a failed install keeps what it claimed. So the names,
    /// IRIs and nodes a language ever installed stay its own in this
    /// perspective: the same language address may remount and refresh,
    /// but no other language — a new version of it at a new address
    /// included — can take them. Releasing a claim safely needs the
    /// retained SDNA removed with it, which the spike does not do.
    pub(super) async fn claim_mount_classes(
        &mut self,
        lang_address: &str,
        shapes: &[SHACLShape],
    ) -> Result<(), AnyError> {
        let held: Vec<ClassClaim> = self
            .class_claims()
            .await?
            .into_iter()
            .filter(|c| c.owner == lang_address)
            .collect();
        let mut links = Vec::new();
        for shape in shapes {
            let name = class_name_of(&shape.target_class);
            let source = format!("{CLAIM_SOURCE_PREFIX}{name}");
            let claim = held.iter().find(|c| c.name == name);
            if claim.is_none() {
                links.push(Link {
                    source: source.clone(),
                    predicate: Some(CLAIM_OWNER.to_string()),
                    target: format!("{lang_address}://project"),
                });
            }
            if !claim.is_some_and(|c| c.targets.contains(&shape.target_class)) {
                links.push(Link {
                    source,
                    predicate: Some(CLAIM_TARGET.to_string()),
                    target: shape.target_class.clone(),
                });
            }
        }
        if !links.is_empty() {
            self.add_mount_links(lang_address, links).await?;
        }
        Ok(())
    }

    /// The names and target class IRIs of every class `lang_address`
    /// claimed: the classes its records may name.
    pub(super) async fn mount_own_classes(
        &self,
        lang_address: &str,
    ) -> Result<HashSet<String>, AnyError> {
        Ok(self
            .class_claims()
            .await?
            .into_iter()
            .filter(|c| c.owner == lang_address)
            .flat_map(|c| std::iter::once(c.name).chain(c.targets))
            .collect())
    }

    /// Every class claim in the store.
    async fn class_claims(&self) -> Result<Vec<ClassClaim>, AnyError> {
        let by_predicate = |predicate: &str| LinkQuery {
            predicate: Some(predicate.to_string()),
            ..Default::default()
        };
        // A claim counts only when the mount it names wrote it.
        let mut written = self.mount_written_by_language();
        let mut claims: Vec<ClassClaim> = Vec::new();
        for link in self.get_links(&by_predicate(CLAIM_OWNER)).await? {
            let Some(name) = link.data.source.strip_prefix(CLAIM_SOURCE_PREFIX) else {
                continue;
            };
            let Ok((owner, _)) = LanguageController::parse_expr_url(&link.data.target) else {
                continue;
            };
            if written.wrote(&owner, &link)? {
                claims.push(ClassClaim {
                    name: name.to_string(),
                    owner,
                    targets: Vec::new(),
                });
            }
        }
        for predicate in [CLAIM_TARGET] {
            for link in self.get_links(&by_predicate(predicate)).await? {
                let Some(name) = link.data.source.strip_prefix(CLAIM_SOURCE_PREFIX) else {
                    continue;
                };
                let Some(claim) = claims.iter_mut().find(|c| c.name == name) else {
                    continue;
                };
                if written.wrote(&claim.owner, &link)? {
                    claim.targets.push(link.data.target);
                }
            }
        }
        Ok(claims)
    }

    /// Every class node of the installed SHACL (`rdf://type
    /// ad4m://SubjectClass`).
    async fn class_nodes(&self) -> Result<Vec<String>, AnyError> {
        let mut nodes: Vec<String> = self
            .get_links(&LinkQuery {
                predicate: Some("rdf://type".to_string()),
                target: Some("ad4m://SubjectClass".to_string()),
                ..Default::default()
            })
            .await?
            .into_iter()
            .map(|l| l.data.source)
            .collect();
        nodes.sort();
        nodes.dedup();
        Ok(nodes)
    }
}
