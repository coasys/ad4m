//! Which purpose holds which class (mount design §4.4). Claims are not
//! stored: the `classes` of the entry in force for a purpose are held by
//! that purpose (`mount_entry::mounts_in_force`), and end with it (a new
//! entry without them, or an unmount).
//!
//! A class is its target class IRI, and a mounted class is named after the
//! IRI's last segment (#1981), so the IRI is the only key checked. Before a
//! mount writes its entry, `check_class_ownership` refuses a shape set that
//! takes a class IRI held by another purpose, or a class with shape links
//! that no purpose holds (registered by hand). Peers do not check anything:
//! only the member who mounts writes shapes.

use std::collections::HashMap;

use anyhow::Error as AnyError;

use super::PerspectiveInstance;
use crate::perspectives::shacl_parser::class_name_of;

// Shape parsing and the ownership check run only when a mount writes its
// entry — the engine side, native-only.
#[cfg(not(target_arch = "wasm32"))]
use super::mount_entry::PurposeInForce;
#[cfg(not(target_arch = "wasm32"))]
use crate::languages::mount_types::MountShapes;
#[cfg(not(target_arch = "wasm32"))]
use crate::perspectives::shacl_parser::SHACLShape;
#[cfg(not(target_arch = "wasm32"))]
use crate::types::LinkQuery;
#[cfg(not(target_arch = "wasm32"))]
use anyhow::anyhow;
#[cfg(not(target_arch = "wasm32"))]
use std::collections::{BTreeMap, HashSet};

/// Parse a `mountShapes()` set into the shapes `register_shapes` writes,
/// refusing a shape whose name is not the last segment of its target class
/// (#1981) and a set that names one class twice.
#[cfg(not(target_arch = "wasm32"))]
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
    /// Refuse `shapes` for `lang_address` in `purpose` when one of its
    /// classes is held by another purpose in force, or is a class with
    /// shape links that no purpose holds. A class `purpose` holds already
    /// may be installed over (a new build, a new shapes version).
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn check_class_ownership(
        &self,
        lang_address: &str,
        purpose: &str,
        shapes: &[SHACLShape],
        in_force: &BTreeMap<String, PurposeInForce>,
    ) -> Result<(), AnyError> {
        let installed: HashSet<String> = self.class_nodes().await?.into_iter().collect();
        for shape in shapes {
            let target = shape.target_class.as_str();
            let holder = in_force
                .values()
                .find(|p| p.classes().iter().any(|c| c == target));
            let held = match holder {
                Some(p) if p.purpose == purpose => continue,
                Some(p) => format!(
                    "it is held by purpose {} (language {})",
                    p.purpose,
                    p.language().unwrap_or("none")
                ),
                None if installed.contains(target) => {
                    "it exists and is not from a mount".to_string()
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

    /// The names and target class IRIs of the classes the purpose that
    /// mounts `lang_address` holds: the classes its records may name.
    pub(super) async fn mount_own_classes(
        &self,
        lang_address: &str,
    ) -> Result<HashMap<String, String>, AnyError> {
        // Each claimed class by its IRI and by its bare name, both mapped
        // to the IRI: a record names its class by either, and is expanded
        // with the claimed class's shape, never with another class of the
        // same name (final review P2-2).
        Ok(self
            .purposes_in_force()
            .await?
            .into_values()
            .filter(|p| p.language() == Some(lang_address))
            .flat_map(|p| p.classes().to_vec())
            .flat_map(|iri| [(class_name_of(&iri), iri.clone()), (iri.clone(), iri)])
            .collect())
    }

    /// Every class node with a class index link (`<class> rdf://type
    /// ad4m://SubjectClass`).
    #[cfg(not(target_arch = "wasm32"))]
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
