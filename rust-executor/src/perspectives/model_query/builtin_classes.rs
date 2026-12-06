//! Built-in abstract classes (#1446).
//!
//! A built-in abstract class is declared here, as SHACL JSON beside the flow
//! classes in `hardwired_sdna/`, and is never written into a perspective. A
//! query names it by its URI (`ad4m://TextContent`); its shape comes from
//! this module, so an app class registered under the same name cannot take
//! it over. Aliases name it by its local name (`alias: { TextContent: "text" }`),
//! the same key an app's own abstract class would use.
//!
//! The SDK mirrors each one as an `@Model({ abstract: true })` class that
//! queries by the URI and is never registered (`core/src/perspectives/TextContent.ts`;
//! a test compares the two).

use super::shape::load_shape_from_store;
use super::types::ModelShape;
use crate::perspectives::shacl_parser::parse_shacl_to_links;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{ExpressionProof, LinkExpression, LinkStatus};
use std::collections::HashMap;
use std::sync::{Arc, OnceLock};

/// `TextContent { text }`: text a view or an LLM can read. `text` may contain
/// HTML or Markdown.
pub const TEXT_CONTENT_URI: &str = "ad4m://TextContent";
pub(crate) const TEXT_CONTENT_SDNA: &str = include_str!("../hardwired_sdna/text_content.json");

/// `Mentioning { mentions }`: a record that mentions agents, a relation to
/// their DIDs. Any class with a relation named or aliased `mentions` conforms,
/// under any predicate, with text or without. The waker's mention
/// subscription reads it
/// (`get_mention_waker_config`).
pub const MENTIONING_URI: &str = "ad4m://Mentioning";
pub(crate) const MENTIONING_SDNA: &str = include_str!("../hardwired_sdna/mentioning.json");

/// `Container { children }`: what holds other records. A record is contained
/// in P when `P ad4m://has_child X` exists, whatever P is, or when P is an
/// instance of a class that conforms to `Container` and links X through that
/// class's `children` relation (see [`super::containment`]).
pub const CONTAINER_URI: &str = "ad4m://Container";
pub(crate) const CONTAINER_SDNA: &str = include_str!("../hardwired_sdna/container.json");

/// URI, name aliases use, SHACL JSON, whether it reads its own rows (see
/// [`Builtin::member`]).
const BUILTINS: &[(&str, &str, &str, bool)] = &[
    (TEXT_CONTENT_URI, "TextContent", TEXT_CONTENT_SDNA, false),
    (MENTIONING_URI, "Mentioning", MENTIONING_SDNA, false),
    (CONTAINER_URI, "Container", CONTAINER_SDNA, true),
];

/// A built-in abstract class.
#[derive(Debug)]
pub struct Builtin {
    /// The name aliases key it by.
    pub name: &'static str,
    pub shape: Arc<ModelShape>,
    /// The shape a query over the built-in reads beside its conforming
    /// classes, under the built-in's URI: `Container`'s holders that no class
    /// describes (`ad4m://self`, a neighbourhood root, a plain-string id).
    /// Its relation is required, so a row is a node with at least one link
    /// on its predicate; required rather than structural, because the
    /// structural tier is skipped under a parent scope, where every node in
    /// scope would then be a row. `None` for a built-in that has no rows of
    /// its own.
    pub member: Option<Arc<ModelShape>>,
}

/// The built-in abstract class with this URI, or `None` for any other name.
pub fn builtin(uri: &str) -> Option<&'static Builtin> {
    static BUILT: OnceLock<HashMap<&'static str, Builtin>> = OnceLock::new();
    BUILT
        .get_or_init(|| {
            BUILTINS
                .iter()
                .map(|(uri, name, sdna, reads_itself)| {
                    let shape = read_back(name, sdna);
                    let member = reads_itself.then(|| {
                        let mut member = shape.clone();
                        for p in &mut member.properties {
                            p.is_required = true;
                        }
                        Arc::new(member)
                    });
                    (
                        *uri,
                        Builtin {
                            name,
                            shape: Arc::new(shape),
                            member,
                        },
                    )
                })
                .collect()
        })
        .get(uri)
}

/// The shape a perspective would hold for `sdna`: written by the SHACL
/// writer into a scratch store and read back by the shape loader, so a
/// built-in is read exactly as a registered class is. The JSON is compiled
/// in and tested, so a failure here is a build defect.
fn read_back(name: &str, sdna: &str) -> ModelShape {
    let store = SparqlStore::new(None).expect("an in-memory store for a built-in class");
    // `load_shape` reads every definition triple through a *counting* reifier
    // — a link whose signature does not hold never counts. These are the
    // executor's own bundled definitions with no agent to sign as, so they
    // carry a throwaway `did:key` signature: verified at insert, judged
    // `valid`, never trusted elsewhere. Natively an unanchored `did:key` with
    // no log counts; the web executor counts one only from its own signer, so
    // it asks [`is_bundled_signer`] too.
    let signer = scratch_signer();
    for link in parse_shacl_to_links(sdna, name)
        .unwrap_or_else(|e| panic!("built-in class {name}: invalid SHACL: {e}"))
    {
        store
            .add_link(&signer.sign(link))
            .unwrap_or_else(|e| panic!("built-in class {name}: {e}"));
    }
    load_shape_from_store(&store, name)
        .unwrap_or_else(|e| panic!("built-in class {name}: shape did not load: {e}"))
}

/// The one scratch signer of this process: generated on first use, its key
/// never leaves memory, and it signs only the scratch stores of [`read_back`].
fn scratch_signer() -> &'static ScratchSigner {
    static SIGNER: OnceLock<ScratchSigner> = OnceLock::new();
    SIGNER.get_or_init(ScratchSigner::new)
}

/// Whether `did` is the scratch signer of the built-in classes: an
/// executor-own signer, for the write call of [`read_back`] only. No other
/// store can hold a link it signed, since its key never leaves this process.
#[cfg_attr(not(target_arch = "wasm32"), allow(dead_code))]
pub(crate) fn is_bundled_signer(did: &str) -> bool {
    scratch_signer().did == did
}

/// A `did:key` signer for the scratch-store SHACL of the built-in
/// classes — the same wire shape `TestSigner` produces for tests, in
/// production code where `TestSigner` does not exist.
struct ScratchSigner {
    keypair: did_key::PatchedKeyPair,
    did: String,
    key_id: String,
}

impl ScratchSigner {
    fn new() -> Self {
        use did_key::{DIDCore, Ed25519KeyPair};
        let keypair = did_key::generate::<Ed25519KeyPair>(None);
        let document = keypair.get_did_document(crate::wallet::DID_DOCUMENT_CONFIG);
        ScratchSigner {
            did: document.id.clone(),
            key_id: document.verification_method[0].id.clone(),
            keypair,
        }
    }

    fn sign(&self, data: crate::types::Link) -> LinkExpression {
        use did_key::CoreSign;
        let timestamp = chrono::Utc::now();
        let signature = hex::encode(self.keypair.sign(
            &crate::agent::signatures::hash_data_and_timestamp(&data, &timestamp),
        ));
        LinkExpression {
            author: self.did.clone(),
            timestamp: timestamp.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            data,
            proof: ExpressionProof {
                key: self.key_id.clone(),
                signature,
                anchor: None,
            },
            status: Some(LinkStatus::Shared),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn text_content_is_an_abstract_class_with_text() {
        let text_content = builtin(TEXT_CONTENT_URI).expect("TextContent is built in");
        assert_eq!(text_content.name, "TextContent");
        assert_eq!(text_content.shape.target_class, TEXT_CONTENT_URI);
        let names: Vec<&str> = text_content
            .shape
            .properties
            .iter()
            .map(|p| p.name.as_str())
            .collect();
        assert_eq!(names, vec!["text"]);
        let sdna: serde_json::Value = serde_json::from_str(TEXT_CONTENT_SDNA).unwrap();
        assert_eq!(sdna["abstract"], true);
    }

    #[test]
    fn mentioning_is_an_abstract_class_with_mentions() {
        let mentioning = builtin(MENTIONING_URI).expect("Mentioning is built in");
        assert_eq!(mentioning.name, "Mentioning");
        assert_eq!(mentioning.shape.target_class, MENTIONING_URI);
        assert!(mentioning
            .shape
            .properties
            .iter()
            .all(|p| p.name == "mentions"));
        // `mentions` is a relation to the agents (DIDs) the record mentions.
        let relations = &mentioning.shape.include_relations;
        assert_eq!(relations.len(), 1);
        assert_eq!(relations[0].name, "mentions");
        assert_eq!(relations[0].predicate, "ad4m://mentions");
        assert_eq!(relations[0].direction, "forward");
        // No rows of its own: a node no class describes mentions no one.
        assert!(mentioning.member.is_none());
        let sdna: serde_json::Value = serde_json::from_str(MENTIONING_SDNA).unwrap();
        assert_eq!(sdna["abstract"], true);
    }

    #[test]
    fn container_is_an_abstract_class_with_children_over_has_child() {
        let container = builtin(CONTAINER_URI).expect("Container is built in");
        assert_eq!(container.name, "Container");
        assert_eq!(container.shape.target_class, CONTAINER_URI);
        let children = &container.shape.include_relations;
        assert_eq!(children.len(), 1);
        assert_eq!(children[0].name, "children");
        assert_eq!(children[0].predicate, "ad4m://has_child");
        assert_eq!(children[0].direction, "forward");
        // Its own rows: a node with a has_child link, whatever its class.
        let member = container
            .member
            .as_ref()
            .expect("Container reads its own rows");
        assert!(member.properties.iter().all(|p| p.is_required));
        assert!(builtin(TEXT_CONTENT_URI).unwrap().member.is_none());
    }

    #[test]
    fn only_the_scratch_signer_is_bundled() {
        let _ = builtin(TEXT_CONTENT_URI);
        assert!(is_bundled_signer(&scratch_signer().did));
        assert!(!is_bundled_signer(&ScratchSigner::new().did));
        assert!(!is_bundled_signer(""));
    }

    #[test]
    fn only_the_uri_names_a_builtin() {
        assert!(builtin("TextContent").is_none());
        assert!(builtin("app://TextContent").is_none());
        assert!(builtin("Container").is_none());
        assert!(builtin("Mentioning").is_none());
    }
}
