//! Perspective and link operation tools
//!
//! Tools for managing perspectives (knowledge graphs) and raw links. Each tool calls the RPC
//! method that does its job (`perspective.all`, `.create`, `.addLink`, `.queryLinks`,
//! `.registerShapes`) through the handler map, so the method's guard decides who may call it.

use super::instances::{normalize_legacy_literal, other_literal_spelling};
use super::{labelled, method_error, Ad4mMcpHandler};
use crate::perspectives::perspective_instance::RegisterResult;
use crate::types::{DecoratedLinkExpression, PerspectiveHandle};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::json;

// ============================================================================
// Parameter Types
// ============================================================================

/// Parameters for listing perspectives
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct ListPerspectivesParams {}

/// Parameters for creating a new perspective
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct AddPerspectiveParams {
    /// Name for the new perspective
    pub name: String,
}

/// Parameters for adding a link to a perspective
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct AddLinkParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Link source URI
    pub source: String,
    /// Link predicate URI
    pub predicate: String,
    /// Link target URI
    pub target: String,
}

/// Parameters for querying links in a perspective
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct QueryLinksParams {
    pub include_unverified: Option<bool>,
    /// Perspective UUID
    pub perspective_id: String,
    /// Optional source URI filter
    pub source: Option<String>,
    /// Optional predicate URI filter
    pub predicate: Option<String>,
    /// Optional target URI filter
    pub target: Option<String>,
}

/// Parameters for registering a model (subject class) in a perspective
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct AddModelParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Bare subject class name, matching the local name of the shape's
    /// `target_class` (e.g. `Task` for `target_class: "board://Task"`)
    pub class_name: String,
    /// SHACL shape definition as JSON string
    pub shacl_json: String,
}

/// Local (bare) name of a `target_class` URI: the segment after the last `/`
/// or `#`. `board://Task` → `Task`; a bare `Task` is returned unchanged.
fn local_class_name(target_class: &str) -> &str {
    target_class
        .rsplit(['/', '#'])
        .next()
        .unwrap_or(target_class)
}

/// Check that `class_name` is the local name of the shape's `target_class`.
///
/// The two are stored independently — `class_name` names the SDNA entry while
/// `target_class` defines the class URI — and a mismatch registers a class that
/// looks fine in `describe_perspective` but whose property setters are never
/// found, so every write fails with "read-only". Rejecting the mismatch up
/// front turns a silent broken registration into an actionable error.
fn validate_class_name(class_name: &str, shacl_json: &str) -> Result<serde_json::Value, String> {
    let shape: serde_json::Value = serde_json::from_str(shacl_json)
        .map_err(|e| format!("Error: shacl_json is not valid JSON: {}", e))?;

    let target_class = shape
        .get("target_class")
        .and_then(|v| v.as_str())
        .map(str::to_string)
        .ok_or_else(|| {
            "Error: shacl_json has no `target_class` field. Every SHACL shape must declare \
             the class URI it describes, e.g. \"target_class\": \"board://Task\"."
                .to_string()
        })?;

    let expected = local_class_name(&target_class);
    if class_name != expected {
        return Err(format!(
            "Error: class_name '{}' does not match the SHACL target_class '{}'. \
             Pass class_name: \"{}\" — the bare class name, without the namespace. \
             Registering a mismatched name yields a class whose properties are all \
             read-only, because its setters are stored under the other name.",
            class_name, target_class, expected
        ));
    }

    Ok(shape)
}

/// The link filters `query_links` should try, in order.
///
/// Always the filter exactly as the caller gave it, first; plus the filter with
/// every `literal:` field flipped to its other spelling, when that differs. See
/// the comment in `query_links` for why both are needed rather than just the
/// normalised one — and note the flip has to run in *both* directions, because
/// the direction that matters is the one an agent arrives at by navigating the
/// graph: newer links store the canonical spelling, while the node those links
/// point at may carry its own properties under the legacy one. Expanding only
/// legacy→canonical leaves that node looking like an empty container.
type LinkFilter = (Option<String>, Option<String>, Option<String>);
fn link_filter_variants(
    source: &Option<String>,
    predicate: &Option<String>,
    target: &Option<String>,
) -> Vec<LinkFilter> {
    let flip = |v: &Option<String>| {
        v.as_ref()
            .map(|s| other_literal_spelling(s).unwrap_or_else(|| s.clone()))
    };

    let as_given = (source.clone(), predicate.clone(), target.clone());
    let flipped = (flip(source), flip(predicate), flip(target));

    if flipped == as_given {
        vec![as_given]
    } else {
        vec![as_given, flipped]
    }
}

// ============================================================================
// Tool Implementations
// ============================================================================

impl Ad4mMcpHandler {
    /// List all perspectives available to the current user
    #[tool(
        description = "List all AD4M perspectives. A perspective is a subjective graph database — a personal collection of links (RDF-like triples: source → predicate → target) that can be queried, modified, and optionally shared as a 'neighbourhood' for real-time P2P collaboration. Each has a UUID and a human-readable name."
    )]
    pub async fn list_perspectives(&self, _params: Parameters<ListPerspectivesParams>) -> String {
        // `perspective.all` lists the caller's own perspectives (every one to the operator).
        let handles: Vec<PerspectiveHandle> =
            match self.call("perspective.all", json!({}), method_error).await {
                Ok(handles) => handles,
                Err(e) => return e,
            };
        let result: Vec<serde_json::Value> = handles
            .iter()
            .map(|handle| {
                json!({
                    "uuid": handle.uuid,
                    "name": handle.name,
                    "shared_url": handle.shared_url,
                    "has_neighbourhood": handle.neighbourhood.is_some(),
                })
            })
            .collect();
        serde_json::to_string_pretty(&result).unwrap_or_else(|e| format!("Error: {}", e))
    }

    /// Create a new perspective
    #[tool(
        description = "Create a new perspective (local knowledge graph). Returns the UUID. You can then add links, register models (subject classes), and create typed instances within it. To share it for collaboration, convert it to a neighbourhood."
    )]
    pub async fn add_perspective(&self, params: Parameters<AddPerspectiveParams>) -> String {
        let p = &params.0;

        // The caller's user owns the new perspective; the operator's and an app's have no owner.
        let created = self
            .call::<PerspectiveHandle>(
                "perspective.create",
                json!({ "name": p.name }),
                labelled("Error creating perspective"),
            )
            .await;
        match created {
            Ok(handle) => {
                let result = json!({
                    "success": true,
                    "uuid": handle.uuid,
                    "name": p.name,
                });
                serde_json::to_string_pretty(&result).unwrap_or_else(|e| format!("Error: {}", e))
            }
            Err(e) => e,
        }
    }

    /// Add a link to a perspective
    #[tool(
        description = "Add a link (RDF-like triple) to a perspective. Links are the fundamental data unit — all data (properties, type markers, collections) is stored as links. Example: source='did:key:abc' predicate='ad4m://name' target='literal:string:Alice' — note the single colon: the legacy 'literal://string:…' spelling is not a parseable IRI and breaks every query that inlines it. In shared neighbourhoods, links sync to all members."
    )]
    pub async fn add_link(&self, params: Parameters<AddLinkParams>) -> String {
        let p = &params.0;

        // The legacy `literal://…` spelling the old example advertised is not a parseable
        // IRI, so storing it verbatim poisons every SPARQL read of the link. Normalise to the
        // single-colon form (what the TypeScript SDK's `Literal` now requires too) and echo
        // the stored target back so the caller sees it.
        let link = json!({
            "source": normalize_legacy_literal(&p.source),
            "predicate": p.predicate,
            "target": normalize_legacy_literal(&p.target),
        });
        let params = json!({ "uuid": p.perspective_id, "link": link, "status": "shared" });
        let added = self
            .call::<DecoratedLinkExpression>(
                "perspective.addLink",
                params,
                labelled("Error adding link"),
            )
            .await;
        match added {
            Ok(decorated) => {
                let result = json!({
                    "success": true,
                    "link": {
                        "source": decorated.data.source,
                        "predicate": decorated.data.predicate,
                        "target": decorated.data.target,
                        "timestamp": decorated.timestamp,
                    }
                });
                serde_json::to_string_pretty(&result).unwrap_or_else(|e| format!("Error: {}", e))
            }
            Err(e) => e,
        }
    }

    /// Query links in a perspective
    #[tool(
        description = "Query links in a perspective. Links are RDF-like triples with source, predicate, and target. Filter by any combination — omit a filter to match all values for that field. Example: source='expr://abc' with no predicate/target returns all links from that address. Use predicate filter to find specific property values. A `literal://x:y` filter also matches the canonical `literal:x:y` spelling and vice versa, so a link written through add_link (which normalises) is found by the string it was written with. Each link has its author, and beside it whose key that is: identity (the root identity, did:scid), bot, and same_identity_as_you (true, false or \"unknown\"); absent when no identity is known; \"unknown\" stands alone for a key no log could be read for; with a log read before, identity and bot stay."
    )]
    pub async fn query_links(&self, params: Parameters<QueryLinksParams>) -> String {
        let p = &params.0;

        // `add_link` normalises `literal://x:y` to `literal:x:y` on the way in
        // (above), so a caller that writes the legacy spelling and then reads
        // back with the *same string it just wrote successfully* used to get an
        // empty array and no error — it looks like the write failed, and it did
        // not.
        //
        // The obvious fix — normalise the filter — is wrong: links that a peer
        // or an older client actually stored in the legacy form still exist
        // byte-for-byte in the store (nothing normalises on sync; see #1014),
        // and a normalised-only filter can no longer find them. That would
        // break the very query that diagnosed #1014.
        //
        // So match *either* spelling: the filter as given, plus the same filter
        // with its `literal:` fields flipped to the other spelling. Storage is
        // untouched and both populations remain reachable.
        //
        // The flip runs in both directions, and the canonical→legacy one is the
        // direction that matters most: an agent navigating the graph arrives at
        // the canonical spelling, because that is what the newer links store,
        // while the node they point at may carry its own `type`/`body` links
        // under the legacy spelling. Expanding only legacy→canonical makes such
        // a node present as an empty container — one `has_child` out, no
        // content — which is a wrong answer that looks like a complete one.
        //
        // Mixing spellings across fields in one call is not expanded
        // combinatorially — the two passes are all-as-given and all-flipped,
        // which covers a caller using one spelling.
        let filters = link_filter_variants(&p.source, &p.predicate, &p.target);

        let mut result: Vec<serde_json::Value> = Vec::new();
        let mut seen: std::collections::HashSet<(String, String, String, String)> =
            std::collections::HashSet::new();

        for (source, predicate, target) in filters {
            let params = json!({
                "uuid": p.perspective_id,
                "includeUnverified":p.include_unverified,
                "source": source,
                "predicate": predicate,
                "target": target,
            });
            let links: Vec<DecoratedLinkExpression> = match self
                .call(
                    "perspective.queryLinks",
                    params,
                    labelled("Error querying links"),
                )
                .await
            {
                Ok(links) => links,
                Err(e) => return e,
            };

            for l in &links {
                // Two filters can match the same link only if the store
                // holds both spellings; dedupe so the caller never sees
                // a row twice because of how it spelled the filter.
                let key = (
                    l.data.source.clone(),
                    l.data.predicate.clone().unwrap_or_default(),
                    l.data.target.clone(),
                    l.timestamp.clone(),
                );
                if !seen.insert(key) {
                    continue;
                }
                result.push(json!({
                    "source": l.data.source,
                    "predicate": l.data.predicate,
                    "target": l.data.target,
                    "timestamp": l.timestamp,
                    "author": l.author,
                    "proof": {"valid": l.proof.valid},
                    "verdict": l.verdict,
                }));
            }
        }

        self.with_link_authors(&mut result).await;
        serde_json::to_string_pretty(&result).unwrap_or_else(|e| format!("Error: {}", e))
    }

    /// Add a model (subject class definition) to a perspective
    #[tool(
        description = "Register a model (subject class) using a SHACL JSON definition. This defines the schema — properties, collections, types — for typed objects in the perspective. Once registered, the class appears in describe_perspective and can be used with the generic instance_* tools by class_name (instance_create, instance_query, …). If the executor runs with dynamicClassTools enabled, per-class tools ({class}_create, {class}_set_{property}, …) are additionally generated and the tool list updates after registration."
    )]
    pub async fn add_model(&self, params: Parameters<AddModelParams>) -> String {
        let p = &params.0;

        // The method's guard answers before the caller's own arguments are read: a
        // perspective the caller may not write is refused, not validated against.
        // Admission checks the params against the method's contract too, so it gets
        // the call's form with no shape yet.
        if let Err(e) = self
            .admit_method(
                "perspective.registerShapes",
                &json!({ "uuid": p.perspective_id, "shapes": [] }),
            )
            .await
        {
            return method_error(e);
        }

        let shape = match validate_class_name(&p.class_name, &p.shacl_json) {
            Ok(shape) => shape,
            Err(message) => return message,
        };
        let params = json!({
            "uuid": p.perspective_id,
            "shapes": [shape],
        });
        let registered = self
            .call::<RegisterResult>(
                "perspective.registerShapes",
                params,
                labelled("Error registering model"),
            )
            .await;
        match registered {
            Ok(registered) => {
                let result = json!({
                    "success": true,
                    "perspective_id": p.perspective_id,
                    "class_name": p.class_name,
                    "changed": !registered.written.is_empty(),
                });
                serde_json::to_string_pretty(&result).unwrap_or_else(|e| format!("Error: {}", e))
            }
            Err(e) => e,
        }
    }
}

/// What the method matrix through MCP does not pin: a capability scoped to another
/// perspective, and the operator's list (#851). The rows of every caller on every perspective
/// are in `api::tests::method_matrix_mcp_tests`.
#[cfg(test)]
mod guard_tests {
    use super::*;
    use crate::agent::capabilities::{perspective_query_capability, perspective_update_capability};
    use crate::mcp::tools::test_support::{
        app, handler_as, links_of, operator, perspective, setup, status, user,
    };

    // Writes checked PERSPECTIVE_CREATE on every perspective; the method checks the update
    // capability on the one it names.
    #[tokio::test]
    async fn add_link_needs_the_update_capability_on_that_perspective() {
        setup();
        let uuid = perspective(None).await;
        let other = perspective(None).await;
        let handler = handler_as(app(vec![perspective_update_capability(
            vec![other.clone()],
        )]));
        let refused = handler
            .add_link(Parameters(AddLinkParams {
                perspective_id: uuid.clone(),
                source: "test://s".into(),
                predicate: "test://p".into(),
                target: "test://t".into(),
            }))
            .await;
        assert_eq!(status(&refused), Some(403), "{refused}");

        let added = handler
            .add_link(Parameters(AddLinkParams {
                perspective_id: other.clone(),
                source: "test://s".into(),
                predicate: "test://p".into(),
                target: "literal://string:legacy".into(),
            }))
            .await;
        let added: serde_json::Value = serde_json::from_str(&added).expect(&added);
        assert_eq!(added["success"], true, "{added}");
        assert_eq!(added["link"]["target"], "literal:string:legacy");
        for uuid in [uuid, other] {
            crate::perspectives::remove_perspective(&uuid).await;
        }
    }

    /// `add_model` registers through `perspective.registerShapes`: the guard answers before
    /// the shape is read (a caller who may not write the perspective gets 403, not a
    /// validation error), then the class is written once and a second call changes nothing.
    #[tokio::test]
    async fn add_model_is_admitted_before_its_shape_is_read() {
        setup();
        let uuid = perspective(None).await;
        let other = perspective(None).await;
        let handler = handler_as(app(vec![perspective_update_capability(
            vec![other.clone()],
        )]));
        let add = |perspective_id: &str, shacl_json: &str| AddModelParams {
            perspective_id: perspective_id.to_string(),
            class_name: "Note".into(),
            shacl_json: shacl_json.to_string(),
        };

        let refused = handler.add_model(Parameters(add(&uuid, "{"))).await;
        assert_eq!(status(&refused), Some(403), "{refused}");

        let shape = r#"{"target_class": "test://Note", "properties": [
            {"path": "test://title", "name": "title", "datatype": "xsd:string", "max_count": 1}
        ]}"#;
        for changed in [true, false] {
            let added = handler.add_model(Parameters(add(&other, shape))).await;
            let added: serde_json::Value = serde_json::from_str(&added).expect(&added);
            assert_eq!(added["success"], true, "{added}");
            assert_eq!(added["changed"], changed, "{added}");
        }
        for uuid in [uuid, other] {
            crate::perspectives::remove_perspective(&uuid).await;
        }
    }

    /// Re-registering through `add_model` keeps the links a class does not own:
    /// an annotation on the shape node and one on a property node survive a
    /// second `add_model` that changes the shape.
    #[tokio::test]
    async fn add_model_again_keeps_foreign_annotations() {
        setup();
        let uuid = perspective(None).await;
        let handler = handler_as(operator());
        let note = |properties: &str| {
            format!(r#"{{"target_class":"ns://Note","properties":[{properties}]}}"#)
        };
        let title = r#"{"path":"ns://title","name":"title","datatype":"xsd:string","max_count":1}"#;
        let body = r#"{"path":"ns://body","name":"body","datatype":"xsd:string"}"#;
        let add = |shacl_json: String| AddModelParams {
            perspective_id: uuid.clone(),
            class_name: "Note".into(),
            shacl_json,
        };

        let first = handler.add_model(Parameters(add(note(title)))).await;
        let first: serde_json::Value = serde_json::from_str(&first).expect(&first);
        assert_eq!(first["success"], true, "{first}");

        // Another app's annotations, on the shape node and on the property
        // node: `we://display` is no predicate of the class's.
        for source in ["ns://NoteShape", "ns://Note.title"] {
            let added = handler
                .add_link(Parameters(AddLinkParams {
                    perspective_id: uuid.clone(),
                    source: source.into(),
                    predicate: "we://display".into(),
                    target: "we://card".into(),
                }))
                .await;
            let added: serde_json::Value = serde_json::from_str(&added).expect(&added);
            assert_eq!(added["success"], true, "{added}");
        }

        let second = handler
            .add_model(Parameters(add(note(&format!("{title},{body}")))))
            .await;
        let second: serde_json::Value = serde_json::from_str(&second).expect(&second);
        assert_eq!(second["success"], true, "{second}");
        assert_eq!(second["changed"], true, "{second}");

        let links = links_of(&uuid).await;
        for source in ["ns://NoteShape", "ns://Note.title"] {
            assert!(
                links.contains(&(
                    source.to_string(),
                    "we://display".to_string(),
                    "we://card".to_string()
                )),
                "the annotation on {source} stays: {links:?}"
            );
        }
        for (source, predicate, target) in [
            (
                "ns://NoteShape",
                "http://www.w3.org/ns/shacl#property",
                "ns://Note.body",
            ),
            (
                "ns://Note.body",
                "http://www.w3.org/ns/shacl#path",
                "ns://body",
            ),
        ] {
            assert!(
                links.contains(&(
                    source.to_string(),
                    predicate.to_string(),
                    target.to_string()
                )),
                "the added property landed ({source} {predicate} {target}): {links:?}"
            );
        }

        crate::perspectives::remove_perspective(&uuid).await;
    }

    // The operator saw only the unowned and the main agent's perspectives, as an app does.
    #[tokio::test]
    async fn the_operator_lists_every_perspective() {
        setup();
        let users = perspective(Some(vec!["did:key:mcp-lister".into()])).await;
        let listed = handler_as(operator())
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        assert!(listed.contains(&users), "{listed}");

        let app_listed = handler_as(app(vec![perspective_query_capability(vec!["*".into()])]))
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        assert!(!app_listed.contains(&users), "{app_listed}");
        let refused = handler_as(app(vec![]))
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        assert_eq!(status(&refused), Some(403), "{refused}");
        crate::perspectives::remove_perspective(&users).await;
    }

    /// READ on one perspective's uuid admits the call (`perspective.all` is
    /// `Guard::CapAnyPointer`), and the answer narrows to the pointers the caller may read;
    /// `*` keeps the answer it had. The matrix pins the admission; this pins the narrowing.
    /// (No substring checks: a refusal's error text echoes the caller's pointers.)
    #[tokio::test]
    async fn a_caller_scoped_to_one_perspective_lists_only_it() {
        setup();
        let a = perspective(None).await;
        let b = perspective(None).await;
        let uuids = |answer: &str| -> Vec<String> {
            let listed: Vec<serde_json::Value> =
                serde_json::from_str(answer).unwrap_or_else(|_| panic!("a list: {answer}"));
            listed
                .iter()
                .map(|p| p["uuid"].as_str().unwrap().to_string())
                .collect()
        };
        let caller = |caps| handler_as(app(caps));

        // READ on [a]: admitted, and only A is in the answer.
        let scoped = caller(vec![perspective_query_capability(vec![a.clone()])])
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        let scoped = uuids(&scoped);
        assert!(scoped.contains(&a), "A is listed: {scoped:?}");
        assert!(!scoped.contains(&b), "B is not: {scoped:?}");

        // READ on `*`: both, as before.
        let all = caller(vec![perspective_query_capability(vec!["*".into()])])
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        let all = uuids(&all);
        assert!(all.contains(&a), "{all:?}");
        assert!(all.contains(&b), "{all:?}");

        // No perspective READ: refused, as before.
        let refused = caller(vec![])
            .list_perspectives(Parameters(ListPerspectivesParams {}))
            .await;
        assert_eq!(status(&refused), Some(403), "{refused}");

        // The same narrowing for a user, within the ownership filter: theirs is not theirs
        // to see whatever the capability says, and a `*` user sees only its own.
        let did = "did:key:mcp-scoped-lister";
        let mine = perspective(Some(vec![did.into()])).await;
        let theirs = perspective(Some(vec!["did:key:mcp-scoped-other".into()])).await;
        let users = handler_as(user(
            did,
            vec![perspective_query_capability(vec![mine.clone()])],
        ))
        .list_perspectives(Parameters(ListPerspectivesParams {}))
        .await;
        let users = uuids(&users);
        assert!(users.contains(&mine), "{users:?}");
        assert!(!users.contains(&theirs), "{users:?}");
        let wide = handler_as(user(
            did,
            vec![perspective_query_capability(vec!["*".into()])],
        ))
        .list_perspectives(Parameters(ListPerspectivesParams {}))
        .await;
        let wide = uuids(&wide);
        assert!(wide.contains(&mine), "{wide:?}");
        assert!(
            !wide.contains(&theirs),
            "another user's stays out, `*` or not: {wide:?}"
        );

        for uuid in [a, b, mine, theirs] {
            crate::perspectives::remove_perspective(&uuid).await;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{link_filter_variants, local_class_name, validate_class_name};

    fn shape(target_class: &str) -> String {
        format!(r#"{{"target_class":"{}","properties":[]}}"#, target_class)
    }

    #[test]
    fn local_name_strips_namespace() {
        assert_eq!(local_class_name("board://Task"), "Task");
        assert_eq!(local_class_name("http://example.org/ns#Task"), "Task");
        assert_eq!(local_class_name("Task"), "Task");
    }

    #[test]
    fn bare_name_matching_target_class_is_accepted() {
        assert!(validate_class_name("Task", &shape("board://Task")).is_ok());
    }

    #[test]
    fn uri_form_class_name_is_rejected() {
        // The zombie-schema case: registration used to succeed and produce a
        // class whose every property was read-only.
        let err = validate_class_name("board://Task", &shape("board://Task")).unwrap_err();
        assert!(err.contains("board://Task"), "{}", err);
        assert!(err.contains("\"Task\""), "{}", err);
    }

    #[test]
    fn unrelated_class_name_is_rejected() {
        let err = validate_class_name("SomethingElse", &shape("board://Comment")).unwrap_err();
        assert!(err.contains("SomethingElse"), "{}", err);
        assert!(err.contains("board://Comment"), "{}", err);
    }

    #[test]
    fn missing_target_class_is_rejected() {
        let err = validate_class_name("Task", r#"{"properties":[]}"#).unwrap_err();
        assert!(err.contains("target_class"), "{}", err);
    }

    #[test]
    fn invalid_json_is_rejected() {
        let err = validate_class_name("Task", "not json").unwrap_err();
        assert!(err.contains("not valid JSON"), "{}", err);
    }

    fn some(v: &str) -> Option<String> {
        Some(v.to_string())
    }

    /// `add_link` normalises `literal://` on the way in, so a caller reading
    /// back with the string it just wrote must still find the row — while a
    /// link a peer genuinely stored in the legacy form stays findable too.
    /// Both populations exist at once, so both filters have to run.
    #[test]
    fn legacy_filter_also_tries_the_normalised_spelling() {
        let variants = link_filter_variants(&some("literal://string:lalpoisontest"), &None, &None);
        assert_eq!(
            variants,
            vec![
                (some("literal://string:lalpoisontest"), None, None),
                (some("literal:string:lalpoisontest"), None, None),
            ],
            "as-given must come first, so a genuinely legacy row is still reachable"
        );
    }

    /// The direction that matters most: an agent navigating the graph arrives at
    /// the canonical spelling, because that is what the newer links store, while
    /// the node those links point at may hold its own `type`/`body` under the
    /// legacy one. Expanding only legacy→canonical makes that node present as an
    /// empty container — one `has_child` out and no content.
    #[test]
    fn canonical_filter_also_tries_the_legacy_spelling() {
        let variants = link_filter_variants(
            &some("literal:string:h4o520"),
            &some("ad4m://has_child"),
            &None,
        );
        assert_eq!(
            variants,
            vec![
                (
                    some("literal:string:h4o520"),
                    some("ad4m://has_child"),
                    None
                ),
                (
                    some("literal://string:h4o520"),
                    some("ad4m://has_child"),
                    None
                ),
            ],
            "non-literal fields must pass through the flip untouched"
        );
    }

    /// A value with no counterpart spelling costs no second query.
    #[test]
    fn filters_without_a_counterpart_run_once() {
        for v in [
            "ad4m://obj/nefoboz",
            "did:key:z6Mk",
            // Neither `literal://` nor `literal:x` is the two-part
            // `literal:<kind>:<value>` shape, in either direction.
            "literal://",
            "literal:x",
        ] {
            assert_eq!(
                link_filter_variants(&some(v), &None, &None).len(),
                1,
                "{v} should not expand"
            );
        }
    }

    /// No filter at all is still exactly one query, not two identical ones.
    #[test]
    fn empty_filter_runs_once() {
        assert_eq!(link_filter_variants(&None, &None, &None).len(), 1);
    }
}
