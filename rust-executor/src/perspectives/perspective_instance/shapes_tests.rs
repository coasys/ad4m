//! `register_shapes` and `shapes` on a perspective: what a registration
//! writes, what it leaves alone, and what the registry answers.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::perspective_instance::SubjectClassOption;
use crate::perspectives::sparql_store::type_index;
use crate::types::{LinkExpression, PerspectiveDiff};
use std::collections::BTreeSet;

/// The datatypes of a title as the store holds them: [`NOTE`] writes them in
/// the short form, and the shape writer expands the prefix.
const XSD_STRING: &str = "http://www.w3.org/2001/XMLSchema#string";
const XSD_INTEGER: &str = "http://www.w3.org/2001/XMLSchema#integer";

/// A note with a title and a body.
const NOTE: &str = r#"{
  "target_class":"ns://Note",
  "interpretation_hint":"A short note",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://kind","target":"ns://note"}],
  "destructor_actions":[{"action":"removeLink","source":"this","predicate":"ns://kind","target":"*"}],
  "properties":[
    {"path":"ns://kind","name":"kind","has_value":"ns://note","min_count":1,"max_count":1},
    {"path":"ns://title","name":"title","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://title","target":"value"}]},
    {"path":"ns://body","name":"body","datatype":"xsd:string","max_count":1,"resolve_language":"literal",
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://body","target":"value"}]}
  ]
}"#;

fn note() -> SHACLShape {
    serde_json::from_str(NOTE).unwrap()
}

/// [`NOTE`] with `title` an integer.
fn note_with_integer_title() -> SHACLShape {
    let mut shape = note();
    let title = shape
        .properties
        .iter_mut()
        .find(|p| p.name.as_deref() == Some("title"))
        .unwrap();
    title.datatype = Some("xsd:integer".into());
    shape
}

/// The shape `register_shapes` would store for `shape`, as `shapes` reads it.
fn stored_form(shape: &SHACLShape) -> SHACLShape {
    let links = shape_links(shape.clone(), &class_name_of(&shape.target_class)).unwrap();
    shape_from_links(&shape.target_class, &links).unwrap()
}

/// Every link in the store as (source, predicate, target, author, timestamp).
fn all_links(
    perspective: &PerspectiveInstance,
) -> BTreeSet<(String, String, String, String, String)> {
    perspective
        .sparql_store
        .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
        .unwrap()
        .into_iter()
        .map(|l| {
            (
                l.data.source,
                l.data.predicate.unwrap_or_default(),
                l.data.target,
                l.author,
                l.timestamp,
            )
        })
        .collect()
}

fn count(perspective: &PerspectiveInstance, source: &str, predicate: &str, target: &str) -> usize {
    perspective
        .sparql_store
        .query_links(
            &crate::perspectives::sparql_store::EvalStop::none(),
            Some(source),
            Some(predicate),
            Some(target),
            None,
            None,
            None,
        )
        .unwrap()
        .len()
}

/// The URI of the property node `name` of a class in `ns://`.
fn property_node(name: &str) -> String {
    format!("ns://Note.{name}")
}

/// A copy of `link` signed by another agent, as a peer's registration
/// arrives through sync.
fn peer_copy(link: &Link) -> LinkExpression {
    let signer = TestSigner::generate();
    let mut copy = LinkExpression::from(signer.sign_at(link.clone(), chrono::Utc::now()));
    copy.status = Some(LinkStatus::Shared);
    copy
}

#[tokio::test]
async fn register_twice_writes_no_link() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let first = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(first.written, vec!["ns://Note".to_string()]);
    assert!(first.unchanged.is_empty());
    let before = all_links(&perspective);

    probe::reset();
    let second = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(second.unchanged, vec!["ns://Note".to_string()]);
    assert!(second.written.is_empty());
    assert_eq!(second.generation, first.generation);
    assert_eq!(probe::count(), 0, "zero own-link reads on the repeat");
    assert_eq!(all_links(&perspective), before, "links and timestamps stay");
}

#[tokio::test]
async fn refresh_keeps_foreign_annotations() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let title = property_node("title");
    // Another app's annotations, a type among them: only the types the
    // writer gives are the class's own.
    let annotations = [
        ("app://label", "literal:string:mine"),
        (
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "app://Tagged",
        ),
    ];
    for source in ["ns://Note", "ns://NoteShape", title.as_str()] {
        for (predicate, target) in annotations {
            perspective
                .add_link(
                    Link {
                        source: source.into(),
                        predicate: Some(predicate.into()),
                        target: target.into(),
                    },
                    LinkStatus::Shared,
                    None,
                    &ctx,
                )
                .await
                .unwrap();
        }
    }

    let result = perspective
        .register_shapes(vec![note_with_integer_title()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    for source in ["ns://Note", "ns://NoteShape", title.as_str()] {
        for (predicate, target) in annotations {
            assert_eq!(
                count(&perspective, source, predicate, target),
                1,
                "the annotation {predicate} {target} on {source} stays"
            );
        }
    }
    assert_eq!(
        count(
            &perspective,
            &title,
            "http://www.w3.org/ns/shacl#datatype",
            XSD_STRING
        ),
        0
    );
    assert_eq!(
        count(
            &perspective,
            &title,
            "http://www.w3.org/ns/shacl#datatype",
            XSD_INTEGER
        ),
        1
    );
    let stored = perspective.shapes(None).unwrap();
    assert_eq!(stored[0].shape, stored_form(&note_with_integer_title()));
}

/// A type link other apps put on a class's nodes is an annotation too:
/// only the types the writer gives are the class's own.
#[tokio::test]
async fn refresh_keeps_foreign_type_links() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let title = property_node("title");
    for source in ["ns://Note", "ns://NoteShape", title.as_str()] {
        perspective
            .add_link(
                Link {
                    source: source.into(),
                    predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
                    target: "app://Tagged".into(),
                },
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
    }

    let result = perspective
        .register_shapes(vec![note_with_integer_title()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    for source in ["ns://Note", "ns://NoteShape", title.as_str()] {
        assert_eq!(
            count(
                &perspective,
                source,
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "app://Tagged"
            ),
            1,
            "the type link on {source} stays"
        );
    }
}

/// A property the new shape drops is stale own links: they go, while an
/// annotation another app put on the same property node stays.
#[tokio::test]
async fn refresh_drops_a_removed_property_but_keeps_its_annotations() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let body = property_node("body");
    perspective
        .add_link(
            Link {
                source: body.clone(),
                predicate: Some("we://display".into()),
                target: "we://card".into(),
            },
            LinkStatus::Shared,
            None,
            &ctx,
        )
        .await
        .unwrap();

    let mut slim = note();
    slim.properties
        .retain(|p| p.name.as_deref() != Some("body"));
    let result = perspective
        .register_shapes(vec![slim.clone()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "http://www.w3.org/ns/shacl#property",
            &body
        ),
        0,
        "the shape no longer lists the property"
    );
    let remaining: Vec<(String, String)> = perspective
        .sparql_store
        .get_links_by_source(&crate::perspectives::sparql_store::EvalStop::none(), &body)
        .unwrap()
        .into_iter()
        .map(|l| (l.data.predicate.unwrap_or_default(), l.data.target))
        .collect();
    assert_eq!(
        remaining,
        vec![("we://display".to_string(), "we://card".to_string())],
        "the dropped node's own links are gone; only the annotation stays"
    );
    let stored = perspective.shapes(None).unwrap();
    assert_eq!(stored[0].shape, stored_form(&slim));
}

#[tokio::test]
async fn shapes_equals_the_stored_shape() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let generation = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap()
        .generation;

    let summaries = perspective.shapes(None).unwrap();

    assert_eq!(summaries.len(), 1);
    let summary = &summaries[0];
    assert_eq!(summary.name, "Note");
    assert_eq!(summary.shape, stored_form(&note()));
    assert_eq!(summary.hash, shape_hash(&summary.shape));
    assert_eq!(summary.hash.len(), 64);
    assert_eq!(summary.shape.target_class, "ns://Note");
    assert_eq!(
        summary.shape.interpretation_hint.as_deref(),
        Some("A short note")
    );
    assert_eq!(
        summary.shape.constructor_actions,
        note().constructor_actions
    );
    assert_eq!(summary.shape.destructor_actions, note().destructor_actions);
    let names: Vec<_> = summary
        .shape
        .properties
        .iter()
        .map(|p| p.name.clone().unwrap())
        .collect();
    assert_eq!(names, ["body", "kind", "title"]);

    // What `shapes` answers registers as itself.
    let again = perspective
        .register_shapes(vec![summary.shape.clone()], &ctx)
        .await
        .unwrap();
    assert_eq!(again.unchanged, vec!["ns://Note".to_string()]);
    assert_eq!(again.generation, generation);
    assert!(perspective
        .shapes(Some(vec!["Other".into()]))
        .unwrap()
        .is_empty());
}

#[tokio::test]
async fn register_answers_after_the_cache_holds_the_shape() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    {
        let cache = perspective.abstract_cache.read().unwrap();
        let registry = cache.registry.as_ref().expect("the registry is warm");
        assert!(registry.iter().any(|s| s.name == "Note"));
    }
    assert!(perspective
        .shape_cache
        .read()
        .unwrap()
        .contains_key("ns://Note"));
    assert_eq!(result.generation, perspective.shapes_generation());
}

#[tokio::test]
async fn old_index_links_are_ignored() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let old = [
        (
            "ad4m://self",
            "ad4m://has_subject_class",
            "literal:string:Legacy",
        ),
        (
            "literal:string:Legacy",
            "ad4m://sdna",
            "literal:string:subject_class(%22Legacy%22)",
        ),
        ("ad4m://self", "ad4m://has_shacl", "literal:string:Legacy"),
        (
            "literal:string:Legacy",
            "ad4m://shacl_shape_uri",
            "ns://LegacyShape",
        ),
    ];
    for (source, predicate, target) in old {
        perspective
            .add_link(
                Link {
                    source: source.into(),
                    predicate: Some(predicate.into()),
                    target: target.into(),
                },
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
    }

    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(perspective.class_names().unwrap(), vec!["Note".to_string()]);
    assert!(perspective
        .shapes(Some(vec!["Legacy".into()]))
        .unwrap()
        .is_empty());
    for (source, predicate, target) in old {
        assert_eq!(count(&perspective, source, predicate, target), 1);
    }
}

#[tokio::test]
async fn registration_writes_exactly_two_index_links() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let self_links = perspective
        .sparql_store
        .get_links_by_source(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "ad4m://self",
        )
        .unwrap()
        .len();

    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    let index: BTreeSet<(String, String)> = perspective
        .sparql_store
        .get_links_by_source(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "ns://Note",
        )
        .unwrap()
        .into_iter()
        .map(|l| (l.data.predicate.unwrap_or_default(), l.data.target))
        .collect();
    assert_eq!(
        index,
        BTreeSet::from([
            (
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string(),
                SUBJECT_CLASS.to_string()
            ),
            (SHAPE_PREDICATE.to_string(), "ns://NoteShape".to_string()),
        ])
    );
    assert_eq!(
        perspective
            .sparql_store
            .get_links_by_source(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "ad4m://self"
            )
            .unwrap()
            .len(),
        self_links,
        "nothing indexed on ad4m://self"
    );
}

#[tokio::test]
async fn concurrent_duplicate_triple_counts_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let title = property_node("title");
    let copies = [
        Link {
            source: "ns://Note".into(),
            predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
            target: SUBJECT_CLASS.into(),
        },
        Link {
            source: title.clone(),
            predicate: Some("http://www.w3.org/ns/shacl#datatype".into()),
            target: XSD_STRING.into(),
        },
    ];
    for link in &copies {
        perspective.sparql_store.add_link(&peer_copy(link)).unwrap();
    }

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.unchanged, vec!["ns://Note".to_string()]);
    for link in &copies {
        assert_eq!(
            count(
                &perspective,
                &link.source,
                link.predicate.as_deref().unwrap(),
                &link.target
            ),
            2,
            "both copies of {link:?} stay"
        );
    }

    // A change removes every copy of a stale triple.
    perspective
        .register_shapes(vec![note_with_integer_title()], &ctx)
        .await
        .unwrap();
    assert_eq!(
        count(
            &perspective,
            &title,
            "http://www.w3.org/ns/shacl#datatype",
            XSD_STRING
        ),
        0
    );
    assert_eq!(
        count(
            &perspective,
            "ns://Note",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            SUBJECT_CLASS
        ),
        2
    );
}

#[tokio::test]
async fn shape_moved_to_a_new_uri_moves_its_mapping() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let mut moved = note();
    moved.node_shape_uri = Some("ns://v2/NoteShape".into());

    let result = perspective
        .register_shapes(vec![moved.clone()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    let shapes: Vec<String> = perspective
        .sparql_store
        .query_links(
            &crate::perspectives::sparql_store::EvalStop::none(),
            Some("ns://Note"),
            Some(SHAPE_PREDICATE),
            None,
            None,
            None,
            None,
        )
        .unwrap()
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    assert_eq!(shapes, ["ns://v2/NoteShape"]);
    assert!(
        perspective
            .sparql_store
            .get_links_by_source(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "ns://NoteShape"
            )
            .unwrap()
            .is_empty(),
        "the old shape node's own links go"
    );
    let stored = perspective.shapes(None).unwrap();
    assert_eq!(
        stored[0].shape.node_shape_uri.as_deref(),
        Some("ns://v2/NoteShape")
    );
    assert_eq!(stored[0].shape, stored_form(&moved));
}

#[tokio::test]
async fn a_shape_uri_another_class_holds_is_refused() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let memo = |ns: &str| -> SHACLShape {
        serde_json::from_value(serde_json::json!({
            "target_class": format!("{ns}Memo"),
            "properties": [{"path": format!("{ns}text"), "name": "text"}]
        }))
        .unwrap()
    };
    perspective
        .register_shapes(vec![memo("other://")], &ctx)
        .await
        .unwrap();
    let mut thief = memo("ns://");
    thief.node_shape_uri = Some("other://MemoShape".into());
    let before = all_links(&perspective);

    let err = perspective
        .register_shapes(vec![thief], &ctx)
        .await
        .unwrap_err();

    assert!(
        err.to_string()
            .contains("already belongs to class 'other://Memo'"),
        "{err}"
    );
    assert_eq!(all_links(&perspective), before);
}

/// A second `ad4m://shape` link left on the class (as a moved shape's
/// sync can leave) still reads the old shape: `current_shape_uri` takes
/// the least URI, so the parsed shape and its hash stay equal while the
/// stored triples differ. The next registration must compare triples —
/// here it rewrites the class and removes the stale link.
#[tokio::test]
async fn a_stale_shape_link_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    // `ns://ZzzShape` sorts after `ns://NoteShape`, so the stored shape
    // still parses as Note's.
    perspective
        .add_link(
            Link {
                source: "ns://Note".into(),
                predicate: Some(SHAPE_PREDICATE.into()),
                target: "ns://ZzzShape".into(),
            },
            LinkStatus::Shared,
            None,
            &ctx,
        )
        .await
        .unwrap();
    assert_eq!(
        perspective.shapes(None).unwrap()[0].shape,
        stored_form(&note()),
        "the parsed shape is unchanged while the stored triples differ"
    );

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert!(result.unchanged.is_empty());
    assert_eq!(
        count(&perspective, "ns://Note", SHAPE_PREDICATE, "ns://NoteShape"),
        1
    );
    assert_eq!(
        count(&perspective, "ns://Note", SHAPE_PREDICATE, "ns://ZzzShape"),
        0
    );
}

/// A shape link a peer's diff adds lands through the inbound SHACL
/// invalidation: the warm cache is dropped and the next registration
/// reads the store and rewrites, never answering the stale state as
/// unchanged.
#[tokio::test]
async fn a_synced_shape_link_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff {
            additions: vec![peer_copy(&Link {
                source: "ns://Note".into(),
                predicate: Some(SHAPE_PREDICATE.into()),
                target: "ns://ZzzShape".into(),
            })],
            removals: vec![],
        })
        .await
        .unwrap();

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert_eq!(
        count(&perspective, "ns://Note", SHAPE_PREDICATE, "ns://ZzzShape"),
        0
    );
}

/// The stored expression of `source -[predicate]-> _` (exactly one must
/// be stored), as a write or a diff's removal needs it: author and
/// timestamp included.
fn stored_link(
    perspective: &PerspectiveInstance,
    source: &str,
    predicate: &str,
) -> crate::types::DecoratedLinkExpression {
    let stored = perspective
        .sparql_store
        .query_links(
            &crate::perspectives::sparql_store::EvalStop::none(),
            Some(source),
            Some(predicate),
            None,
            None,
            None,
            None,
        )
        .unwrap();
    assert_eq!(stored.len(), 1, "one {predicate} link on {source}");
    stored[0].clone()
}

/// A class's `ad4m://constructor` is one of its own links (on the shape
/// node, `is_own_link`). Removed locally, the cached own-link sets must
/// be dropped: the next registration rewrites it rather than answering
/// `unchanged` from the stale cache.
#[tokio::test]
async fn a_removed_shape_own_link_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    // The registration leaves the own-link cache warm; prove it answers.
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    let constructor = stored_link(&perspective, "ns://NoteShape", "ad4m://constructor");
    perspective
        .remove_link(constructor.clone().into(), None)
        .await
        .unwrap();
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "ad4m://constructor",
            &constructor.data.target
        ),
        0
    );

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert!(result.unchanged.is_empty());
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "ad4m://constructor",
            &constructor.data.target
        ),
        1,
        "the constructor link is back"
    );
}

/// `update_link` writes through `persist_link_diff`, which drops the
/// own-link cache: an edited constructor link is rewritten by the next
/// registration.
#[tokio::test]
async fn an_updated_shape_own_link_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    let constructor = stored_link(&perspective, "ns://NoteShape", "ad4m://constructor");
    perspective
        .update_link(
            constructor.clone().into(),
            crate::types::Link {
                source: "ns://NoteShape".into(),
                predicate: Some("ad4m://constructor".into()),
                target: "literal://string:edited".into(),
            },
            None,
            &ctx,
        )
        .await
        .unwrap();

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert!(result.unchanged.is_empty());
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "ad4m://constructor",
            &constructor.data.target
        ),
        1,
        "the registered constructor link is back"
    );
}

/// `import_perspective` writes links straight to the store of a perspective
/// that already exists. An imported extra own link must drop the cached
/// own-link sets: the next registration removes it rather than answering
/// `unchanged`.
#[tokio::test]
async fn an_imported_extra_own_link_is_removed_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    let handle = perspective.persisted.snapshot();
    crate::perspectives::register_perspective(handle.uuid.clone(), perspective.clone());
    let extra = "literal://string:extra";
    let imported = crate::perspectives::SerializedPerspective {
        private_links: Default::default(),
        handle,
        links: vec![peer_copy(&Link {
            source: "ns://NoteShape".into(),
            predicate: Some("ad4m://constructor".into()),
            target: extra.into(),
        })],
    };
    crate::perspectives::import_perspective(imported)
        .await
        .unwrap();
    assert_eq!(
        count(&perspective, "ns://NoteShape", "ad4m://constructor", extra),
        1,
        "the import stored the extra link"
    );

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    crate::perspectives::unregister_perspective(&perspective.uuid);

    assert!(result.unchanged.is_empty());
    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert_eq!(
        count(&perspective, "ns://NoteShape", "ad4m://constructor", extra),
        0,
        "the extra own link is gone"
    );
}

/// The contract sits at the store write: a caller cancelled after
/// `persist_link_diff` (no publish, no `add_link` epilogue) leaves the link
/// stored, and the cache must already be dropped.
#[tokio::test]
async fn a_persisted_own_link_drops_the_cache_before_the_write_returns() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    let extra = "literal://string:extra";
    perspective
        .persist_link_diff(
            &PerspectiveDiff::from_additions(vec![peer_copy(&Link {
                source: "ns://NoteShape".into(),
                predicate: Some("ad4m://constructor".into()),
                target: extra.into(),
            })]),
            false,
        )
        .await
        .unwrap();

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert!(result.unchanged.is_empty(), "answered a stale unchanged");
    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert_eq!(
        count(&perspective, "ns://NoteShape", "ad4m://constructor", extra),
        0,
        "the extra own link is gone"
    );
}

/// A property's `ad4m://setter` is a class's own link on the property
/// node: a local removal drops the cache as the shape node's links do.
#[tokio::test]
async fn a_removed_property_setter_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    let setter = stored_link(&perspective, &property_node("title"), "ad4m://setter");
    perspective
        .remove_link(setter.clone().into(), None)
        .await
        .unwrap();

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert!(result.unchanged.is_empty());
    assert_eq!(
        count(
            &perspective,
            &property_node("title"),
            "ad4m://setter",
            &setter.data.target
        ),
        1,
        "the setter link is back"
    );
}

/// The same for an own link a peer's diff removes: the inbound SHACL
/// invalidation covers the whole own-link vocabulary, so the warm cache
/// is dropped and the next registration rewrites the link.
#[tokio::test]
async fn a_synced_own_link_removal_is_rewritten_not_read_as_unchanged() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    let repeat = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    assert_eq!(repeat.unchanged, vec!["ns://Note".to_string()]);

    // A removal names the link by its reifier (author, triple, timestamp),
    // so it is the stored expression itself that the diff carries — as a
    // peer removes the copy it authored.
    let constructor = stored_link(&perspective, "ns://NoteShape", "ad4m://constructor");
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff {
            additions: vec![],
            removals: vec![constructor.clone().into()],
        })
        .await
        .unwrap();
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "ad4m://constructor",
            &constructor.data.target
        ),
        0
    );

    let result = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();

    assert_eq!(result.written, vec!["ns://Note".to_string()]);
    assert!(result.unchanged.is_empty());
    assert_eq!(
        count(
            &perspective,
            "ns://NoteShape",
            "ad4m://constructor",
            &constructor.data.target
        ),
        1,
        "the constructor link is back"
    );
}

/// The holder check also runs on the fast path: a shape URI a node that
/// is not the class holds is refused from the cache, without a store
/// read per node. The foreign link is injected straight into the store,
/// so the cache stays warm and only the fast path's own check can refuse.
#[tokio::test]
async fn a_shape_uri_held_elsewhere_is_refused_on_the_fast_path() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    perspective
        .sparql_store
        .add_link(&peer_copy(&Link {
            source: "other://Node".into(),
            predicate: Some(SHAPE_PREDICATE.into()),
            target: "ns://NoteShape".into(),
        }))
        .unwrap();
    let before = all_links(&perspective);

    probe::reset();
    let err = perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap_err();

    assert!(
        err.to_string()
            .contains("already belongs to class 'other://Node'"),
        "{err}"
    );
    assert_eq!(
        probe::count(),
        0,
        "zero own-link reads: the refusal ran without re-reading the classes"
    );
    assert_eq!(all_links(&perspective), before, "nothing was written");
}

#[tokio::test]
async fn one_call_refuses_a_class_twice_and_a_shared_shape_uri() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let before = all_links(&perspective);

    let twice = perspective
        .register_shapes(vec![note(), note_with_integer_title()], &ctx)
        .await
        .unwrap_err();
    assert!(
        twice
            .to_string()
            .contains("Two shapes for class 'ns://Note'"),
        "{twice}"
    );

    let class = |target_class: &str| -> SHACLShape {
        serde_json::from_value(serde_json::json!({
            "target_class": target_class,
            // Ends with `TaskShape` and with `XTaskShape`.
            "node_shape_uri": "a://XTaskShape",
            "properties": [{"path": "a://title", "name": "title"}]
        }))
        .unwrap()
    };
    let shared = perspective
        .register_shapes(vec![class("a://Task"), class("b://XTask")], &ctx)
        .await
        .unwrap_err();
    assert!(shared.to_string().contains("share a shape URI"), "{shared}");

    assert_eq!(all_links(&perspective), before);
}

/// A task class in `ns`, with a title and a done flag, made by a
/// constructor that marks it with `{ns}kind`.
fn task(ns: &str) -> SHACLShape {
    serde_json::from_value(serde_json::json!({
        "target_class": format!("{ns}Task"),
        "constructor_actions": [
            {"action": "addLink", "source": "this", "predicate": format!("{ns}kind"), "target": format!("{ns}task")}
        ],
        "properties": [
            {"path": format!("{ns}kind"), "name": "kind", "has_value": format!("{ns}task"),
             "min_count": 1, "max_count": 1},
            {"path": format!("{ns}title"), "name": "title", "datatype": "xsd:string",
             "max_count": 1, "writable": true,
             "setter": [{"action": "setSingleTarget", "source": "this",
                         "predicate": format!("{ns}title"), "target": "value"}]}
        ]
    }))
    .unwrap()
}

/// Create `id` as `class` with `title`.
async fn create_task(
    perspective: &mut PerspectiveInstance,
    class: &str,
    id: &str,
    title: &str,
    ctx: &AgentContext,
) {
    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some(class.into()),
                query: None,
            },
            id.into(),
            Some(serde_json::json!({ "title": title })),
            None,
            ctx,
        )
        .await
        .unwrap();
}

/// The predicates of the links from `id`.
fn predicates_of(perspective: &PerspectiveInstance, id: &str) -> BTreeSet<String> {
    perspective
        .sparql_store
        .get_links_by_source(&crate::perspectives::sparql_store::EvalStop::none(), id)
        .unwrap()
        .into_iter()
        .map(|l| l.data.predicate.unwrap_or_default())
        .collect()
}

/// The property names of the shape `key` finds, sorted.
fn property_names(perspective: &PerspectiveInstance, key: &str) -> Vec<String> {
    let mut names: Vec<String> = perspective
        .get_shape(key)
        .unwrap()
        .properties
        .iter()
        .map(|p| p.name.clone())
        .collect();
    names.sort();
    names
}

/// Two classes of one name, `a://Task` and `b://Task`, are both
/// registered and each is addressed by its IRI: a create and a query
/// through an IRI use that class only, a relation whose `sh:class` is
/// `b://TaskShape` reads `b://Task`, and the bare name reads the least
/// IRI. The shape cache keeps the IRI and the name keys apart across
/// re-registration.
#[tokio::test]
async fn two_classes_of_one_name_coexist_by_iri() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let project: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "p://Project",
        "constructor_actions": [
            {"action": "addLink", "source": "this", "predicate": "p://kind", "target": "p://project"}
        ],
        "properties": [
            {"path": "p://kind", "name": "kind", "has_value": "p://project",
             "min_count": 1, "max_count": 1},
            {"path": "p://tasks", "name": "tasks", "relation_kind": "hasMany",
             "target_class_name": "Task", "class": "b://TaskShape"}
        ]
    }))
    .unwrap();

    let result = perspective
        .register_shapes(vec![task("b://"), task("a://"), project], &ctx)
        .await
        .unwrap();
    assert_eq!(result.written, ["a://Task", "b://Task", "p://Project"]);
    let classes: Vec<_> = perspective
        .shapes(Some(vec!["Task".into()]))
        .unwrap()
        .into_iter()
        .map(|s| s.shape.target_class)
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect();
    assert_eq!(classes, ["a://Task", "b://Task"]);
    let by_iri = perspective.shapes(Some(vec!["b://Task".into()])).unwrap();
    assert_eq!(by_iri.len(), 1);
    assert_eq!(by_iri[0].shape.target_class, "b://Task");

    // A create through each IRI runs that class's constructor and setter.
    create_task(&mut perspective, "a://Task", "expr://a1", "A", &ctx).await;
    create_task(&mut perspective, "b://Task", "expr://b1", "B", &ctx).await;
    assert_eq!(
        predicates_of(&perspective, "expr://a1"),
        BTreeSet::from(["a://kind".to_string(), "a://title".to_string()])
    );
    assert_eq!(
        predicates_of(&perspective, "expr://b1"),
        BTreeSet::from(["b://kind".to_string(), "b://title".to_string()])
    );

    // A query through each IRI reads that class only; the bare name reads
    // the least IRI.
    for (key, id, title) in [
        ("a://Task", "expr://a1", "A"),
        ("b://Task", "expr://b1", "B"),
        ("Task", "expr://a1", "A"),
    ] {
        let rows = crate::perspectives::interpretation_test_support::model_instances(
            &perspective,
            key,
            &["title"],
        )
        .await;
        assert_eq!(rows.len(), 1, "{key}: {rows:?}");
        assert_eq!(rows[0]["id"], id, "{key}: {rows:?}");
        assert_eq!(rows[0]["title"], title, "{key}: {rows:?}");
    }
    assert_eq!(
        perspective.get_shape("Task").unwrap().target_class,
        "a://Task"
    );

    // The relation reads `b://Task`, the class of its `sh:class`, though
    // the bare name `Task` reads `a://Task`.
    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("p://Project".into()),
                query: None,
            },
            "expr://p1".into(),
            None,
            None,
            &ctx,
        )
        .await
        .unwrap();
    for target in ["expr://a1", "expr://b1"] {
        perspective
            .add_link(
                Link {
                    source: "expr://p1".into(),
                    predicate: Some("p://tasks".into()),
                    target: target.into(),
                },
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
    }
    let read: serde_json::Value = serde_json::from_str(
        &perspective
            .model_query("p://Project", r#"{"include": {"tasks": true}}"#)
            .await
            .unwrap(),
    )
    .unwrap();
    let tasks = read["instances"][0]["tasks"].as_array().unwrap().clone();
    assert_eq!(tasks.len(), 1, "{read}");
    assert_eq!(tasks[0]["id"], "expr://b1", "{read}");
    assert_eq!(tasks[0]["title"], "B", "{read}");

    // Re-registering either class: every key reads its own class's
    // current shape.
    let property = |path: &str, name: &str| -> crate::perspectives::shacl_parser::PropertyShape {
        serde_json::from_value(serde_json::json!({"path": path, "name": name, "max_count": 1}))
            .unwrap()
    };
    for key in ["Task", "a://Task", "b://Task"] {
        perspective.get_shape(key).unwrap();
    }
    let mut b_task = task("b://");
    b_task.properties.push(property("b://done", "done"));
    perspective
        .register_shapes(vec![b_task], &ctx)
        .await
        .unwrap();
    assert_eq!(
        property_names(&perspective, "b://Task"),
        ["done", "kind", "title"]
    );
    assert_eq!(property_names(&perspective, "a://Task"), ["kind", "title"]);
    assert_eq!(property_names(&perspective, "Task"), ["kind", "title"]);

    let mut a_task = task("a://");
    a_task.properties.push(property("a://due", "due"));
    perspective
        .register_shapes(vec![a_task], &ctx)
        .await
        .unwrap();
    assert_eq!(
        property_names(&perspective, "Task"),
        ["due", "kind", "title"]
    );
    assert_eq!(
        property_names(&perspective, "a://Task"),
        ["due", "kind", "title"]
    );
    assert_eq!(
        property_names(&perspective, "b://Task"),
        ["done", "kind", "title"]
    );
    assert_eq!(
        perspective.get_shape("Task").unwrap().target_class,
        "a://Task"
    );
}

#[tokio::test]
async fn a_query_and_a_create_by_name_use_the_registered_class() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    // `MyTask`'s shape `a://MyTaskShape` and its `a://MyTask.title` end
    // like `Task`'s: a lookup by URI suffix could take its actions.
    let mut my_task = task("a://");
    my_task.target_class = "a://MyTask".into();
    my_task.constructor_actions[0].predicate = "a://mykind".into();
    my_task.properties[1].setter[0].predicate = "a://mytitle".into();
    perspective
        .register_shapes(vec![my_task], &ctx)
        .await
        .unwrap();
    perspective
        .register_shapes(vec![task("a://")], &ctx)
        .await
        .unwrap();
    // `b://Task` shares the name; the name reads the least IRI, `a://Task`.
    perspective
        .register_shapes(vec![task("b://")], &ctx)
        .await
        .unwrap();

    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("Task".into()),
                query: None,
            },
            "expr://t1".into(),
            Some(serde_json::json!({"title": "Write tests"})),
            None,
            &ctx,
        )
        .await
        .unwrap();

    // The create ran `a://Task`'s constructor and setter, nothing of `b://`.
    assert_eq!(count(&perspective, "expr://t1", "a://kind", "a://task"), 1);
    let titles: Vec<_> = perspective
        .sparql_store
        .query_links(
            &crate::perspectives::sparql_store::EvalStop::none(),
            Some("expr://t1"),
            Some("a://title"),
            None,
            None,
            None,
            None,
        )
        .unwrap();
    assert_eq!(titles.len(), 1);
    assert!(perspective
        .sparql_store
        .get_links_by_source(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "expr://t1"
        )
        .unwrap()
        .iter()
        .all(|l| {
            let p = l.data.predicate.as_deref().unwrap_or("");
            !p.starts_with("b://") && p != "a://mykind" && p != "a://mytitle"
        }));

    // A query by the name reads `a://Task`'s shape: it finds the instance
    // by `a://kind` and reads its title through `a://title`.
    let shape = perspective.get_shape("Task").unwrap();
    assert_eq!(shape.target_class, "a://Task");
    let rows = crate::perspectives::interpretation_test_support::model_instances(
        &perspective,
        "Task",
        &["title"],
    )
    .await;
    assert_eq!(rows.len(), 1, "{rows:?}");
    assert_eq!(rows[0]["id"], "expr://t1", "{rows:?}");
    assert_eq!(rows[0]["title"], "Write tests", "{rows:?}");
}

/// A class is found by its exact name: `Message` is not `ChatMessage`,
/// though `ChatMessageShape` ends with `MessageShape`.
#[tokio::test]
async fn a_name_finds_only_the_class_of_exactly_that_name() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let chat_message: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "chat://ChatMessage",
        "constructor_actions": [{"action": "addLink", "source": "this",
                                 "predicate": "chat://kind", "target": "chat://message"}],
        "properties": [{"path": "chat://body", "name": "body", "max_count": 1,
            "setter": [{"action": "setSingleTarget", "source": "this",
                        "predicate": "chat://body", "target": "value"}]}]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![chat_message], &ctx)
        .await
        .unwrap();
    let before = all_links(&perspective);

    let created = perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("Message".into()),
                query: None,
            },
            "expr://m1".into(),
            Some(serde_json::json!({"body": "hi"})),
            None,
            &ctx,
        )
        .await;

    assert!(created.is_err(), "{created:?}");
    assert_eq!(all_links(&perspective), before, "nothing written");
    assert!(perspective.get_shape("Message").is_err());
    assert!(perspective.get_shape("ChatMessage").is_ok());
    assert!(crate::perspectives::model_query::shape::find_class(
        &perspective.sparql_store,
        "Message"
    )
    .unwrap()
    .is_none());
}

/// A task in `old://`, as an app registered it before this revision.
const OLD_TASK: &str = r#"{
  "target_class":"old://Task",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"old://kind","target":"old://task"}],
  "properties":[
    {"path":"old://title","name":"title","datatype":"xsd:string","max_count":1,
     "where_predicates":{"title":"old://title","done":"old://done"},
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"old://title","target":"value"}]}
  ]
}"#;

/// The links the previous writer (`add_sdna` with SHACL JSON on
/// perf/sdk-round-trips: `parse_shacl_to_links` and `add_sdna_inner`) stored
/// for [`OLD_TASK`]: the name-index links, then the class, shape and property
/// links with action lists serialised in struct field order and maps
/// (`where_predicates`) in whatever key order its map yielded.
const OLD_WRITER_LINKS: [(&str, &str, &str); 17] = [
    (
        "ad4m://self",
        "ad4m://has_subject_class",
        "literal:string:Task",
    ),
    (
        "literal:string:Task",
        "ad4m://sdna",
        "literal:string:%2F%2F%20SHACL",
    ),
    (
        "ad4m://self",
        "ad4m://has_shacl",
        "literal:string:shacl://Task",
    ),
    (
        "literal:string:shacl://Task",
        "ad4m://shacl_shape_uri",
        "old://TaskShape",
    ),
    (
        "old://Task",
        "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "ad4m://SubjectClass",
    ),
    ("old://Task", "ad4m://shape", "old://TaskShape"),
    (
        "old://TaskShape",
        "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "http://www.w3.org/ns/shacl#NodeShape",
    ),
    (
        "old://TaskShape",
        "http://www.w3.org/ns/shacl#targetClass",
        "old://Task",
    ),
    (
        "old://TaskShape",
        "ad4m://constructor",
        r#"literal:string:[{"action":"addLink","source":"this","predicate":"old://kind","target":"old://task"}]"#,
    ),
    ("old://TaskShape", "ad4m://destructor", "literal:string:[]"),
    (
        "old://TaskShape",
        "http://www.w3.org/ns/shacl#property",
        "old://Task.title",
    ),
    (
        "old://Task.title",
        "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "http://www.w3.org/ns/shacl#PropertyShape",
    ),
    (
        "old://Task.title",
        "http://www.w3.org/ns/shacl#path",
        "old://title",
    ),
    (
        "old://Task.title",
        "http://www.w3.org/ns/shacl#datatype",
        "xsd:string",
    ),
    (
        "old://Task.title",
        "http://www.w3.org/ns/shacl#maxCount",
        "literal:1^^xsd:integer",
    ),
    (
        "old://Task.title",
        "ad4m://setter",
        r#"literal:string:[{"action":"setSingleTarget","source":"this","predicate":"old://title","target":"value"}]"#,
    ),
    (
        "old://Task.title",
        "ad4m://wherePredicates",
        r#"literal:string:{"title":"old://title","done":"old://done"}"#,
    ),
];

#[tokio::test]
async fn classes_the_previous_writer_stored_are_read_and_rewritten_once() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    for (source, predicate, target) in OLD_WRITER_LINKS {
        perspective
            .add_link(
                Link {
                    source: source.into(),
                    predicate: Some(predicate.into()),
                    target: target.into(),
                },
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
    }
    let old_task: SHACLShape = serde_json::from_str(OLD_TASK).unwrap();

    // Read as stored: the same shape the current writer would store.
    let read = perspective.shapes(Some(vec!["Task".into()])).unwrap();
    assert_eq!(read.len(), 1, "{read:?}");
    assert_eq!(read[0].shape, stored_form(&old_task));
    assert_eq!(
        perspective.get_shape("Task").unwrap().target_class,
        "old://Task"
    );

    assert_eq!(
        read[0].shape.properties[0]
            .where_predicates
            .as_ref()
            .map(|m| m
                .iter()
                .map(|(k, v)| (k.as_str(), v.as_str()))
                .collect::<Vec<_>>()),
        Some(vec![("done", "old://done"), ("title", "old://title")])
    );

    // The previous writer wrote action lists in struct field order and maps
    // in its map's key order, the current one in canonical JSON: the first
    // registration rewrites those three literals, and only them.
    let before = all_links(&perspective);
    let result = perspective
        .register_shapes(vec![old_task.clone()], &ctx)
        .await
        .unwrap();
    assert_eq!(result.written, vec!["old://Task".to_string()]);
    let after = all_links(&perspective);
    let changed = |a: &BTreeSet<_>, b: &BTreeSet<_>| -> BTreeSet<(String, String)> {
        a.difference(b)
            .map(|l: &(String, String, String, String, String)| (l.0.clone(), l.1.clone()))
            .collect()
    };
    let rewritten: BTreeSet<(String, String)> = [
        ("old://TaskShape", "ad4m://constructor"),
        ("old://Task.title", "ad4m://setter"),
        ("old://Task.title", "ad4m://wherePredicates"),
    ]
    .into_iter()
    .map(|(s, p)| (s.to_string(), p.to_string()))
    .collect();
    assert_eq!(changed(&before, &after), rewritten, "removed");
    assert_eq!(changed(&after, &before), rewritten, "added");
    // The old name-index links are not the class's own: they stay.
    for (source, predicate, target) in &OLD_WRITER_LINKS[..4] {
        assert_eq!(count(&perspective, source, predicate, target), 1);
    }
    assert_eq!(
        perspective.shapes(Some(vec!["Task".into()])).unwrap()[0].shape,
        stored_form(&old_task)
    );

    let again = perspective
        .register_shapes(vec![old_task], &ctx)
        .await
        .unwrap();
    assert_eq!(again.unchanged, vec!["old://Task".to_string()]);
}

#[tokio::test]
async fn two_concurrent_registrations_of_one_shape_write_once() {
    let (perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let (mut first, mut second) = (perspective.clone(), perspective.clone());
    let (a, b) = tokio::join!(
        first.register_shapes(vec![note()], &ctx),
        second.register_shapes(vec![note()], &ctx)
    );
    let (a, b) = (a.unwrap(), b.unwrap());

    // One wrote, the other found the shape stored.
    let mut outcomes = [
        (a.written.clone(), a.unchanged.clone()),
        (b.written.clone(), b.unchanged.clone()),
    ];
    outcomes.sort();
    let note_iri = vec!["ns://Note".to_string()];
    assert_eq!(
        outcomes,
        [(vec![], note_iri.clone()), (note_iri, vec![])],
        "{a:?} {b:?}"
    );
    assert_eq!(a.generation, b.generation);

    // Every own link once.
    let expected = shape_links(note(), "Note").unwrap();
    let nodes: BTreeSet<&str> = expected.iter().map(|l| l.source.as_str()).collect();
    let triples: Vec<Triple> = perspective
        .sparql_store
        .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
        .unwrap()
        .iter()
        .filter(|l| nodes.contains(l.data.source.as_str()))
        .map(|l| triple(&l.data))
        .collect();
    let distinct: BTreeSet<&Triple> = triples.iter().collect();
    assert_eq!(triples.len(), distinct.len(), "a triple stored twice");
    assert_eq!(triples.len(), expected.len());
    assert_eq!(
        count(
            &perspective,
            "ns://Note",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            SUBJECT_CLASS
        ),
        1
    );
    for link in &expected {
        assert!(distinct.contains(&triple(link)), "missing {link:?}");
    }
    assert_eq!(
        perspective.shapes(None).unwrap(),
        first.shapes(None).unwrap()
    );
    assert_eq!(
        perspective.shapes(None).unwrap()[0].shape,
        stored_form(&note())
    );
}

/// Two peers register a class of one name, each before it saw the other's,
/// and sync brings each the other's links. `find_class` reads the class of
/// the least IRI, `a://Task`, on both, and each IRI reads its own class.
/// Registering both again writes nothing, so an app that registers its
/// classes on every start still starts.
#[tokio::test]
async fn a_class_name_two_peers_registered_answers_for_the_class_readers_find() {
    let (mut a_side, _, a_ctx) = setup_perspective_no_llm(&[]).await;
    let (mut b_side, _, b_ctx) = setup_perspective_no_llm(&[]).await;
    a_side
        .register_shapes(vec![task("a://")], &a_ctx)
        .await
        .unwrap();
    b_side
        .register_shapes(vec![task("b://")], &b_ctx)
        .await
        .unwrap();
    // Sync: each side receives the other peer's registration.
    for (side, ns) in [(&a_side, "b://"), (&b_side, "a://")] {
        side.diff_from_link_language(crate::types::PerspectiveDiff {
            additions: shape_links(task(ns), "Task")
                .unwrap()
                .iter()
                .map(peer_copy)
                .collect(),
            removals: vec![],
        })
        .await
        .unwrap();
    }

    for (side, ctx) in [(&mut a_side, &a_ctx), (&mut b_side, &b_ctx)] {
        assert_eq!(side.get_shape("Task").unwrap().target_class, "a://Task");
        for class in ["a://Task", "b://Task"] {
            assert_eq!(side.get_shape(class).unwrap().target_class, class);
        }
        let before = all_links(side);

        let again = side
            .register_shapes(vec![task("a://"), task("b://")], ctx)
            .await
            .unwrap();
        assert_eq!(again.unchanged, ["a://Task", "b://Task"]);
        assert!(again.written.is_empty());
        assert_eq!(all_links(side), before, "nothing is written");
    }

    // A class registered later whose IRI sorts first takes the bare name;
    // the IRI still reads the earlier class.
    let (mut fresh, _, ctx) = setup_perspective_no_llm(&[]).await;
    fresh
        .register_shapes(vec![task("b://")], &ctx)
        .await
        .unwrap();
    assert_eq!(fresh.get_shape("Task").unwrap().target_class, "b://Task");
    fresh
        .register_shapes(vec![task("a://")], &ctx)
        .await
        .unwrap();
    assert_eq!(fresh.get_shape("Task").unwrap().target_class, "a://Task");
    assert_eq!(
        fresh.get_shape("b://Task").unwrap().target_class,
        "b://Task"
    );
}

/// [`NOTE`] with an untyped relation `about` that declares `polymorphic`
/// (`ad4m://polymorphic`, #1829), or not.
fn note_with_polymorphic_about(polymorphic: Option<bool>) -> SHACLShape {
    let mut shape = note();
    let mut about: crate::perspectives::shacl_parser::PropertyShape = serde_json::from_str(
        r#"{"path":"ns://about","name":"about","relation_kind":"hasOne","max_count":1}"#,
    )
    .unwrap();
    about.polymorphic = polymorphic;
    shape.properties.push(about);
    shape
}

/// The registry owns `ad4m://polymorphic`: a declared relation registers
/// once, reads back with its flag, and a shape that drops the flag removes
/// the triple.
#[tokio::test]
async fn a_polymorphic_relation_registers_once_and_reads_back() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let about = property_node("about");
    let poly = note_with_polymorphic_about(Some(true));
    perspective
        .register_shapes(vec![poly.clone()], &ctx)
        .await
        .unwrap();
    assert_eq!(
        count(&perspective, &about, "ad4m://polymorphic", "literal:true"),
        1
    );

    let again = perspective
        .register_shapes(vec![poly.clone()], &ctx)
        .await
        .unwrap();
    assert_eq!(again.unchanged, vec!["ns://Note".to_string()]);
    assert!(again.written.is_empty());

    let stored = perspective.shapes(Some(vec!["ns://Note".into()])).unwrap();
    assert_eq!(stored[0].shape, stored_form(&poly));
    let read = stored[0]
        .shape
        .properties
        .iter()
        .find(|p| p.name.as_deref() == Some("about"))
        .unwrap();
    assert_eq!(read.polymorphic, Some(true));

    let plain = perspective
        .register_shapes(vec![note_with_polymorphic_about(None)], &ctx)
        .await
        .unwrap();
    assert_eq!(plain.written, vec!["ns://Note".to_string()]);
    assert_eq!(
        count(&perspective, &about, "ad4m://polymorphic", "literal:true"),
        0
    );
}

/// `a://Thing` property `x.y` and `a://Thing.x` property `y` share the node
/// `a://Thing.x.y`. Dropping `Thing` must keep the links the class that
/// stays still stores on that node.
#[tokio::test]
async fn dropping_a_class_keeps_a_shared_property_node() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let thing: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing",
        "properties": [
            {"path": "a://kept", "name": "x.y", "max_count": 1},
            {"path": "a://only", "name": "only", "max_count": 1}
        ]
    }))
    .unwrap();
    let nested: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing.x",
        "properties": [
            {"path": "a://kept", "name": "y", "max_count": 1}
        ]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![thing, nested.clone()], &ctx)
        .await
        .unwrap();
    // Each class writes its own link. The triples match: the node holds two, or
    // one when both were written in the same millisecond (one identity).
    const PATH: (&str, &str) = ("http://www.w3.org/ns/shacl#path", "a://kept");
    const KIND: (&str, &str) = (
        "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        "http://www.w3.org/ns/shacl#PropertyShape",
    );
    let at_node = |p: &PerspectiveInstance, (predicate, target): (&str, &str)| {
        count(p, "a://Thing.x.y", predicate, target)
    };
    let (paths, kinds) = (at_node(&perspective, PATH), at_node(&perspective, KIND));
    assert!((1..=2).contains(&paths), "{paths}");
    assert!((1..=2).contains(&kinds), "{kinds}");
    assert_eq!(
        count(
            &perspective,
            "a://Thing.only",
            "http://www.w3.org/ns/shacl#path",
            "a://only"
        ),
        1
    );

    perspective
        .register_shapes_with(
            vec![nested],
            crate::types::LinkMutations::default(),
            &["a://Thing".to_string()],
            &ctx,
        )
        .await
        .unwrap();

    // The retained class's links stay; whether the dropped class's copy of the
    // same triple goes too is up to the store, but at least the triple stays.
    assert!(
        at_node(&perspective, PATH) >= 1,
        "the shared property path was removed with the dropped class"
    );
    assert!(
        at_node(&perspective, KIND) >= 1,
        "the shared property node type was removed with the dropped class"
    );
    assert_eq!(
        count(
            &perspective,
            "a://Thing.only",
            "http://www.w3.org/ns/shacl#path",
            "a://only"
        ),
        0
    );
    assert_eq!(
        count(
            &perspective,
            "a://Thing",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            SUBJECT_CLASS
        ),
        0
    );
}

#[tokio::test]
async fn an_unrelated_drop_keeps_a_class_whose_shared_node_does_not_rebuild() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    // `a://Thing` property `x.y` and `a://Thing.x` property `y` both own the
    // node `a://Thing.x.y`. Each class registers: alone each shape is valid,
    // but merged the node reads as one property with both `datatype` and
    // `class`, which `shape_links` refuses to re-encode.
    let thing: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing",
        "properties": [
            {"path": "a://title", "name": "x.y", "datatype": "xsd:string", "max_count": 1}
        ]
    }))
    .unwrap();
    let nested: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing.x",
        "properties": [
            {"path": "a://owner", "name": "y", "class": "a://OwnerShape", "max_count": 1}
        ]
    }))
    .unwrap();
    let gone: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "b://Gone",
        "properties": [
            {"path": "b://title", "name": "title", "datatype": "xsd:string", "max_count": 1}
        ]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![thing, nested, gone], &ctx)
        .await
        .unwrap();

    perspective
        .register_shapes_with(
            vec![],
            crate::types::LinkMutations::default(),
            &["b://Gone".to_string()],
            &ctx,
        )
        .await
        .unwrap();

    // The drop ran and the merged node's declarations all stay: stripping
    // either class's copy would leave its shape unreadable.
    assert_eq!(
        count(
            &perspective,
            "b://Gone",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            SUBJECT_CLASS
        ),
        0
    );
    assert!(
        count(
            &perspective,
            "a://Thing.x.y",
            "http://www.w3.org/ns/shacl#datatype",
            XSD_STRING
        ) >= 1
    );
    assert!(
        count(
            &perspective,
            "a://Thing.x.y",
            "http://www.w3.org/ns/shacl#class",
            "a://OwnerShape"
        ) >= 1
    );
}

/// A flag literal that looks like a URI is stored as a `literal:string:`
/// term, not an IRI. Dropping the class the property node is shared with
/// must keep that term: rebuilding the surviving class's shape turns it
/// into an IRI otherwise, and the stored literal goes with the dropped
/// class. An IRI-valued flag beside it is the control.
#[tokio::test]
async fn dropping_a_class_keeps_a_uri_looking_literal_flag() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    const HAS_VALUE: &str = "http://www.w3.org/ns/shacl#hasValue";
    let flag = "literal:string:https%3A%2F%2Fexample.com";
    let thing: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing",
        "properties": [
            {"path": "a://kept", "name": "x.y", "has_value": flag, "min_count": 1, "max_count": 1},
            {"path": "a://kind", "name": "x.z", "has_value": "a://Flag", "min_count": 1, "max_count": 1}
        ]
    }))
    .unwrap();
    let nested: SHACLShape = serde_json::from_value(serde_json::json!({
        "target_class": "a://Thing.x",
        "properties": [
            {"path": "a://kept", "name": "y", "has_value": flag, "min_count": 1, "max_count": 1},
            {"path": "a://kind", "name": "z", "has_value": "a://Flag", "min_count": 1, "max_count": 1}
        ]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![thing, nested], &ctx)
        .await
        .unwrap();
    assert!(count(&perspective, "a://Thing.x.y", HAS_VALUE, flag) >= 1);

    // The surviving class is not in the call — an unmount's call holds no
    // shapes — so the links it keeps are rebuilt from its stored shape.
    perspective
        .register_shapes_with(
            vec![],
            crate::types::LinkMutations::default(),
            &["a://Thing".to_string()],
            &ctx,
        )
        .await
        .unwrap();

    assert!(
        count(&perspective, "a://Thing.x.y", HAS_VALUE, flag) >= 1,
        "the shared node's literal flag was removed with the dropped class"
    );
    assert_eq!(
        count(
            &perspective,
            "a://Thing.x.y",
            HAS_VALUE,
            "https://example.com"
        ),
        0,
        "the literal flag was rewritten as an IRI"
    );
    assert!(
        count(&perspective, "a://Thing.x.z", HAS_VALUE, "a://Flag") >= 1,
        "the shared node's IRI flag was removed with the dropped class"
    );
}

/// A class in `bench{i}://` with 5 string properties, as an app's model
/// registration builds it.
fn bench_class(i: usize) -> SHACLShape {
    let ns = format!("bench{i}://");
    serde_json::from_value(serde_json::json!({
        "target_class": format!("{ns}Class{i}"),
        "constructor_actions": [{"action": "addLink", "source": "this",
                                 "predicate": format!("{ns}kind"), "target": format!("{ns}class")}],
        "properties": (0..5)
            .map(|p| serde_json::json!({
                "path": format!("{ns}prop{p}"),
                "name": format!("prop{p}"),
                "datatype": "xsd:string",
                "max_count": 1,
                "writable": true,
                "setter": [{"action": "setSingleTarget", "source": "this",
                            "predicate": format!("{ns}prop{p}"), "target": "value"}]
            }))
            .collect::<Vec<_>>()
    }))
    .unwrap()
}

/// What an unchanged `register_shapes` costs: register 37 classes of 5
/// properties (the size a WE start sends), then time a second identical
/// registration with a warm and a cold registry cache, and 12 concurrent
/// identical ones (a boot's burst). Run in release:
/// `cargo test --release --lib register_shapes_unchanged_benchmark -- --ignored --nocapture`.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore]
async fn register_shapes_unchanged_benchmark() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    let shapes: Vec<SHACLShape> = (0..37).map(bench_class).collect();

    let t = std::time::Instant::now();
    let first = perspective
        .register_shapes(shapes.clone(), &ctx)
        .await
        .unwrap();
    println!("first registration (37 classes written): {:?}", t.elapsed());
    assert_eq!(first.written.len(), 37);

    let t = std::time::Instant::now();
    let second = perspective
        .register_shapes(shapes.clone(), &ctx)
        .await
        .unwrap();
    println!("second registration, warm cache: {:?}", t.elapsed());
    assert_eq!(second.unchanged.len(), 37);
    assert!(second.written.is_empty());

    perspective.clear_shape_cache();
    let t = std::time::Instant::now();
    let third = perspective
        .register_shapes(shapes.clone(), &ctx)
        .await
        .unwrap();
    println!("second registration, cold cache: {:?}", t.elapsed());
    assert_eq!(third.unchanged.len(), 37);
    assert!(third.written.is_empty());

    let t = std::time::Instant::now();
    let mut handles = Vec::new();
    for _ in 0..12 {
        let mut p = perspective.clone();
        let shapes = shapes.clone();
        let ctx = ctx.clone();
        handles.push(tokio::spawn(async move {
            p.register_shapes(shapes, &ctx).await
        }));
    }
    for handle in handles {
        let result = handle.await.unwrap().unwrap();
        assert_eq!(result.unchanged.len(), 37);
        assert!(result.written.is_empty());
    }
    println!("12 concurrent identical registrations: {:?}", t.elapsed());
}

/// [`NOTE`] with `title` required: its type rule gains `ns://title` as a
/// required predicate, so installing it is a scoped rebuild, not the first
/// full one.
fn note_requiring_title() -> SHACLShape {
    let mut shape = note();
    let title = shape
        .properties
        .iter_mut()
        .find(|p| p.name.as_deref() == Some("title"))
        .unwrap();
    title.min_count = Some(1);
    shape
}

/// An unchanged registration runs no shape write, so `refresh_type_index`
/// never ran: a rebuild a failed install still owes is retried by the
/// unchanged call rather than left for the next real change.
#[tokio::test]
async fn an_unchanged_registration_retries_an_owed_type_rebuild() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note()], &ctx)
        .await
        .unwrap();
    // `ns://kind` alone makes the subject a member under the flag-only rule.
    let signer = TestSigner::generate();
    let signed = signer.sign(
        Link {
            source: "ns://s1".to_string(),
            predicate: Some("ns://kind".to_string()),
            target: "ns://note".to_string(),
        }
        .normalize(),
    );
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        })
        .unwrap();
    assert_eq!(
        type_index::types_of(&perspective.sparql_store, type_index::ALL_GRAPH, "ns://s1"),
        vec!["ns://Note"]
    );

    // The rule change's scoped rebuild is made to fail after it staged its
    // rows: the registration writes the shape, but the rebuild is owed.
    type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
    let changed = perspective
        .register_shapes(vec![note_requiring_title()], &ctx)
        .await
        .unwrap();
    assert_eq!(changed.written, vec!["ns://Note".to_string()]);
    assert!(perspective.sparql_store.type_index_owed());

    // Registering the same shape again writes nothing — and runs the owed
    // rebuild instead of leaving it for the next real change.
    let again = perspective
        .register_shapes(vec![note_requiring_title()], &ctx)
        .await
        .unwrap();
    assert_eq!(again.unchanged, vec!["ns://Note".to_string()]);
    assert!(again.written.is_empty());
    assert!(!perspective.sparql_store.types_dirty());
    assert!(!perspective.sparql_store.type_index_owed());
    // The owed rebuild ran: `ns://s1` lost its row under the new rule.
    assert_eq!(
        type_index::types_of(&perspective.sparql_store, type_index::ALL_GRAPH, "ns://s1"),
        Vec::<String>::new()
    );
}

/// `register_shapes` on its own thread and current-thread runtime: `arm` runs
/// there first, because the rebuild's test hooks are thread-locals and only
/// the thread the install runs on may arm them.
fn register_on_thread(
    mut perspective: PerspectiveInstance,
    shapes: Vec<SHACLShape>,
    ctx: AgentContext,
    arm: impl FnOnce() + Send + 'static,
) -> std::thread::JoinHandle<Result<RegisterResult, AnyError>> {
    std::thread::spawn(move || {
        arm();
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap()
            .block_on(perspective.register_shapes(shapes, &ctx))
    })
}

/// A member link of `ns://Note` under the flag-only rule (`kind` alone).
fn note_member(perspective: &PerspectiveInstance, signer: &TestSigner, subject: &str) {
    let signed = signer.sign(
        Link {
            source: subject.to_string(),
            predicate: Some("ns://kind".to_string()),
            target: "ns://note".to_string(),
        }
        .normalize(),
    );
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            author: signed.author,
            timestamp: signed.timestamp,
            data: signed.data,
            proof: signed.proof,
            status: Some(LinkStatus::Shared),
        })
        .unwrap();
}

/// While a shape write's scoped rebuild is in flight, an unchanged
/// registration writes nothing and owes nothing: the rebuild already pays
/// what `type_index_owed` reports. Running `refresh_type_index` there marked
/// every class stale (`invalidate_types` sets `All`) for the rest of the
/// rebuild, and the rebuild's own publish then left the mark.
#[tokio::test]
async fn a_repeated_registration_during_a_scoped_rebuild_dirties_no_other_class() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note(), task("t://")], &ctx)
        .await
        .unwrap();
    let signer = TestSigner::generate();
    note_member(&perspective, &signer, "ns://s0");
    let member = signer.sign(
        Link {
            source: "t://s0".to_string(),
            predicate: Some("t://kind".to_string()),
            target: "t://task".to_string(),
        }
        .normalize(),
    );
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            author: member.author,
            timestamp: member.timestamp,
            data: member.data,
            proof: member.proof,
            status: Some(LinkStatus::Shared),
        })
        .unwrap();

    // The changed registration's scoped rebuild is held where its dirt is
    // marked: the diff's classes are dirty and the diff is pending, but no
    // chunk has committed yet.
    let (marked_tx, marked_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let changed = register_on_thread(
        perspective.clone(),
        vec![note_requiring_title(), task("t://")],
        ctx.clone(),
        move || {
            crate::perspectives::sparql_store::TYPE_DIRT_MARK.with(|m| {
                *m.borrow_mut() = Some(Box::new(move |_store| {
                    let _ = marked_tx.send(());
                    let _ = release_rx.recv();
                }));
            });
        },
    );
    marked_rx.recv().unwrap();
    assert!(perspective.sparql_store.class_dirty("ns://Note"));
    assert!(!perspective.sparql_store.class_dirty("t://Task"));

    // Registering the same shapes again writes nothing — and must not widen
    // the dirt the rebuild in flight is paying. With the bug, its refresh's
    // `invalidate_types` sets `All` before `publish_types` waits on the
    // writer lock the rebuild holds; with the fix the call returns at once.
    let again = register_on_thread(
        perspective.clone(),
        vec![note_requiring_title(), task("t://")],
        ctx.clone(),
        || {},
    );
    let mut widened = false;
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !again.is_finished() {
        if perspective.sparql_store.type_dirt().classes.is_none() {
            // `classes` reads `Some` only while the dirt is per class: `None`
            // during a held rebuild means it was marked `All`.
            widened = true;
            break;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the unchanged registration neither returned nor marked the dirt"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    release_tx.send(()).unwrap();
    let changed = changed.join().unwrap().unwrap();
    let again = again.join().unwrap().unwrap();
    assert_eq!(changed.written, vec!["ns://Note".to_string()]);
    assert!(again.written.is_empty());
    assert!(
        !widened,
        "the unchanged registration widened the dirt to every class during the rebuild"
    );
    assert!(!perspective.sparql_store.class_dirty("t://Task"));
    assert_eq!(
        type_index::types_of(&perspective.sparql_store, type_index::ALL_GRAPH, "t://s0"),
        vec!["t://Task"],
        "the unchanged class's index rows were kept"
    );
    // The rebuild in flight paid what was owed: no dirt is left and nothing
    // is pending once it publishes.
    assert!(!perspective.sparql_store.types_dirty());
    assert!(!perspective.sparql_store.type_index_owed());
    assert_eq!(
        type_index::types_of(&perspective.sparql_store, type_index::ALL_GRAPH, "ns://s0"),
        Vec::<String>::new(),
        "ns://s0 lost its row under the new rule"
    );
}

/// The skip is only a wait, not a loss: an unchanged registration that ran
/// while the rebuild was in flight retried nothing, but when that rebuild
/// then fails its pending set and marked dirt stay owed — and the next
/// unchanged registration runs the retry.
#[tokio::test]
async fn a_rebuild_failing_after_the_skipped_retry_keeps_its_debt() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note(), task("t://")], &ctx)
        .await
        .unwrap();
    let signer = TestSigner::generate();
    note_member(&perspective, &signer, "ns://s0");

    let (marked_tx, marked_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let changed = register_on_thread(
        perspective.clone(),
        vec![note_requiring_title(), task("t://")],
        ctx.clone(),
        move || {
            crate::perspectives::sparql_store::TYPE_DIRT_MARK.with(|m| {
                *m.borrow_mut() = Some(Box::new(move |_store| {
                    let _ = marked_tx.send(());
                    let _ = release_rx.recv();
                }));
            });
            type_index::FAIL_TYPE_REBUILD.with(|f| f.set(true));
        },
    );
    marked_rx.recv().unwrap();

    // The unchanged registration while the rebuild holds skips the refresh:
    // it returns before the writer lock is free.
    let again = register_on_thread(
        perspective.clone(),
        vec![note_requiring_title(), task("t://")],
        ctx.clone(),
        || {},
    );
    let mut widened = false;
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !again.is_finished() {
        if perspective.sparql_store.type_dirt().classes.is_none() {
            widened = true;
            break;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the unchanged registration neither returned nor marked the dirt"
        );
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    release_tx.send(()).unwrap();
    changed.join().unwrap().unwrap();
    again.join().unwrap().unwrap();
    assert!(
        !widened,
        "the unchanged registration widened the dirt during the rebuild"
    );

    // The rebuild failed: its classes stay dirty and pending, so a retry is
    // still owed — the skipped call paid nothing.
    assert!(perspective.sparql_store.class_dirty("ns://Note"));
    assert!(perspective.sparql_store.type_index_owed());

    let retried = perspective
        .register_shapes(vec![note_requiring_title(), task("t://")], &ctx)
        .await
        .unwrap();
    assert!(retried.written.is_empty());
    assert!(!perspective.sparql_store.types_dirty());
    assert!(!perspective.sparql_store.type_index_owed());
    assert_eq!(
        type_index::types_of(&perspective.sparql_store, type_index::ALL_GRAPH, "ns://s0"),
        Vec::<String>::new(),
        "the retried rebuild installed the new rule's answer"
    );
}

/// Dirt widened by anything else while a scoped rebuild is in flight —
/// `invalidate_types` here stands for any path that marks `All` without the
/// writer lock — outlives that rebuild: the moved generation keeps the
/// rebuild's publish from clearing it, so it stays owed until a later
/// registration retries it.
#[tokio::test]
async fn dirt_widened_during_a_scoped_rebuild_stays_owed_until_retried() {
    let (mut perspective, _, ctx) = setup_perspective_no_llm(&[]).await;
    perspective
        .register_shapes(vec![note(), task("t://")], &ctx)
        .await
        .unwrap();

    let (marked_tx, marked_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let changed = register_on_thread(
        perspective.clone(),
        vec![note_requiring_title(), task("t://")],
        ctx.clone(),
        move || {
            crate::perspectives::sparql_store::TYPE_DIRT_MARK.with(|m| {
                *m.borrow_mut() = Some(Box::new(move |_store| {
                    let _ = marked_tx.send(());
                    let _ = release_rx.recv();
                }));
            });
        },
    );
    marked_rx.recv().unwrap();
    assert!(!perspective.sparql_store.class_dirty("t://Task"));

    perspective.sparql_store.invalidate_types();
    assert!(perspective.sparql_store.class_dirty("t://Task"));
    release_tx.send(()).unwrap();
    changed.join().unwrap().unwrap();

    // The rebuild's publish found the moved generation and left the `All`:
    // the wider debt was not the rebuild's to pay, and it is not lost.
    assert!(perspective.sparql_store.types_dirty());
    assert!(perspective.sparql_store.type_index_owed());

    let again = perspective
        .register_shapes(vec![note_requiring_title(), task("t://")], &ctx)
        .await
        .unwrap();
    assert!(again.written.is_empty());
    assert!(!perspective.sparql_store.types_dirty());
    assert!(!perspective.sparql_store.type_index_owed());
}
