//! Failed expression storage must not publish the input through property links.

use super::*;
use crate::perspectives::instances::{
    self, InstanceAddToCollection, InstanceCreate, InstanceError, InstanceUpdate,
};
use serde_json::json;

async fn refuses_expression_write(throwing: bool, operation: &str) {
    crate::test_utils::init_v8_platform();
    crate::test_utils::test_languages_directory();
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let controller = crate::languages::LanguageController::global_instance();
    let language = if throwing {
        let source =
            include_str!("../../languages/fixtures/expression_failure_test_language.js");
        let address = crate::content_hash::content_hash(source);
        let path = controller
            .save_language_bundle(&address, source, None)
            .unwrap();
        controller.load_language(path, false).await.unwrap()
    } else {
        "QmUnavailableExpressionWriter".to_string()
    };
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(&json!({
        "target_class": "failure://Doc",
        "constructor_actions": [{"action": "addLink", "source": "this", "predicate": "rdf://type", "target": "failure://Doc"}],
        "properties": [
            {"path": "rdf://type", "name": "type", "has_value": "failure://Doc", "min_count": 1, "max_count": 1},
            {"path": "failure://file", "name": "file", "max_count": 1, "writable": true,
             "resolve_language": "purpose:files",
             "setter": [{"action": "setSingleTarget", "source": "this", "predicate": "failure://file", "target": "value"}]},
            {"path": "failure://files", "name": "files", "collection": true, "writable": true,
             "resolve_language": "purpose:files",
             "adder": [{"action": "addLink", "source": "this", "predicate": "failure://files", "target": "value"}]}
        ]
    }).to_string(), &ctx).await.unwrap();
    // A verified entry can be in force before its language is installed locally.
    p.add_link(
        mount_entry::SharedMount::mount("files", &language, None, vec![])
            .to_link()
            .unwrap(),
        LinkStatus::Shared,
        None,
        &ctx,
    )
    .await
    .unwrap();
    assert_eq!(
        p.get_resolve_language_from_shacl("failure://Doc", "file")
            .await
            .unwrap(),
        Some(language.clone())
    );
    let raw = json!({"name": "private.txt", "data_base64": "cHJpdmF0ZSBjb250ZW50"});

    for caller_batch in [false, true] {
        let base = format!("failure://{}-{}", operation, caller_batch);
        if matches!(operation, "setter" | "adder") {
            p.add_links(
                vec![
                    Link {
                        source: base.clone(),
                        predicate: Some("rdf://type".into()),
                        target: "failure://Doc".into(),
                    },
                    Link {
                        source: base.clone(),
                        predicate: Some("failure://file".into()),
                        target: "literal:string:original".into(),
                    },
                ],
                LinkStatus::Shared,
                None,
                &ctx,
            )
            .await
            .unwrap();
        }
        let query = LinkQuery {
            source: Some(base.clone()),
            ..Default::default()
        };
        let before = p.get_links(&query).await.unwrap();
        let batch_id = if caller_batch {
            Some(p.create_batch().await)
        } else {
            None
        };
        let result = match operation {
            "create" | "collection_create" => instances::create(
                &mut p,
                &ctx,
                InstanceCreate {
                    class_name: "failure://Doc".into(),
                    base_uri: Some(base.clone()),
                    batch_id: batch_id.clone(),
                    properties: Some(
                        if operation == "create" {
                            json!({"file": raw})
                        } else {
                            json!({"files": [raw.to_string()]})
                        }
                        .as_object()
                        .unwrap()
                        .clone(),
                    ),
                    ..Default::default()
                },
            )
            .await
            .map(|_| ()),
            "setter" => instances::update(
                &mut p,
                &ctx,
                InstanceUpdate {
                    class_name: "failure://Doc".into(),
                    base_uri: base.clone(),
                    batch_id: batch_id.clone(),
                    properties: json!({"file": raw}).as_object().unwrap().clone(),
                },
            )
            .await
            .map(|_| ()),
            "adder" => instances::add_to_collection(
                &mut p,
                &ctx,
                InstanceAddToCollection {
                    class_name: "failure://Doc".into(),
                    base_uri: base.clone(),
                    batch_id: batch_id.clone(),
                    collection: "files".into(),
                    item_uri: raw.to_string(),
                },
            )
            .await
            .map(|_| ()),
            _ => unreachable!(),
        };
        let after = p.get_links(&query).await.unwrap();
        assert_eq!(
            after, before,
            "failed {operation} changed committed links: {result:?}"
        );
        if let Some(id) = batch_id {
            assert!(p.has_batch(&id).await, "the caller owns its batch");
            let effective = p.get_links_effective(&query, Some(&id)).await.unwrap();
            assert!(
                effective
                    .iter()
                    .all(|l| !l.link.data.target.contains("cHJpdmF0ZSBjb250ZW50")),
                "raw content staged"
            );
            p.discard_batch(&id).await;
        }
        assert!(
            p.batch_store.read().await.is_empty(),
            "failed write leaked its batch"
        );
        match result.unwrap_err() {
            InstanceError::Failed { error, .. } => {
                let expected = if throwing {
                    "expression writer refused content"
                } else {
                    "Language not found"
                };
                assert!(format!("{error:#}").contains(expected), "{error:#}");
            }
            error => panic!("expected expression write failure, got {error:?}"),
        }
    }
}

macro_rules! regression {
    ($name:ident, $throwing:expr, $operation:literal) => {
        #[tokio::test]
        async fn $name() {
            refuses_expression_write($throwing, $operation).await;
        }
    };
}

regression!(
    mount_unavailable_create_refuses_raw_content,
    false,
    "create"
);
regression!(mount_unavailable_setter_preserves_property, false, "setter");
regression!(
    mount_unavailable_collection_create_refuses_raw_content,
    false,
    "collection_create"
);
regression!(mount_unavailable_adder_refuses_raw_content, false, "adder");
regression!(mount_throwing_create_refuses_raw_content, true, "create");
regression!(mount_throwing_setter_preserves_property, true, "setter");
regression!(
    mount_throwing_collection_create_refuses_raw_content,
    true,
    "collection_create"
);
regression!(mount_throwing_adder_refuses_raw_content, true, "adder");
