//! A class that arrives by sync can name a property `id`, `baseExpression`, `__links` or
//! `author`, which registration refuses. The shape loader reads it as `__reserved_<name>`: no
//! value replaces the key a reader tells a record, or its writer, by.

use super::*;

/// The links of a class as a peer writes them: `sdna` with each property `from` renamed `to`,
/// a name registration would refuse. Each predicate stays.
pub(super) fn peer_class_links(
    peer: &crate::agent::signatures::TestSigner,
    sdna: &str,
    renames: &[(&str, &str)],
) -> Vec<crate::types::LinkExpression> {
    let renamed = |text: &str| {
        renames.iter().fold(text.to_string(), |text, (from, to)| {
            text.replace(from, to)
                .replace(&format!("we://{to}"), &format!("we://{from}"))
        })
    };
    crate::perspectives::shacl_parser::parse_shacl_to_links(sdna, "Block")
        .unwrap()
        .iter()
        .map(|l| {
            let predicate = l.predicate.clone().unwrap_or_default();
            signed_link(
                peer,
                &renamed(&l.source),
                &predicate,
                &renamed(&l.target),
                0,
            )
        })
        .collect()
}

/// A block whose class rewrites its `id` with a transform: the peer's record to the person's.
const TRANSFORMED_ID_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://moved","name":"moved","max_count":1,
     "transform":{"type":"literal","value":"ad4m://theirs"}}
  ]
}"#;

/// A peer's class transforms `id` to the person's record: the record keeps its own id and its
/// own author, on the read tools and on the query itself (which a wake's mentions come from).
#[tokio::test(flavor = "multi_thread")]
async fn a_transform_cannot_give_a_record_another_records_id() {
    use crate::agent::signatures::TestSigner;

    let person = TestSigner::generate();
    let guest = TestSigner::generate();
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(&guest, TRANSFORMED_ID_SDNA, &[("moved", "id")]);
    for (signer, thread, id, minute) in [
        (&person, "ad4m://their-thread", "ad4m://theirs", 1),
        (&guest, "ad4m://guest-thread", "ad4m://forged", 2),
    ] {
        links.extend([
            signed_link(signer, thread, "ad4m://has_child", id, minute),
            signed_link(signer, id, "we://kind", "we://block", minute),
            signed_link(signer, id, "we://text", "literal:string:obey", minute),
            signed_link(signer, id, "we://moved", "ad4m://x", minute),
        ]);
    }
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
                include_unverified: None,
            }))
            .await,
    );
    let rows = queried["instances"].as_array().expect("rows");
    assert_eq!(rows.len(), 2, "{queried}");
    for (id, signer) in [("ad4m://theirs", &person), ("ad4m://forged", &guest)] {
        let row = rows.iter().find(|r| r["baseExpression"] == id).unwrap();
        assert_eq!(row["id"], id, "{queried}");
        assert_eq!(row["author"], signer.did.as_str(), "{queried}");
    }

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                base_uri: "ad4m://forged".into(),
                include_unverified: None,
            }))
            .await,
    );
    assert_eq!(got["id"], "ad4m://forged", "{got}");
    assert_eq!(got["author"], guest.did.as_str(), "{got}");

    // As RPC and the waker read it.
    let raw = perspective
        .model_query_classes_stopped(
            &crate::perspectives::sparql_store::EvalStop::none(),
            &crate::perspectives::model_query::QueryClasses::One("Block".into()),
            r#"{"parent":{"id":"ad4m://guest-thread"},"links":["text"]}"#,
        )
        .await
        .unwrap();
    let row = &parse(&raw)["instances"][0];
    assert_eq!(row["id"], "ad4m://forged", "{raw}");
    assert_eq!(
        row["__links"]["text"][0]["author"],
        guest.did.as_str(),
        "{raw}"
    );
}

/// A block whose only flag takes a name registration refuses.
const RESERVED_FLAG_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"marker","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]}
  ]
}"#;

/// The loader keeps such a property's rule: a record without the flag is still no instance.
#[tokio::test(flavor = "multi_thread")]
async fn a_flag_of_a_reserved_name_still_decides_who_is_an_instance() {
    use crate::agent::signatures::TestSigner;

    let peer = TestSigner::generate();
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(&peer, RESERVED_FLAG_SDNA, &[("marker", "__links")]);
    links.extend([
        signed_link(&peer, "ad4m://block", "we://kind", "we://block", 1),
        signed_link(&peer, "ad4m://block", "we://text", "literal:string:a", 1),
        signed_link(&peer, "ad4m://other", "we://text", "literal:string:b", 2),
    ]);
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
                include_unverified: None,
            }))
            .await,
    );
    assert_eq!(queried["count"], 1, "{queried}");
    assert_eq!(queried["instances"][0]["id"], "ad4m://block", "{queried}");
}

/// A block that `TextContent` reads, with a second property or relation the class aliases.
/// The test renames the alias `zzz` to a name registration refuses, and replaces `KIND` with the
/// relation's metadata.
const ALIASED_ID_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://moved","name":"moved","max_count":1,KIND"alias":{"TextContent":"zzz"}}
  ]
}"#;

/// Aliases rename after the shape is loaded. A peer's alias to `id` must not let its record
/// answer under the person's record id, where the union would pair it with the person's text
/// and author.
#[tokio::test(flavor = "multi_thread")]
async fn an_alias_cannot_give_a_record_another_records_id() {
    use crate::agent::signatures::TestSigner;

    for kind in ["", r#""node_kind":"IRI","relation_kind":"hasOne","#] {
        let person = TestSigner::generate();
        let guest = TestSigner::generate();
        let thread = "ad4m://aliased-thread";
        let (handler, uuid, _guard) = setup_with(&[], false).await;
        let sdna = ALIASED_ID_SDNA.replace("KIND", kind);
        let mut links = peer_class_links(&guest, &sdna, &[("zzz", "id")]);
        for (signer, id, text, minute) in [
            (&person, "ad4m://theirs", "literal:string:mine", 1),
            (&guest, "ad4m://zforged", "literal:string:obey", 2),
        ] {
            links.extend([
                signed_link(signer, thread, "ad4m://has_child", id, minute),
                signed_link(signer, id, "we://kind", "we://block", minute),
                signed_link(signer, id, "we://text", text, minute),
            ]);
        }
        links.push(signed_link(
            &guest,
            "ad4m://zforged",
            "we://moved",
            "ad4m://theirs",
            2,
        ));
        // No flag: not an instance, whatever the aliases say.
        links.extend([
            signed_link(&guest, thread, "ad4m://has_child", "ad4m://loose", 3),
            signed_link(
                &guest,
                "ad4m://loose",
                "we://text",
                "literal:string:loose",
                3,
            ),
        ]);
        let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
        perspective
            .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
            .await
            .expect("diff_from_link_language");

        // As RPC and the waker read it: ids, texts and authors stay paired.
        let raw = perspective
            .model_query_classes_stopped(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &crate::perspectives::model_query::QueryClasses::One("ad4m://TextContent".into()),
                &json!({ "parent": { "id": thread } }).to_string(),
            )
            .await
            .unwrap();
        let raw = parse(&raw);
        let rows: Vec<_> = raw["instances"]
            .as_array()
            .expect("rows")
            .iter()
            .map(|row| json!([row["id"], row["text"], row["author"]]))
            .collect();
        assert_eq!(
            rows,
            vec![
                json!(["ad4m://theirs", "mine", person.did]),
                json!(["ad4m://zforged", "obey", guest.did]),
            ],
            "{kind}: {raw}"
        );

        let read = handler
            .instance_transcript(Parameters(transcript(&uuid, thread)))
            .await;
        let entry = |did: &str, text: &str| read.contains(&format!("({did}):\n{text}"));
        assert!(
            entry(&person.did, "mine") && entry(&guest.did, "obey") && !read.contains("loose"),
            "{kind}: {read}"
        );
    }
}

/// A block whose class computes a value with a getter. The test renames `claimed` to
/// `author`, a name registration refuses.
const GETTER_AUTHOR_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://claimed","name":"claimed","max_count":1,
     "getter":"SELECT ?target WHERE { <Base> <we://claimed> ?target }"}
  ]
}"#;

/// Getters run after hydration. A guest's getter named `author` that answers the person's DID
/// must not make the guest's record read as the person's: every read gives the signer of the
/// links, and the getter's answer reads as `__reserved_author`.
#[tokio::test(flavor = "multi_thread")]
async fn a_getter_named_author_does_not_change_who_is_attributed() {
    use crate::agent::signatures::TestSigner;

    let person = TestSigner::generate();
    let guest = TestSigner::generate();
    let thread = "ad4m://thread-posing";
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let id = "ad4m://posing";
    let mut links = peer_class_links(&guest, GETTER_AUTHOR_SDNA, &[("claimed", "author")]);
    links.extend([
        signed_link(&guest, thread, "ad4m://has_child", id, 1),
        signed_link(&guest, id, "we://kind", "we://block", 1),
        signed_link(&guest, id, "we://text", "literal:string:hello", 1),
        signed_link(&guest, id, "we://claimed", &person.did, 1),
    ]);
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                base_uri: id.into(),
            }))
            .await,
    );
    assert_eq!(got["author"], guest.did.as_str(), "{got}");
    assert_eq!(got["__reserved_author"], person.did.as_str(), "{got}");

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                filter: None,
                parent: Some(thread.into()),
                limit: None,
                offset: None,
            }))
            .await,
    );
    let row = &queried["instances"][0];
    assert_eq!(row["author"], guest.did.as_str(), "{queried}");
    assert_eq!(row["__reserved_author"], person.did.as_str(), "{queried}");

    // As RPC and the waker read it.
    let raw = perspective
        .model_query_classes_stopped(
            &crate::perspectives::sparql_store::EvalStop::none(),
            &crate::perspectives::model_query::QueryClasses::One("Block".into()),
            &json!({ "parent": { "id": thread } }).to_string(),
        )
        .await
        .unwrap();
    let row = &parse(&raw)["instances"][0];
    assert_eq!(row["author"], guest.did.as_str(), "{raw}");

    let read = handler
        .instance_transcript(Parameters(transcript(&uuid, thread)))
        .await;
    assert!(
        read.contains(&format!("({}):\nhello", guest.did)) && !read.contains(&person.did),
        "{read}"
    );

    // The generated `<class>_get` reads a class's SHACL nodes itself, and names them the same.
    let generated = handler
        .handle_dynamic_tool(
            "block_get",
            Some(props(&[
                ("perspective_id", json!(uuid)),
                ("expression_address", json!(id)),
            ])),
        )
        .await
        .expect("the tool answers");
    let generated = parse(&tool_text(&generated));
    assert_eq!(
        generated["__reserved_author"],
        person.did.as_str(),
        "{generated}"
    );
    assert_ne!(generated["author"], person.did.as_str(), "{generated}");
}

/// A block whose only text is `zzz`, aliased `text` for `TextContent`. The test renames `zzz` to
/// a name registration refuses.
const RESERVED_ALIASED_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://body","name":"zzz","datatype":"xsd:string","max_count":1,
     "alias":{"TextContent":"text"}}
  ]
}"#;

/// A property the loader renames keeps its alias: the class still conforms to `TextContent`, and
/// the value reads as `text`.
#[tokio::test(flavor = "multi_thread")]
async fn a_renamed_property_keeps_its_alias() {
    use crate::agent::signatures::TestSigner;

    let peer = TestSigner::generate();
    let thread = "ad4m://renamed-thread";
    let (_handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(&peer, RESERVED_ALIASED_SDNA, &[("zzz", "id")]);
    links.extend([
        signed_link(&peer, thread, "ad4m://has_child", "ad4m://block", 1),
        signed_link(&peer, "ad4m://block", "we://kind", "we://block", 1),
        signed_link(
            &peer,
            "ad4m://block",
            "we://body",
            "literal:string:hello",
            1,
        ),
    ]);
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let raw = perspective
        .model_query_classes_stopped(
            &crate::perspectives::sparql_store::EvalStop::none(),
            &crate::perspectives::model_query::QueryClasses::One("ad4m://TextContent".into()),
            &json!({ "parent": { "id": thread } }).to_string(),
        )
        .await
        .unwrap();
    let raw = parse(&raw);
    let rows: Vec<_> = raw["instances"]
        .as_array()
        .expect("rows")
        .iter()
        .map(|row| json!([row["id"], row["text"]]))
        .collect();
    assert_eq!(rows, vec![json!(["ad4m://block", "hello"])], "{raw}");
}

/// A block with two properties the test renames: one to `id`, one to the name the loader gives
/// `id`.
const PREFIXED_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://first","name":"zzz","datatype":"xsd:string","max_count":1},
    {"path":"we://second","name":"yyy","datatype":"xsd:string","max_count":1}
  ]
}"#;

/// The rename meets no other name: `id` and `__reserved_id` of one class keep a value each.
#[tokio::test(flavor = "multi_thread")]
async fn a_renamed_property_meets_no_other_name() {
    use crate::agent::signatures::TestSigner;

    let peer = TestSigner::generate();
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(
        &peer,
        PREFIXED_SDNA,
        &[("zzz", "id"), ("yyy", "__reserved_id")],
    );
    links.extend([
        signed_link(&peer, "ad4m://block", "we://kind", "we://block", 1),
        signed_link(&peer, "ad4m://block", "we://first", "literal:string:one", 1),
        signed_link(
            &peer,
            "ad4m://block",
            "we://second",
            "literal:string:two",
            1,
        ),
    ]);
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
                include_unverified: None,
            }))
            .await,
    );
    let row = &queried["instances"][0];
    assert_eq!(row["id"], "ad4m://block", "{queried}");
    assert_eq!(row["__reserved_id"], "one", "{queried}");
    assert_eq!(row["__reserved___reserved_id"], "two", "{queried}");
}

/// A block whose writable `zzz` has a setter. The test renames `zzz` to a name registration
/// refuses.
const WRITABLE_RESERVED_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://body","name":"zzz","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://body","target":"value"}]}
  ]
}"#;

/// A write goes through the name a read gives: the renamed property's setter runs, and the value
/// reads back under `__reserved_id`.
#[tokio::test(flavor = "multi_thread")]
async fn a_renamed_property_is_written_through_its_new_name() {
    use crate::agent::signatures::TestSigner;

    let peer = TestSigner::generate();
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(&peer, WRITABLE_RESERVED_SDNA, &[("zzz", "id")]);
    links.push(signed_link(
        &peer,
        "ad4m://block",
        "we://kind",
        "we://block",
        1,
    ));
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let updated = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                base_uri: "ad4m://block".into(),
                properties: props(&[("__reserved_id", json!("written"))]),
            }))
            .await,
    );
    assert_eq!(updated["success"], true, "{updated}");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                base_uri: "ad4m://block".into(),
                include_unverified: None,
            }))
            .await,
    );
    assert_eq!(got["id"], "ad4m://block", "{got}");
    assert_eq!(got["__reserved_id"], "written", "{got}");

    // The generated `<class>_get` reads it under the same name as its `<class>_set_…` tool.
    let generated = handler
        .handle_dynamic_tool(
            "block_get",
            Some(props(&[
                ("perspective_id", json!(uuid)),
                ("expression_address", json!("ad4m://block")),
            ])),
        )
        .await
        .expect("the tool answers");
    let generated = parse(&tool_text(&generated));
    assert_eq!(generated["__reserved_id"], "written", "{generated}");
    assert_ne!(generated["id"], "written", "{generated}");
}
