//! `data.exportPrepare` and `data.exportChunk` stay inside the perspectives the caller's token
//! may read: an app with READ on one perspective exports that one, never the rest of its
//! agent's, and cannot read an export a wider session prepared.

use base64::{engine::general_purpose::STANDARD, Engine};
use serde_json::{json, Value};

use super::multi_user::{expect_code, Executor, RegisteredPerspective, Session};
use crate::agent::capabilities::{perspective_query_capability, AuthInfo, ListenerReach};
use crate::hosting::transfer;
use crate::types::RequestContext;

fn app_reading(pointers: Vec<String>) -> Session {
    let token = crate::test_utils::granted_token(AuthInfo {
        app_name: "export-scope-test".to_string(),
        app_desc: "reads some perspectives".to_string(),
        capabilities: Some(vec![perspective_query_capability(pointers)]),
        ..Default::default()
    });
    std::sync::Arc::new(
        RequestContext::open(&token, &None, ListenerReach::Network).expect("the token opens"),
    )
}

/// Reads the whole prepared export and answers the perspective uuids the file holds.
async fn read_export(executor: &Executor, prepared: &Value, session: &Session) -> Vec<String> {
    let id = prepared["exportId"].as_str().unwrap();
    let mut bytes = Vec::new();
    for index in 0..prepared["chunks"].as_u64().unwrap() {
        let chunk = executor
            .call(
                "data.exportChunk",
                json!({ "exportId": id, "index": index }),
                session,
            )
            .await
            .expect("a chunk");
        bytes.extend(STANDARD.decode(chunk["data"].as_str().unwrap()).unwrap());
    }
    let file = transfer::decode(&bytes, transfer::MAX_IMPORT_BYTES).expect("the export decodes");
    file.perspectives.iter().map(|p| p.uuid.clone()).collect()
}

#[tokio::test]
async fn an_app_with_read_on_one_perspective_exports_only_that_one() {
    let executor = Executor::start().await;
    let a = RegisteredPerspective::private(None);
    let b = RegisteredPerspective::private(None);
    let reads_a = app_reading(vec![a.uuid.clone()]);

    // Naming a perspective the token does not cover is refused as not yours.
    expect_code(
        executor
            .call(
                "data.exportPrepare",
                json!({ "perspectives": [b.uuid] }),
                &reads_a,
            )
            .await,
        404,
        "export of B by a token that reads A",
    );

    // The default (all) narrows to what the token reads.
    let prepared = executor
        .call("data.exportPrepare", json!({}), &reads_a)
        .await
        .expect("export of A");
    assert_eq!(
        read_export(&executor, &prepared, &reads_a).await,
        vec![a.uuid.clone()]
    );

    // An export a wider session prepared is not readable through the narrower token.
    let operator = executor.admin();
    let wide = executor
        .call("data.exportPrepare", json!({}), &operator)
        .await
        .expect("the operator's export");
    expect_code(
        executor
            .call(
                "data.exportChunk",
                json!({ "exportId": wide["exportId"], "index": 0 }),
                &reads_a,
            )
            .await,
        404,
        "a narrower token reading a wider export",
    );
    let everything = read_export(&executor, &wide, &operator).await;
    assert!(everything.contains(&a.uuid) && everything.contains(&b.uuid));
}

#[tokio::test]
async fn an_export_stops_reading_links_once_it_is_over_the_size_limit() {
    use crate::hosting::export::{export_owned, ExportError};
    use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus};

    // A named owner: an export reads the owner's view, and a `Local` link is in the private
    // store of the agent that wrote it.
    let owner = "did:key:zExportSizeOwner";
    let p = RegisteredPerspective::private(Some(vec![owner.to_string()]));
    let store = crate::perspectives::get_perspective(&p.uuid)
        .expect("registered")
        .sparql_store
        .view_for(owner);
    let mut one = 0u64;
    for n in 0..10 {
        let link = LinkExpression {
            author: "did:key:zAuthor".into(),
            timestamp: format!("2026-01-02T03:04:{:02}.000Z", n),
            data: Link {
                source: "ad4m://self".into(),
                predicate: Some("sioc://likes".into()),
                target: format!("literal://string:{n:04}"),
            },
            proof: ExpressionProof {
                key: "did:key:zAuthor#key".into(),
                signature: "sig".into(),
                anchor: None,
            },
            status: Some(LinkStatus::Local),
        };
        // A link's charge: its JSON line and three record slots (`ExportBuild`).
        one = serde_json::to_vec(&link).unwrap().len() as u64
            + 1
            + 3 * std::mem::size_of::<LinkExpression>() as u64;
        store.add_link(&link).expect("stored");
    }
    let only = vec![p.uuid.clone()];
    let export = |max| {
        export_owned(
            Some(owner),
            Some(&only),
            None,
            "did:key:zE",
            None,
            "did:key:zD",
            "2026-01-02T00:00:00Z".into(),
            max,
        )
    };

    // A limit of 0 refuses the perspective's entry, and names what the entry costs.
    let entry = match export(0).await {
        Err(ExportError::TooLarge { bytes, .. }) => bytes,
        other => panic!("expected TooLarge, got {other:?}"),
    };
    let whole = export(entry + one * 10).await.expect("at the limit");
    assert_eq!(whole.perspectives[0].links.len(), 10);

    // Room for two links: the read breaks at the third, not after all ten.
    match export(entry + one * 2 + 10).await {
        Err(ExportError::TooLarge { bytes, max }) => {
            assert_eq!(max, entry + one * 2 + 10);
            assert_eq!(bytes, entry + one * 3, "stopped at the third link");
        }
        other => panic!("expected TooLarge, got {other:?}"),
    }
}

/// An import writes a `Local` link as the owner it imports for: the owner reads it from its
/// private store, and another agent does not.
#[tokio::test]
async fn an_import_writes_a_local_link_to_the_owners_private_store() {
    use crate::hosting::export::{import_into, ExportBuild, LivePerspectives};
    use crate::types::{
        DecoratedLinkExpression, ExpressionProof, Link, LinkExpression, LinkStatus,
    };

    let _executor = Executor::start().await;
    let owner = "did:key:zImportOwner";
    let link = LinkExpression {
        author: "did:key:zAuthor".into(),
        timestamp: "2026-01-02T03:04:05.000Z".into(),
        data: Link {
            source: "ad4m://self".into(),
            predicate: Some("sioc://likes".into()),
            target: "literal://string:imported".into(),
        },
        proof: ExpressionProof {
            key: "did:key:zAuthor#key".into(),
            signature: "sig".into(),
            anchor: None,
        },
        status: Some(LinkStatus::Local),
    };
    let mut build = ExportBuild::new(u64::MAX);
    build.perspective("p1", Some("notes".into()), None).unwrap();
    build
        .link(&DecoratedLinkExpression::from((
            link.clone(),
            LinkStatus::Local,
        )))
        .unwrap();
    let file = build.finish(
        "did:key:zE",
        None,
        "did:key:zD",
        "2026-01-02T00:00:00Z".into(),
    );

    let mut sink = LivePerspectives {
        owner: Some(owner.to_string()),
    };
    let report = import_into(&mut sink, &file).await.expect("imported");
    let (_, uuid) = &report.perspectives[0];
    let store = crate::perspectives::get_perspective(uuid)
        .expect("made")
        .sparql_store
        .clone();
    let targets = |view: crate::perspectives::sparql_store::SparqlStore| {
        let mut found = Vec::new();
        view.with_unadmitted()
            .for_each_matched_link(
                &crate::perspectives::sparql_store::EvalStop::none(),
                None,
                None,
                None,
                None,
                None,
                |l| {
                    found.push(l.data.target.clone());
                    std::ops::ControlFlow::Continue(())
                },
            )
            .unwrap();
        found
    };
    let (owners, others, shared) = (
        targets(store.view_for(owner)),
        targets(store.view_for("did:key:zSomeoneElse")),
        targets(store.shared_only()),
    );
    // Before the checks: the perspective list is global to the test process.
    crate::perspectives::remove_perspective(uuid).await;
    assert_eq!(owners, vec![link.data.target.clone()]);
    assert!(others.is_empty());
    assert!(shared.is_empty());
}
