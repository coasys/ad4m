//! The `status` a link op names decides whether the link reaches the neighbourhood. A
//! write must land with the status it asked for, and a value that is neither `shared`
//! nor `local` must be refused (400) before anything is written: silently storing it
//! as Local kept the link on one executor with no error.

use serde_json::{json, Value};

use crate::api::tests::support::{admin_ctx, registered_perspective};
use crate::api::ws_handler::build_handler_map;
use crate::types::{LinkQuery, LinkStatus};

async fn add(uuid: &str, source: &str, status: Option<&str>) -> Result<Value, (u16, String)> {
    let mut op = json!({
        "op": "addLink",
        "link": { "source": source, "predicate": "status://p", "target": "status://t" },
    });
    if let Some(status) = status {
        op["status"] = json!(status);
    }
    build_handler_map()
        .dispatch(
            "perspective.mutate",
            json!({ "uuid": uuid, "ops": [op] }),
            admin_ctx(),
        )
        .await
        .map_err(|e| (e.code, e.message))
}

/// The status of every stored link whose source is `source`, as the caller of [`add`] sees it.
async fn stored_statuses(uuid: &str, source: &str) -> Vec<Option<LinkStatus>> {
    let perspective = crate::perspectives::get_perspective(uuid)
        .expect("registered perspective")
        .for_caller(&admin_ctx().acts_as());
    perspective
        .get_links(&LinkQuery {
            source: Some(source.to_string()),
            ..Default::default()
        })
        .await
        .expect("get_links")
        .into_iter()
        .map(|l| l.status)
        .collect()
}

#[tokio::test]
async fn a_write_lands_with_the_status_it_names_and_shared_without_one() {
    let p = registered_perspective(&[]).await;

    for (i, (status, stored)) in [
        (None, LinkStatus::Shared),
        (Some("shared"), LinkStatus::Shared),
        (Some("SHARED"), LinkStatus::Shared),
        (Some("local"), LinkStatus::Local),
        (Some("LOCAL"), LinkStatus::Local),
    ]
    .into_iter()
    .enumerate()
    {
        let source = format!("status://known/{i}");
        let added = add(&p.0, &source, status)
            .await
            .unwrap_or_else(|e| panic!("addLink with {status:?}: {e:?}"));
        assert_eq!(added["links"][0]["status"], json!(stored), "{status:?}");
        assert_eq!(
            stored_statuses(&p.0, &source).await,
            vec![Some(stored)],
            "{status:?}"
        );
    }
}

#[tokio::test]
async fn a_write_with_an_unknown_status_is_refused_and_writes_nothing() {
    let p = registered_perspective(&[]).await;
    let source = "status://typo";

    for status in ["sharde", "", " shared", "private", "LOCALL"] {
        let (code, message) = add(&p.0, source, Some(status))
            .await
            .expect_err(&format!("status {status:?} must be refused"));
        assert_eq!(code, 400, "{status:?}: {message}");
        assert!(message.contains(status), "{status:?}: {message}");
        assert!(
            message.contains("shared") && message.contains("local"),
            "{status:?} names the accepted values: {message}"
        );
        assert!(
            stored_statuses(&p.0, source).await.is_empty(),
            "{status:?} wrote a link"
        );
    }
}
