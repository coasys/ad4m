//! What expressions a bot reads: those a link of a space in its grant names, through
//! `perspective.getLinkedExpression`, and no other.

use std::sync::Arc;

use ad4m_identity_core::BotScope;
use serde_json::{json, Value};

use crate::agent::capabilities::{
    get_user_default_capabilities, perspective_query_capability, EXPRESSION_READ_CAPABILITY,
};
use crate::agent::AgentContext;
use crate::api::ws_handler::{build_handler_map, WsRpcError};
use crate::identity::bot_key::{BotKey, BotKeyError};
use crate::identity::verdict::KeyVerdict;
use crate::perspectives::{add_perspective, get_perspective, remove_perspective};
use crate::types::{
    Link, LinkExpression, LinkQuery, LinkStatus, PerspectiveHandle, RequestContext,
};

/// A bot with `read` on `space`, a perspective its agent owns and that names `linked`.
struct Setup {
    bot: String,
    space: String,
    /// Another perspective the bot owns, not in its grant. It names `elsewhere`.
    other: String,
}

/// Named by a link of the space, as its target.
const LINKED: &str = "linked";
/// Named by a link of the space, as its source.
const SUBJECT: &str = "subject";
/// Named only by a link of the perspective outside the grant.
const ELSEWHERE: &str = "elsewhere";
/// Named only by a link of the space whose signature does not hold.
const FORGED: &str = "forged";

/// The URL of the literal expression whose data is `data`.
fn url(data: &str) -> String {
    let expression = json!({
        "author": "did:key:alice",
        "timestamp": "2026-10-30T00:00:00.000Z",
        "data": data,
        "proof": { "key": "#key", "signature": "00" },
    });
    format!(
        "literal:json:{}",
        urlencoding::encode(&expression.to_string())
    )
}

impl Setup {
    async fn new() -> Setup {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::db::Ad4mDb::init_global_instance(":memory:").unwrap();
        let bot = format!("did:key:bot-{}", uuid::Uuid::new_v4().simple());
        let space = perspective_of(&bot).await;
        let other = perspective_of(&bot).await;
        link(&space, &url(SUBJECT), &url(LINKED)).await;
        link(&other, "test://about", &url(ELSEWHERE)).await;
        forged_link(&space, &url(FORGED)).await;

        crate::bots::remember(crate::db::BotRow {
            did: bot.clone(),
            username: "bot-expressions@bots.ad4m".to_string(),
            name: "reader".to_string(),
            owner: "expression-scid".to_string(),
            offer_id: "expression-offer".to_string(),
            created_at: 1,
            grant: crate::db::BotGrantRow {
                spaces: vec![space.clone()],
                can: vec!["read".to_string()],
                expires: None,
                state: "active".to_string(),
                version: 1,
                updated_at: 1,
            },
        });
        crate::bots::set_test_key(
            &bot,
            Ok(BotKey {
                key_id: "d2".into(),
                verdict: KeyVerdict::Valid,
                scope: Some(BotScope {
                    can: vec!["read".into()],
                    expires: u64::MAX,
                }),
            }),
        );
        Setup { bot, space, other }
    }

    /// A call by the bot, with a user's default capabilities, through the dispatcher.
    async fn call(&self, method: &str, params: Value) -> Result<Value, WsRpcError> {
        let ctx = RequestContext::user_for_test(&self.bot, get_user_default_capabilities());
        build_handler_map()
            .dispatch(method, params, Arc::new(ctx))
            .await
    }

    async fn read(&self, perspective: &str, url: &str) -> Result<Value, WsRpcError> {
        self.call(
            "perspective.getLinkedExpression",
            json!({ "uuid": perspective, "url": url }),
        )
        .await
    }

    async fn remove(self) {
        crate::bots::set_test_key(&self.bot, Err(BotKeyError::StoreUnavailable));
        remove_perspective(&self.space).await;
        remove_perspective(&self.other).await;
    }
}

async fn perspective_of(owner: &str) -> String {
    let uuid = uuid::Uuid::new_v4().to_string();
    let handle = PerspectiveHandle {
        uuid: uuid.clone(),
        owners: Some(vec![owner.to_string()]),
        ..Default::default()
    };
    add_perspective(handle, None)
        .await
        .expect("a test perspective");
    uuid
}

async fn link(perspective: &str, source: &str, target: &str) {
    get_perspective(perspective)
        .expect("the perspective")
        .add_link(
            Link {
                source: source.to_string(),
                predicate: Some("test://has".to_string()),
                target: target.to_string(),
            },
            LinkStatus::Local,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .expect("a test link");
}

/// A link naming `target` that claims an author who did not sign it.
async fn forged_link(perspective: &str, target: &str) {
    let forged = LinkExpression {
        author: "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".to_string(),
        timestamp: "2026-10-30T00:00:00.000Z".to_string(),
        data: Link {
            source: "test://forged".to_string(),
            predicate: None,
            target: target.to_string(),
        },
        proof: crate::types::ExpressionProof {
            key: "#key".to_string(),
            signature: "00".to_string(),
            anchor: None,
        },
        status: None,
    };
    get_perspective(perspective)
        .expect("the perspective")
        .add_link_expression(forged, LinkStatus::Local, None)
        .await
        .expect("a forged link is stored with its verdict");
}

fn code<T: std::fmt::Debug>(answer: Result<T, WsRpcError>, what: &str) -> (u16, String) {
    let error = answer.expect_err(what);
    (error.code, error.message)
}

#[tokio::test]
async fn a_bot_reads_no_expression_that_none_of_its_spaces_links_to() {
    let setup = Setup::new().await;
    let linked = url(LINKED);

    // The calls that name no space are outside every grant, linked address or not.
    for (method, params) in [
        ("expression.get", json!({ "url": linked })),
        ("expression.getRaw", json!({ "url": linked })),
        ("expression.getMany", json!({ "urls": [linked] })),
        ("expression.interactions", json!({ "url": linked })),
    ] {
        let (status, message) = code(setup.call(method, params).await, method);
        assert_eq!(status, 403, "{method}: {message}");
        assert!(message.starts_with("bot-grant: "), "{method}: {message}");
    }

    // The space holds the forged link, with a verdict that does not count.
    let forged = get_perspective(&setup.space)
        .expect("the space")
        .get_links(&LinkQuery {
            target: Some(url(FORGED)),
            ..Default::default()
        })
        .await
        .expect("the space's links");
    assert_eq!(forged.len(), 1);
    assert!(!forged[0].counts());

    // Through the space: no link that counts names these as its source or target.
    for unnamed in [
        url(ELSEWHERE),
        url(FORGED),
        url("unlinked"),
        "test://has".to_string(),
    ] {
        let (status, message) = code(setup.read(&setup.space, &unnamed).await, &unnamed);
        assert_eq!(status, 404, "{unnamed}: {message}");
        assert!(message.starts_with("No link "), "{unnamed}: {message}");
    }

    // A space outside the grant, though a link of it names the address.
    let outside = setup.read(&setup.other, &url(ELSEWHERE)).await;
    let (status, message) = code(outside, "another space");
    assert_eq!(status, 403, "{message}");
    assert!(message.starts_with("bot-grant: "), "{message}");

    // An app that may query a perspective but not read expressions gets none through it.
    let owner = "did:key:app-without-expressions";
    let apps = perspective_of(owner).await;
    link(&apps, &url(SUBJECT), &linked).await;
    let query = perspective_query_capability(vec!["*".to_string()]);
    let map = build_handler_map();
    let app_reads = |capabilities| {
        map.dispatch(
            "perspective.getLinkedExpression",
            json!({ "uuid": apps, "url": linked }),
            Arc::new(RequestContext::user_for_test(owner, capabilities)),
        )
    };
    let refused = app_reads(vec![query.clone()]).await;
    let answered = app_reads(vec![query, EXPRESSION_READ_CAPABILITY.clone()]).await;
    remove_perspective(&apps).await;
    setup.remove().await;
    let (status, message) = code(refused, "no expression capability");
    assert_eq!(status, 403, "{message}");
    answered.expect("the same app with the expression capability");
}

#[tokio::test]
async fn a_bot_reads_an_expression_its_space_links_to() {
    let setup = Setup::new().await;
    let target = setup.read(&setup.space, &url(LINKED)).await;
    let source = setup.read(&setup.space, &url(SUBJECT)).await;
    setup.remove().await;
    assert_eq!(
        target.expect("a link's target")["data"],
        json!("\"linked\"")
    );
    assert_eq!(
        source.expect("a link's source")["data"],
        json!("\"subject\"")
    );
}
