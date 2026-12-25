//! A model property declared `resolveLanguage: "literal"` stores a signed expression
//! envelope in the web executor: `expression_create("literal")` signs and encodes
//! without a language runtime, and `get_expression("literal")` decodes — as native
//! does. Every other language address is refused.
#![cfg(target_arch = "wasm32")]

use rust_executor::agent::{AgentContext, AgentService};
use rust_executor::db::Ad4mDb;
use rust_executor::languages::LanguageController;
use rust_executor::perspectives::perspective_instance::PerspectiveInstance;
use rust_executor::types::{Link, LinkQuery, LinkStatus, PerspectiveHandle, PerspectiveState};
use serde_json::json;
use wasm_bindgen_test::wasm_bindgen_test;

/// One scalar `content` property resolved through the literal language.
const DOC_SDNA: &str = r#"{
  "target_class": "t://Doc",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"t://Doc"}
  ],
  "properties": [
    {"path":"t://doc_content","name":"content","datatype":"xsd:string","resolve_language":"literal","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"t://doc_content","target":"value"}]}
  ]
}"#;

/// An unlocked main agent, as `agent.generate` leaves one.
/// `AgentService::init_global_test_instance` is not usable here: it builds a
/// config through `Ad4mConfig::default()`, whose `prepare()` asks the filesystem
/// for a home directory, which wasm32 does not have.
fn test_agent() -> AgentContext {
    let _ = Ad4mDb::init_global_instance(":memory:");
    {
        let config = rust_executor::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        if config.is_none() {
            drop(config);
            rust_executor::config::set_global_config(
                rust_executor::config::Ad4mConfig::unprepared(),
            );
        }
    }
    let _ = rust_executor::wallet::try_init_wallet_backend(std::sync::Arc::new(
        rust_executor::wallet::LocalWallet::new(),
    ));
    AgentService::init_global_instance("test".to_string());
    AgentService::global_instance()
        .lock()
        .expect("agent lock")
        .as_mut()
        .expect("agent service")
        .create_new_keys();
    AgentContext::main_agent()
}

/// A private in-memory perspective, as `perspective.create` leaves one.
fn test_perspective() -> PerspectiveInstance {
    PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: "literal-property".to_string(),
            name: Some("literal".to_string()),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    )
}

fn agent_did() -> String {
    AgentService::global_instance()
        .lock()
        .expect("agent lock")
        .as_ref()
        .and_then(|agent| agent.did.clone())
        .expect("the test agent has a DID")
}

#[wasm_bindgen_test]
async fn a_literal_resolved_property_stores_a_signed_envelope() {
    let doc: serde_json::Value = serde_json::from_str(DOC_SDNA).unwrap();
    assert_eq!(
        doc["constructor_actions"][0],
        json!({"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"t://Doc"})
    );
    let ctx = test_agent();
    let mut perspective = test_perspective();
    perspective
        .register_shape_json(DOC_SDNA, &ctx)
        .await
        .expect("register the shape");

    // `resolve_property_value` is the one call the writes (`instances::create`,
    // `perspective.mutate`) run for each declared property: it reads the
    // property's `ad4m://resolveLanguage` from the stored shape and selects the
    // storage mode — "literal" produces the signed envelope. (`create` itself
    // cannot run on wasm32 yet: it asks `builtin_classes` for the abstract
    // classes, whose scratch-signed SHACL never counts there.)
    let resolved = perspective
        .resolve_property_value("t://Doc", "content", &json!("hello literal"), &ctx)
        .await
        .expect("resolve the content property");
    assert!(
        resolved.starts_with("literal:"),
        "the resolved value is a literal: URL: {resolved}"
    );

    // What a setter writes next: the resolved value as the property link's
    // target.
    perspective
        .add_link(
            Link {
                source: "t://doc/1".to_string(),
                predicate: Some("t://doc_content".to_string()),
                target: resolved,
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .expect("write the content link");

    let links = perspective
        .get_links(&LinkQuery {
            source: Some("t://doc/1".to_string()),
            predicate: Some("t://doc_content".to_string()),
            ..Default::default()
        })
        .await
        .expect("read the content link");
    assert_eq!(links.len(), 1, "one content link: {links:?}");

    // The stored target is the literal URL of a signed expression envelope: the
    // value's provenance (author, timestamp, proof) travels with the value.
    let target = &links[0].data.target;
    let expression_part = target
        .strip_prefix("literal:")
        .unwrap_or_else(|| panic!("the stored value is a literal: URL: {target}"));
    let envelope = LanguageController::global_instance()
        .get_expression("literal", expression_part)
        .await
        .expect("get_expression on literal answers")
        .expect("the envelope decodes");
    assert_eq!(envelope["data"], json!("hello literal"), "{envelope}");
    assert_eq!(envelope["author"], json!(agent_did()), "{envelope}");
    assert!(
        envelope["proof"]["signature"]
            .as_str()
            .is_some_and(|signature| !signature.is_empty()),
        "the envelope is signed: {envelope}"
    );
}

#[wasm_bindgen_test]
async fn expression_create_and_get_expression_refuse_every_language_but_literal() {
    let ctx = test_agent();
    let controller = LanguageController::global_instance();

    let url = controller
        .expression_create("literal", json!("hi"), &ctx)
        .await
        .expect("literal creates without a language runtime");
    let expression_part = url.strip_prefix("literal:").expect("a literal: URL");
    let envelope = controller
        .get_expression("literal", expression_part)
        .await
        .expect("literal decodes")
        .expect("an expression");
    assert_eq!(envelope["data"], json!("hi"), "{envelope}");

    // An unregistered language gets native's answer for a language that is
    // not loaded (`execute_on_language_with_context`): NotFound.
    let refused_create = controller
        .expression_create("note-store", json!("x"), &ctx)
        .await
        .expect_err("an unregistered language is not found");
    assert!(
        refused_create.to_string().contains("Language not found"),
        "{refused_create}"
    );
    let refused_get = controller
        .get_expression("note-store", "expr://1")
        .await
        .expect_err("get_expression is not found too");
    assert!(
        refused_get.to_string().contains("Language not found"),
        "{refused_get}"
    );
}

/// The literal URL of `envelope` (any JSON), as a stored target carries it.
fn literal_part(envelope: &serde_json::Value) -> String {
    rust_executor::languages::literal::literal_encode(envelope)
}

async fn read_literal(part: &str) -> serde_json::Value {
    LanguageController::global_instance()
        .get_expression("literal", part)
        .await
        .expect("literal decodes")
        .expect("an expression")
}

#[wasm_bindgen_test]
async fn a_supplied_literal_signed_by_a_local_key_gets_no_own_exception_and_a_bad_one_reads_invalid(
) {
    let ctx = test_agent();
    let controller = LanguageController::global_instance();
    let url = controller
        .expression_create("literal", json!("genuine"), &ctx)
        .await
        .expect("create");
    let part = url.strip_prefix("literal:").unwrap().to_string();

    // The envelope arrives as a caller-supplied URL: this read did not sign it, so a local
    // key earns no own-write exception. Marked pending — asked about, unanswered — the
    // signer is `cantCheck` under the non-own check (native's `agent::signatures::verify`),
    // which never counts, where the own check the read must not use would admit it.
    rust_executor::identity::cache::global_key_map().note_pending(
        agent_did()
            .strip_prefix("did:key:")
            .expect("a did:key agent"),
    );

    let good = read_literal(&part).await;
    assert_eq!(good["proof"]["valid"], json!(false), "{good}");
    assert_eq!(good["proof"]["invalid"], json!(true), "{good}");
    let envelope: rust_executor::types::Expression<serde_json::Value> =
        serde_json::from_value(good.clone()).expect("envelope");
    assert!(
        rust_executor::agent::signatures::signature_holds(&envelope),
        "the signature itself is genuine"
    );
    let checked = rust_executor::identity::check_signed(&envelope).verdict;
    assert_eq!(
        checked,
        rust_executor::identity::verdict::LinkVerdict::CantCheck,
        "the non-own check holds a pending signer as cantCheck"
    );
    assert_eq!(
        rust_executor::identity::check_signed_own(&envelope, None, None).verdict,
        rust_executor::identity::verdict::LinkVerdict::Valid,
        "the own check would admit a local key — the read does not use it"
    );
    assert!(!checked.counts(), "a cantCheck verdict never counts");

    // Tampered data under the original signature.
    let mut tampered = good.clone();
    tampered["data"] = json!("forged");
    let read = read_literal(&literal_part(&tampered)).await;
    assert_eq!(read["proof"]["valid"], json!(false), "{read}");
    assert_eq!(read["proof"]["invalid"], json!(true), "{read}");

    // A caller-supplied proof.valid: true never survives; a wrong signature reads invalid.
    let mut forged = good.clone();
    forged["proof"]["signature"] = json!("00".repeat(64));
    forged["proof"]["valid"] = json!(true);
    forged["proof"]["invalid"] = json!(false);
    let read = read_literal(&literal_part(&forged)).await;
    assert_eq!(read["proof"]["valid"], json!(false), "{read}");
    assert_eq!(read["proof"]["invalid"], json!(true), "{read}");

    // A forged envelope claiming valid with a non-hex signature.
    let mut garbage = good.clone();
    garbage["proof"]["signature"] = json!("not-hex");
    garbage["proof"]["valid"] = json!(true);
    let read = read_literal(&literal_part(&garbage)).await;
    assert_eq!(read["proof"]["valid"], json!(false), "{read}");

    // An empty signature is unsigned, so it reads invalid too.
    let mut unsigned = good.clone();
    unsigned["proof"]["signature"] = json!("");
    unsigned["proof"]["valid"] = json!(true);
    let read = read_literal(&literal_part(&unsigned)).await;
    assert_eq!(read["proof"]["valid"], json!(false), "{read}");
    assert_eq!(read["proof"]["invalid"], json!(true), "{read}");
}

/// A genuine signature by a key this executor does not own, with no key log: `cantCheck`.
/// The literal's proof flag admits `Valid` only; `counts()` is `Valid`-only too, so a
/// `cantCheck` link never reaches the flag through either cut.
#[wasm_bindgen_test]
async fn a_supplied_literal_from_a_nonlocal_author_with_an_unknown_log_reads_not_valid() {
    let ctx = test_agent();
    let url = LanguageController::global_instance()
        .expression_create("literal", json!("foreign"), &ctx)
        .await
        .expect("create");
    let part = url.strip_prefix("literal:").unwrap().to_string();
    let old_did = agent_did();
    // New keys: the signer of the envelope is now a stranger to this executor.
    let _ = test_agent();
    AgentService::global_instance()
        .lock()
        .expect("agent lock")
        .as_mut()
        .expect("agent service")
        .create_new_keys();
    assert_ne!(
        agent_did(),
        old_did,
        "the author is no longer a local agent"
    );
    // The signer was asked about and left unanswered: pending, its genuine signature is
    // `cantCheck`, never `valid` — a stranger the map never heard of would count `Valid`.
    rust_executor::identity::cache::global_key_map()
        .note_pending(old_did.strip_prefix("did:key:").expect("a did:key author"));
    let read = read_literal(&part).await;
    let envelope: rust_executor::types::Expression<serde_json::Value> =
        serde_json::from_value(read.clone()).expect("envelope");
    assert!(rust_executor::agent::signatures::signature_holds(&envelope));
    let checked = rust_executor::identity::check_signed(&envelope).verdict;
    assert_eq!(
        checked,
        rust_executor::identity::verdict::LinkVerdict::CantCheck
    );
    assert!(!checked.counts(), "a cantCheck verdict never counts");
    assert_eq!(read["proof"]["valid"], json!(false), "{read}");
    assert_eq!(read["proof"]["invalid"], json!(true), "{read}");
}
