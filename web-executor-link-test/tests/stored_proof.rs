//! `get_expression` on a registered language recomputes the answer's proof
//! flags through the real resolver — native `verify_expression_proof`: the
//! signer's log is prepared into the key map (`identityKeyOwner`/`identityLog`
//! through the agent language), then `check_signed` judges it. A revoked
//! signer's real signature reads `invalid` — `signature_holds` alone would
//! keep reading it `valid`; a listed standing signer reads `valid`; a key no
//! log lists (`NoLog`) reads `valid` unanchored and `invalid` anchored, as
//! native.
#![cfg(target_arch = "wasm32")]

mod verdict_support;

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use rust_executor::language_host::{register_language_exports, register_language_host};
use rust_executor::languages::LanguageController;
use rust_executor::web::boot::boot;
use serde_json::{json, Value};
use verdict_support::*;
use wasm_bindgen_test::wasm_bindgen_test;

/// The language whose `expressionGet` answers the stored expressions.
const STORED: &str = "QmWebStoredProofLanguage";

fn flags(expression: &Value) -> (bool, bool) {
    (
        expression["proof"]["valid"].as_bool().unwrap_or(false),
        expression["proof"]["invalid"].as_bool().unwrap_or(false),
    )
}

#[wasm_bindgen_test]
async fn a_stored_proof_is_judged_through_the_resolver() {
    let answers: Answers = Rc::new(RefCell::new(HashMap::new()));
    register_language_host(serve_answers(answers.clone())).expect("a host call");
    register_language_exports(
        AGENT_LANGUAGE,
        vec!["identityKeyOwner".into(), "identityLog".into()],
    )
    .expect("the agent language's identity exports dispatch");
    register_language_exports(STORED, vec!["expressionGet".into()])
        .expect("the stored language registers");

    // The store key the seed trusts for `coasys:head` signatures.
    let store = key(50);
    let config = json!({
        "seed": {
            "agentLanguage": AGENT_LANGUAGE,
            "identityStore": {
                "url": "https://identity-store.test",
                "keys": [multikey(&store)],
            },
        },
    });
    boot(&config.to_string()).expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;

    // A device key its log revokes at seq 1: an expression anchored at the
    // revoke is `invalid` — the assertion that fails when the read checks the
    // signature only.
    let revoked = kel(&store, 20, 71, true);
    let revoked_key = key(71);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&revoked_key)),
        Answer::Json(key_index_entry(&revoked, "d1", 0, Some(1))),
    );
    answers.borrow_mut().insert(
        format!("identityLog:{}", revoked.did),
        Answer::Json(log_page(&revoked)),
    );
    answers.borrow_mut().insert(
        "expressionGet:stored://revoked".to_string(),
        Answer::Json(foreign_link(&revoked_key, "stored-revoked", Some(1))),
    );

    // A listed standing signer stays `valid` — the recompute keeps a good
    // proof, it does not read every answer down.
    let listed = kel(&store, 10, 70, false);
    let listed_key = key(70);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&listed_key)),
        Answer::Json(key_index_entry(&listed, "d1", 0, None)),
    );
    answers.borrow_mut().insert(
        format!("identityLog:{}", listed.did),
        Answer::Json(log_page(&listed)),
    );
    answers.borrow_mut().insert(
        "expressionGet:stored://listed".to_string(),
        Answer::Json(foreign_link(&listed_key, "stored-listed", Some(0))),
    );

    // And a key no log lists is `NoLog`: `valid` unanchored.
    let gone = key(60);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&gone)),
        Answer::Json(Value::Null),
    );
    answers.borrow_mut().insert(
        "expressionGet:stored://nolog".to_string(),
        Answer::Json(foreign_link(&gone, "stored-nolog", None)),
    );

    let controller = LanguageController::global_instance();

    let expression = controller
        .get_expression(STORED, "stored://revoked")
        .await
        .expect("the language answers")
        .expect("the stored expression");
    assert_eq!(
        flags(&expression),
        (false, true),
        "a revoked signer's stored expression reads invalid: {expression}"
    );

    let expression = controller
        .get_expression(STORED, "stored://listed")
        .await
        .expect("the language answers")
        .expect("the stored expression");
    assert_eq!(
        flags(&expression),
        (true, false),
        "a standing signer's stored expression stays valid: {expression}"
    );

    let expression = controller
        .get_expression(STORED, "stored://nolog")
        .await
        .expect("the language answers")
        .expect("the stored expression");
    assert_eq!(
        flags(&expression),
        (true, false),
        "an unanchored expression by a key no log lists stays valid: {expression}"
    );

    // The flags a stale answer carried never survive the recompute either.
    let mut stale = foreign_link(&revoked_key, "stored-stale", Some(1));
    stale["proof"]["valid"] = json!(true);
    stale["proof"]["invalid"] = json!(false);
    answers.borrow_mut().insert(
        "expressionGet:stored://stale".to_string(),
        Answer::Json(stale),
    );
    let expression = controller
        .get_expression(STORED, "stored://stale")
        .await
        .expect("the language answers")
        .expect("the stored expression");
    assert_eq!(
        flags(&expression),
        (false, true),
        "a `valid` flag the answer carried is recomputed: {expression}"
    );
}
