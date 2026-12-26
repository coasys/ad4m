//! The reads the executor runs against the language language. Every read by
//! address asks it with the same two scripts — `expressionGet` for the
//! signed meta expression, `languageGetSource` for the bundle, the address
//! JSON-encoded into the call — and a meta whose `data` is a string reads as
//! the object it parses to. With no language language each read fails
//! naming the address it was asked for.

use super::language_runtime::LanguageOperation;
use super::language_runtime_handle::LanguageRuntimeHandle;
use super::*;
use std::sync::{Arc, Mutex};
use uuid::Uuid;

/// Install a fake language language that records the script of every
/// request it gets, answers `expressionGet` with `meta` and everything else
/// with `source`. Returns its address, the previous language language and
/// the recorded scripts.
async fn install_recording_language_language(
    controller: &LanguageController,
    meta: &str,
    source: &str,
) -> (String, Option<String>, Arc<Mutex<Vec<String>>>) {
    let address = format!("QmFakeLanguageLanguage{}", Uuid::new_v4().simple());
    let (tx, mut requests) = tokio::sync::mpsc::unbounded_channel();
    controller
        .set_runtime_for_test(
            &address,
            Some(LanguageRuntimeHandle::from_channel(address.clone(), tx)),
        )
        .await;
    let previous = controller
        .system_addresses
        .lock()
        .await
        .language_language
        .replace(address.clone());
    let scripts = Arc::new(Mutex::new(Vec::new()));
    let recording = scripts.clone();
    let meta = meta.to_string();
    let source = source.to_string();
    tokio::spawn(async move {
        while let Some(request) = requests.recv().await {
            let LanguageOperation::Execute(script, ..) = &request.operation else {
                continue;
            };
            recording.lock().unwrap().push(script.clone());
            let answer = if script.contains("expressionGet(") {
                meta.clone()
            } else {
                source.clone()
            };
            let _ = request.response_tx.send(Ok(answer));
        }
    });
    (address, previous, scripts)
}

/// `get_language_expression` and `get_language_source` ask the language
/// language with exactly these scripts: the address JSON-encoded into the
/// call, the meta read wrapped in `JSON.stringify(... ?? null)` so the
/// reply is always JSON text.
#[tokio::test]
async fn the_read_sends_the_meta_and_source_scripts() {
    let controller = LanguageController::global_instance();
    let (ll, previous, scripts) = install_recording_language_language(
        &controller,
        r#"{"author":"did:test:a","data":{"name":"A"}}"#,
        "the bundle source",
    )
    .await;

    let meta = controller.get_language_expression("QmRead").await;
    let source = controller.get_language_source("QmRead").await;

    controller.system_addresses.lock().await.language_language = previous;
    controller.set_runtime_for_test(&ll, None).await;

    assert_eq!(
        *scripts.lock().unwrap(),
        [
            r#"JSON.stringify((await globalThis.__ad4m_language_instance__.expressionGet("QmRead")) ?? null)"#,
            r#"await globalThis.__ad4m_language_instance__.languageGetSource("QmRead")"#,
        ]
    );
    assert_eq!(meta.unwrap().name, "A");
    assert_eq!(source.unwrap(), "the bundle source");
}

/// A language language may store the meta stringified: a `data` that is a
/// JSON string reads as the object it parses to.
#[tokio::test]
async fn a_meta_with_string_data_parses_the_string() {
    let controller = LanguageController::global_instance();
    let (ll, previous, _scripts) = install_recording_language_language(
        &controller,
        r#"{"author":"did:test:a","data":"{\"name\":\"StringMeta\",\"description\":\"stored stringified\"}"}"#,
        "null",
    )
    .await;

    let meta = controller.get_language_expression("QmStringData").await;

    controller.system_addresses.lock().await.language_language = previous;
    controller.set_runtime_for_test(&ll, None).await;

    let meta = meta.unwrap();
    assert_eq!(meta.author, "did:test:a");
    assert_eq!(meta.address, "QmStringData");
    assert_eq!(meta.name, "StringMeta");
    assert_eq!(meta.description.as_deref(), Some("stored stringified"));
}

/// With no language language every read by address fails with a `LoadError`
/// whose message is "Language language not loaded" and whose `address`
/// names the address the read was for.
#[tokio::test]
async fn without_a_language_language_each_read_fails_naming_the_address() {
    let controller = LanguageController::global_instance();
    let previous = controller
        .system_addresses
        .lock()
        .await
        .language_language
        .take();

    let address = format!("QmNoLanguageLanguage{}", Uuid::new_v4().simple());
    let errors = [
        controller
            .get_language_expression(&address)
            .await
            .unwrap_err(),
        controller.get_language_source(&address).await.unwrap_err(),
        controller
            .language_apply_template_on_source(&address, serde_json::Map::new())
            .await
            .unwrap_err(),
        controller.language_by_ref(&address).await.err().unwrap(),
    ];
    controller.system_addresses.lock().await.language_language = previous;

    for error in errors {
        let LanguageError::LoadError {
            address: named,
            message,
        } = error
        else {
            panic!("expected LoadError, got {error}");
        };
        assert_eq!(named, address);
        assert_eq!(message, "Language language not loaded");
    }
}
