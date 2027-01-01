//! `get_language_icons` reads the language's three icon exports —
//! `expressionConstructorIcon`, `expressionIcon`, `settingsIcon` — one call
//! each, in that order, and reports `None` for an export the language lacks
//! (the script answers the literal `"null"`).

use super::language_runtime::{LanguageOperation, LanguageRuntimeRequest};
use super::language_runtime_handle::LanguageRuntimeHandle;
use super::LanguageController;
use std::sync::Mutex;
use tokio::sync::mpsc::UnboundedReceiver;
use uuid::Uuid;

/// Answer an icon request by the export its script names, recording the
/// order the exports were asked for.
fn serve_icons(
    mut requests: UnboundedReceiver<LanguageRuntimeRequest>,
) -> std::sync::Arc<Mutex<Vec<String>>> {
    let asked = std::sync::Arc::new(Mutex::new(Vec::new()));
    let recording = asked.clone();
    tokio::spawn(async move {
        while let Some(request) = requests.recv().await {
            let LanguageOperation::Execute(script, ..) = &request.operation else {
                continue;
            };
            let (export, answer) = if script.contains("expressionConstructorIcon") {
                ("expressionConstructorIcon", "{\"code\":\"constructor\"}")
            } else if script.contains("settingsIcon") {
                ("settingsIcon", "null")
            } else if script.contains("expressionIcon") {
                ("expressionIcon", "{\"code\":\"expression\"}")
            } else {
                ("other", "null")
            };
            recording.lock().unwrap().push(export.to_string());
            let _ = request.response_tx.send(Ok(answer.to_string()));
        }
    });
    asked
}

#[tokio::test]
async fn each_icon_export_is_read_in_turn_and_null_means_none() {
    let controller = LanguageController::global_instance();
    let address = format!("bafkreiicons{}", Uuid::new_v4().simple());
    let (tx, requests) = tokio::sync::mpsc::unbounded_channel();
    controller
        .set_runtime_for_test(
            &address,
            Some(LanguageRuntimeHandle::from_channel(address.clone(), tx)),
        )
        .await;
    let asked = serve_icons(requests);

    let (constructor, icon, settings) = controller.get_language_icons(&address).await;

    assert_eq!(
        *asked.lock().unwrap(),
        [
            "expressionConstructorIcon",
            "expressionIcon",
            "settingsIcon"
        ]
    );
    assert_eq!(constructor.as_deref(), Some("{\"code\":\"constructor\"}"));
    assert_eq!(icon.as_deref(), Some("{\"code\":\"expression\"}"));
    assert_eq!(settings, None, "a \"null\" answer is no icon");

    controller.set_runtime_for_test(&address, None).await;
}
