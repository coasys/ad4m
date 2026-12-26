//! The `file-storage` system alias: a client that names the seed's file storage language by it
//! reaches the language, whatever address the universe gave it, and gets `file-storage://`
//! expression URLs back.
use super::language_runtime::LanguageOperation;
use super::language_runtime_handle::LanguageRuntimeHandle;
use super::{LanguageController, SystemLanguageAddresses, FILE_STORAGE_ALIAS};
use crate::agent::AgentContext;
use serde_json::json;
use uuid::Uuid;

/// Serves `address` as a language whose `expressionCreate` answers `stored`.
async fn serve_file_storage(controller: &LanguageController, address: &str) {
    let (tx, mut requests) = tokio::sync::mpsc::unbounded_channel();
    controller
        .set_runtime_for_test(
            address,
            Some(LanguageRuntimeHandle::from_channel(address.to_string(), tx)),
        )
        .await;
    tokio::spawn(async move {
        while let Some(request) = requests.recv().await {
            let LanguageOperation::Execute(script, ..) = &request.operation else {
                continue;
            };
            let answer = if script.contains("expressionCreate(") {
                Ok("\"stored\"".to_string())
            } else {
                Err(format!("unexpected script: {script}"))
            };
            let _ = request.response_tx.send(answer);
        }
    });
}

#[tokio::test]
async fn the_file_storage_alias_reaches_the_seeds_language_and_names_its_urls() {
    let controller = LanguageController::global_instance();
    let address = format!("bafkreifilestorage{}", Uuid::new_v4().simple());
    serve_file_storage(&controller, &address).await;
    controller
        .register_system_aliases(&SystemLanguageAddresses {
            file_storage_language: Some(address.clone()),
            ..Default::default()
        })
        .await;

    assert_eq!(FILE_STORAGE_ALIAS, "file-storage");
    assert!(controller.is_language_loaded(FILE_STORAGE_ALIAS).await);
    assert_eq!(
        controller
            .language_by_ref(FILE_STORAGE_ALIAS)
            .await
            .expect("the alias resolves")
            .address(),
        address
    );
    let context = AgentContext::main_agent();
    let by_alias = controller
        .expression_create(FILE_STORAGE_ALIAS, json!({"name": "a"}), &context)
        .await
        .expect("create by alias");
    let by_address = controller
        .expression_create(&address, json!({"name": "a"}), &context)
        .await
        .expect("create by address");
    assert_eq!(by_alias, "file-storage://stored");
    assert_eq!(by_address, by_alias);
    let (language, expression) =
        LanguageController::parse_expr_url(&by_alias).expect("the URL parses");
    assert_eq!(
        (language.as_str(), expression.as_str()),
        ("file-storage", "stored")
    );
    assert_eq!(
        controller
            .language_for_expression(&language)
            .await
            .expect("the URL's language resolves")
            .address(),
        address
    );

    controller
        .set_language_name(FILE_STORAGE_ALIAS, "files by alias")
        .await;
    assert_eq!(
        controller.get_language_name(FILE_STORAGE_ALIAS).await,
        "files by alias"
    );
    assert_eq!(
        controller.get_language_name(&address).await,
        "files by alias",
        "the name is stored under the resolved address"
    );

    controller.set_runtime_for_test(&address, None).await;
}
