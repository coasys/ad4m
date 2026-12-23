//! The language language as the compiled-in seed ships it (`seeds/<network>.json`,
//! `languageLanguageBundle`), not a fake. Its only way out is `fetch` to the
//! Cloudflare store gateway, so the test swaps `globalThis.fetch` in that
//! runtime for an in-memory store that speaks the gateway's protocol
//! (`POST {key, value}`, `GET ?key=` → presigned URL, `GET <url>` → value).
//! The bundle itself runs byte for byte as embedded.
//!
//! This is the check Lal's P1 on #1838 asked for: a seed whose language
//! language refuses `bafk…` addresses publishes languages it cannot read back.

use super::*;
use crate::content_hash::{content_hash, legacy_content_hash};
use crate::types::{LanguageLanguageInput, LanguageMeta};
use serde_json::json;

/// The gateway stand-in, installed in the language language's runtime. One
/// expression: the runtime runs a script as `async () => (<script>)`.
const FAKE_GATEWAY: &str = r#"(() => {
globalThis.__fakeStore = new Map();
const reply = (status, body) => ({
    status,
    statusText: String(status),
    headers: {},
    clone() { return this; },
    async json() { return JSON.parse(body); },
    async text() { return body; },
});
globalThis.fetch = async (url, init) => {
    const store = globalThis.__fakeStore;
    url = String(url);
    if (init && init.method === "POST") {
        const { key, value } = JSON.parse(init.body);
        if (store.has(key)) return reply(400, "Key already exists");
        store.set(key, value);
        return reply(200, "{}");
    }
    if (url.startsWith("mem://")) {
        const key = url.slice("mem://".length);
        return store.has(key) ? reply(200, store.get(key)) : reply(404, "not found");
    }
    const key = new URL(url).searchParams.get("key");
    return store.has(key)
        ? reply(200, JSON.stringify({ url: "mem://" + key }))
        : reply(404, "not found");
};
return "ok";
})()"#;

fn seed_language_language_bundle() -> String {
    let seed: serde_json::Value = serde_json::from_str(crate::globals::MAINNET_JSON).unwrap();
    seed["languageLanguageBundle"]
        .as_str()
        .expect("the compiled-in seed embeds a language language")
        .to_string()
}

/// A loadable bundle, unique per `tag`.
fn bundle(tag: &str) -> String {
    format!(
        "{}\n// seed language language test {} {}\n",
        super::mount_tests::MOUNT_TEST_SOURCE,
        tag,
        uuid::Uuid::new_v4()
    )
}

/// Publish a language through the embedded language language, install it back
/// by its CIDv1 address, and install a language an older network published
/// under a legacy `Qmz` address.
#[tokio::test]
async fn the_embedded_language_language_serves_cidv1_and_legacy_addresses() {
    crate::test_utils::init_v8_platform();
    let languages = crate::test_utils::test_languages_directory();
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let controller = LanguageController::global_instance();

    // Load the seed's language language the way `load_system_languages` does.
    let ll_bundle = seed_language_language_bundle();
    let ll = legacy_content_hash(&ll_bundle);
    let path = controller
        .save_language_bundle(&ll, &ll_bundle, None)
        .unwrap();
    assert_eq!(controller.load_language(path, true).await.unwrap(), ll);
    assert_eq!(
        controller
            .execute_on_language(&ll, FAKE_GATEWAY)
            .await
            .unwrap(),
        "ok"
    );
    let previous = controller
        .system_addresses
        .lock()
        .await
        .language_language
        .replace(ll.clone());

    // 1. Publish under the new default format, as `languages.publish` does.
    let published = bundle("published");
    let cidv1 = content_hash(&published);
    assert!(cidv1.starts_with("bafk"), "{cidv1}");
    let meta = LanguageMeta {
        name: "seed-ll-cidv1".into(),
        address: cidv1.clone(),
        ..LanguageMeta::default()
    };
    let input = LanguageLanguageInput {
        bundle: published.clone(),
        meta,
    };
    let created = controller
        .expression_create(
            &ll,
            serde_json::to_value(&input).unwrap(),
            &crate::agent::AgentContext::main_agent(),
        )
        .await;

    // 2. A language an older network published under a `Qmz` address.
    let legacy_bundle = bundle("legacy");
    let legacy = legacy_content_hash(&legacy_bundle);
    assert!(legacy.starts_with("Qmz"), "{legacy}");
    let seeded = controller
        .execute_on_language(
            &ll,
            &format!(
                "(globalThis.__fakeStore.set({k}, {v}), \"ok\")",
                k = json!(legacy),
                v = json!(legacy_bundle)
            ),
        )
        .await;

    // 3. Both read back through the embedded bundle.
    let cidv1_source = controller.get_language_source(&cidv1).await;
    let legacy_source = controller.get_language_source(&legacy).await;
    let cidv1_installed = LanguageController::install_language(cidv1.clone()).await;
    let legacy_installed = LanguageController::install_language(legacy.clone()).await;
    let unknown_source = controller.get_language_source("zNotAnAddress").await;
    // 4. expressionGet on the language-language returns metadata for the bafk address.
    let cidv1_expression = controller.get_expression(&ll, &cidv1).await;

    controller.system_addresses.lock().await.language_language = previous;

    let created = created.expect("the embedded language language publishes a bafk address");
    assert!(created.contains(&cidv1), "{created}");
    seeded.unwrap();
    assert_eq!(
        cidv1_source.unwrap(),
        published,
        "getSource(bafk…) returns the published bundle"
    );
    assert_eq!(
        legacy_source.unwrap(),
        legacy_bundle,
        "getSource(Qmz…) still returns legacy bundles"
    );
    cidv1_installed.expect("a bafk address installs through the embedded language language");
    legacy_installed.expect("a Qmz address installs through the embedded language language");
    assert!(languages.join(&cidv1).join("bundle.js").exists());
    assert!(languages.join(&legacy).join("bundle.js").exists());
    assert_eq!(
        unknown_source.unwrap(),
        "",
        "an address in neither format is refused"
    );
    let expr = cidv1_expression
        .expect("expressionGet on bafk… address must not error")
        .expect("expressionGet on bafk… address must return Some");
    assert!(
        expr.to_string().contains(&cidv1),
        "expressionGet metadata must contain the bafk address: {expr}"
    );

    for address in [&cidv1, &legacy, &ll] {
        let _ = controller.unload_language(address).await;
    }
}
