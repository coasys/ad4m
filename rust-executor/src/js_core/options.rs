use deno_runtime::worker::WorkerOptions;
use std::rc::Rc;
use url::Url;

use super::agent_extension::agent_service;
use super::languages_extension::language_service;
use super::pubsub_extension::pubsub_service;
use super::signature_extension::signature_service;
use super::string_module_loader::StringModuleLoader;
use super::utils_extension::utils_service;
use crate::holochain_service::holochain_service_extension::holochain_service;
use crate::runtime_service::runtime_service_extension::runtime_service;

/// Create a minimal module loader for language runtimes.
/// Maps the bootstrap URL so MainWorker::bootstrap_from_options() can resolve it.
/// Languages load their bundles from file paths afterwards.
pub fn language_module_loader() -> Rc<StringModuleLoader> {
    let mut loader = StringModuleLoader::new();
    loader.add_module(
        "https://ad4m.language/bootstrap",
        include_str!("language_bootstrap.js"),
    );
    // `ad4m:host` is the canonical import specifier for host imports.
    // Both JS and Rust/WASM language bundles emit
    //   `import { agentDid, holochainCall, ... } from "ad4m:host"`
    // at the top of their output (JS via esbuild `external`, Rust via
    // wasm-bindgen `#[wasm_bindgen(module = "ad4m:host")]`).
    //
    // The file is plain JavaScript (no TypeScript) so no transpilation
    // is needed and any runtime can load it without a TS compiler.
    loader.add_module("ad4m:host", include_str!("host.js"));
    Rc::new(loader)
}

/// Get a minimal main module URL for language runtimes
pub fn language_main_module_url() -> Url {
    Url::parse("https://ad4m.language/bootstrap").unwrap()
}

/// The AD4M service extensions available to the language runtime, in the order the
/// runtime and the snapshot builder both register them. One list keeps the two in step:
/// an extension present at snapshot build time but absent at runtime (or the reverse)
/// misaligns the op registry.
///
/// The wallet extension no longer appears here. It exposed `globalThis.WALLET` — the
/// main agent's private key, keystore export and lock — to every language, which no
/// language uses. Languages sign through `signature_service` / `agent_service` instead,
/// and `agent_service` carries no unlock, lock, reload or profile-write op.
pub fn ad4m_language_extensions() -> Vec<deno_core::Extension> {
    vec![
        utils_service::init(),
        pubsub_service::init(),
        holochain_service::init(),
        signature_service::init(),
        agent_service::init(),
        runtime_service::init(),
        language_service::init(),
    ]
}

/// The most V8 heap one language's isolate may use. Past it the isolate is stopped and the
/// language fails (`JsCore::out_of_memory`), and the executor and the other languages go on.
/// Without a limit V8 sizes the heap from the machine's memory, and an isolate that reaches
/// it aborts the whole process. 1 GiB is far above what a language holds in normal use (its
/// KV store lives in SQLite, not in the heap) and low enough that a few failing languages
/// cannot take the host's memory.
pub const LANGUAGE_HEAP_LIMIT: usize = 1024 * 1024 * 1024;

/// Create worker options for language-specific runtimes.
/// These runtimes have the same Rust service extensions but minimal JS bootstrap.
pub fn language_worker_options() -> WorkerOptions {
    WorkerOptions {
        startup_snapshot: {
            #[cfg(feature = "generate_snapshot")]
            {
                None
            }
            #[cfg(not(feature = "generate_snapshot"))]
            {
                Some(include_bytes!("../../CUSTOM_DENO_SNAPSHOT.bin"))
            }
        },
        // deno 2.9: `lazy_loaded_esm` / `lazy_loaded_js` sources that were
        // NOT consumed at snapshot build time (e.g. `node:buffer` and its
        // deno_node polyfill graph) are NOT embedded in the V8 snapshot.
        // At runtime, `add_residual_lazy_loaded_sources` populates the
        // module map from these slices; if they're empty,
        // `take_lazy_esm_source("node:buffer")` returns None and the
        // fallback path hits our `StringModuleLoader`, which correctly
        // returns NotFound (it doesn't own `node:*`). Regenerate via
        // `cargo run --features generate_snapshot --bin generate_snapshot`.
        #[cfg(not(feature = "generate_snapshot"))]
        residual_lazy_esm_sources: super::residual_lazy::RESIDUAL_LAZY_ESM_SOURCES,
        #[cfg(not(feature = "generate_snapshot"))]
        residual_lazy_js_sources: super::residual_lazy::RESIDUAL_LAZY_JS_SOURCES,
        extensions: ad4m_language_extensions(),
        create_params: Some(
            deno_core::v8::Isolate::create_params().heap_limits(0, LANGUAGE_HEAP_LIMIT),
        ),
        ..Default::default()
    }
}

#[cfg(test)]
mod tests {
    use super::ad4m_language_extensions;

    /// The wallet extension exposed the main agent's private key and keystore export to
    /// every language. No language uses it, so the runtime must not register it.
    #[test]
    fn the_language_runtime_does_not_expose_the_wallet() {
        let names: Vec<&str> = ad4m_language_extensions()
            .iter()
            .map(|ext| ext.name)
            .collect();
        assert!(
            !names.contains(&"wallet_service"),
            "the language runtime still registers the wallet extension: {names:?}"
        );
    }

    /// The wallet extension's JS installed `globalThis.WALLET`. A language runtime booted from
    /// the embedded snapshot must not have it. This also catches a snapshot generated before
    /// the extension went away.
    #[tokio::test]
    async fn a_language_runtime_has_no_wallet_global() {
        let dir = tempfile::tempdir().unwrap();
        let runtime = crate::languages::language_runtime::LanguageRuntime::new(
            "wallet-check".to_string(),
            dir.path().to_path_buf(),
            false,
        );
        runtime.init().await.unwrap();
        let wallet = runtime.execute("typeof globalThis.WALLET").await.unwrap();
        assert!(wallet.contains("undefined"), "WALLET is {wallet}");
        let signature = runtime
            .execute("typeof globalThis.SIGNATURE")
            .await
            .unwrap();
        assert!(signature.contains("object"), "SIGNATURE is {signature}");
    }

    /// `AGENT.unlock` let any language probe the executor's passphrase, `AGENT.lock` lock the
    /// executor under a passphrase of its choosing, `AGENT.load` reload the keystore, and
    /// `AGENT.save_agent_profile` overwrite the main agent's profile. Signing stays.
    #[tokio::test]
    async fn a_language_runtime_cannot_unlock_lock_reload_or_rewrite_the_executor() {
        let dir = tempfile::tempdir().unwrap();
        let runtime = crate::languages::language_runtime::LanguageRuntime::new(
            "agent-ops-check".to_string(),
            dir.path().to_path_buf(),
            false,
        );
        runtime.init().await.unwrap();
        for op in ["unlock", "lock", "load", "save_agent_profile"] {
            let kind = runtime
                .execute(&format!("typeof globalThis.AGENT.{op}"))
                .await
                .unwrap();
            assert!(kind.contains("undefined"), "AGENT.{op} is {kind}");
        }
        let sign = runtime
            .execute("typeof globalThis.AGENT.sign")
            .await
            .unwrap();
        assert!(sign.contains("function"), "AGENT.sign is {sign}");
    }

    /// A language's console goes to the executor's log at the level of its method, not to
    /// stdout: per-poll `console.log` chatter filled the operator's info log.
    #[tokio::test]
    async fn a_language_console_logs_at_the_level_of_its_method() {
        use crate::js_core::utils_extension::CONSOLE_LINES;
        use log::Level;
        let dir = tempfile::tempdir().unwrap();
        let runtime = crate::languages::language_runtime::LanguageRuntime::new(
            "console-check".to_string(),
            dir.path().to_path_buf(),
            false,
        );
        runtime.init().await.unwrap();
        runtime
            .execute(
                "(() => { console.log('console-check log', { n: 1 }); \
                 console.debug('console-check debug'); console.info('console-check info'); \
                 console.warn('console-check warn'); console.error('console-check error'); \
                 console.trace('console-check trace'); return true; })()",
            )
            .await
            .unwrap();
        let lines: Vec<(Level, String)> = CONSOLE_LINES
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, line)| line.starts_with("console-check"))
            .cloned()
            .collect();
        // A trace (Deno console level 4) is a stack for debugging, not an error.
        let trace: Vec<Level> = CONSOLE_LINES
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, line)| line.starts_with("Trace: console-check trace"))
            .map(|(level, _)| *level)
            .collect();
        assert_eq!(trace, vec![Level::Debug]);
        assert_eq!(
            lines,
            vec![
                (Level::Debug, "console-check log { n: 1 }".to_string()),
                (Level::Debug, "console-check debug".to_string()),
                (Level::Info, "console-check info".to_string()),
                (Level::Warn, "console-check warn".to_string()),
                (Level::Error, "console-check error".to_string()),
            ]
        );
    }

    /// The legitimate signing path stays: languages sign through signature_service and
    /// act as their agent through agent_service.
    #[test]
    fn the_language_runtime_keeps_the_signing_extensions() {
        let names: Vec<&str> = ad4m_language_extensions()
            .iter()
            .map(|ext| ext.name)
            .collect();
        assert!(names.contains(&"signature_service"), "{names:?}");
        assert!(names.contains(&"agent_service"), "{names:?}");
    }

    /// deno_core hands every extension's JS to V8 as a one-byte external string, and a debug build
    /// asserts it is ASCII: one non-ASCII character, even in a comment, panics every language
    /// runtime a debug test starts. A release build skips the check, so CI does not see it.
    #[test]
    fn every_extension_source_is_ascii() {
        for ext in ad4m_language_extensions() {
            for file in ext.esm_files.iter().chain(ext.js_files.iter()) {
                let code = file.load().unwrap();
                let line = code
                    .as_str()
                    .lines()
                    .position(|line| !line.is_ascii())
                    .map(|index| index + 1);
                assert_eq!(line, None, "{} holds a non-ASCII character", file.specifier);
            }
        }
    }
}
