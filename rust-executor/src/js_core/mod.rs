use crate::agent::AgentContext;
use ::futures::Future;
use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use deno_core::{resolve_url_or_path, v8, PollEventLoopOptions};
use deno_fs::RealFs;
use deno_resolver::npm::DenoInNpmPackageChecker;
use deno_resolver::npm::NpmResolver;
use deno_runtime::deno_permissions::{Permissions, PermissionsContainer, PermissionsOptions};
use deno_runtime::permissions::RuntimePermissionDescriptorParser;
use deno_runtime::worker::{MainWorker, WorkerOptions, WorkerServiceOptions};
use holochain::prelude::ExternIO;
use log::info;
use std::collections::HashSet;
use std::env::current_dir;
use std::path::PathBuf;
use std::rc::Rc;
use std::sync::Arc;
use tokio::sync::Mutex as TokioMutex;
use url::Url;

pub mod agent_extension;
pub mod error;
mod futures;
pub mod language_kv;
pub mod languages_extension;
mod options;
pub use options::{ad4m_language_extensions, LANGUAGE_HEAP_LIMIT};
pub mod pubsub_extension;
#[allow(dead_code)]
pub mod residual_lazy;
pub mod signature_extension;
mod string_module_loader;
pub mod utils;
pub mod utils_extension;

#[cfg(test)]
mod host_http_fetch_tests;
#[cfg(test)]
mod host_storage_tests;

use self::futures::{EventLoopFuture, SmartGlobalVariableFuture};

#[derive(Clone)]
pub struct JsCore {
    worker: Arc<TokioMutex<MainWorker>>,
    loaded_modules: Arc<TokioMutex<HashSet<String>>>,
    /// A system language: bundled with the executor and trusted with plain files under the
    /// executor's working directory.
    system_language: bool,
    /// Event-loop errors a call's future found while driving the loop, for
    /// the loop's owner to report: an event-loop error belongs to the
    /// isolate, not to the call whose poll surfaced it (`futures.rs`).
    event_loop_errors: futures::EventLoopErrors,
    /// Set when the isolate reached [`LANGUAGE_HEAP_LIMIT`].
    out_of_memory: Arc<OutOfMemory>,
}

/// The isolate reached its heap limit: its near-heap-limit callback stopped the script that
/// ran and gave V8 [`HEAP_LIMIT_HEADROOM`] once, to unwind it. The isolate is not used again:
/// its owner waits for [`JsCore::out_of_memory`] and drops it.
#[derive(Default)]
struct OutOfMemory {
    hit: std::sync::atomic::AtomicBool,
    /// Wakes the one waiter, the language runtime's loop. `notify_one` keeps a permit when
    /// that loop is not waiting yet; a second waiter would never wake.
    notify: tokio::sync::Notify,
}

/// The heap V8 gets past [`LANGUAGE_HEAP_LIMIT`], once, to unwind the script the limit
/// stopped. A later hit gets none: the limit stays bounded, and V8 aborts the process
/// rather than let one isolate grow without end.
const HEAP_LIMIT_HEADROOM: usize = 64 * 1024 * 1024;

impl OutOfMemory {
    /// Records the hit and wakes the waiter. Returns the new heap limit for V8:
    /// `current` plus the headroom the first time, `current` after.
    fn near_heap_limit(&self, current: usize) -> usize {
        let first = !self.hit.swap(true, std::sync::atomic::Ordering::SeqCst);
        self.notify.notify_one();
        if first {
            current + HEAP_LIMIT_HEADROOM
        } else {
            current
        }
    }
}

/// Per-language-instance runtime state.
/// Stored in a thread-local and accessed by Deno ops via languages_extension.rs.
#[derive(Clone)]
pub struct IsolateState {
    pub agent_did: Option<String>,
    pub agent_signing_key_id: Option<String>,
    /// Language context — set by the runtime before calling init()
    pub language_storage_directory: Option<String>,
    pub language_address: Option<String>,
    pub language_settings: Option<String>,
    /// A system language: its storage calls may also use plain files under the executor's
    /// working directory.
    pub system_language: bool,
    /// The keys the language's storage files are sealed under; `None`: the installed ones
    /// (`at_rest::lang_storage::installed`), and plain files when none are.
    pub storage_keys: Option<Arc<crate::at_rest::DataKeys>>,
}

impl IsolateState {
    pub fn new() -> Self {
        Self {
            agent_did: None,
            agent_signing_key_id: None,
            language_storage_directory: None,
            language_address: None,
            language_settings: None,
            system_language: false,
            storage_keys: None,
        }
    }
}

pub struct ExternWrapper(pub ExternIO);

impl std::fmt::Display for ExternWrapper {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let bytes = self.0.as_bytes();
        let mut bytes_str = String::from("[");
        for (i, byte) in bytes.iter().enumerate() {
            bytes_str.push_str(&format!("{}", byte));
            if i < bytes.len() - 1 {
                bytes_str.push_str(", ");
            }
        }
        bytes_str.push(']');
        write!(f, "{}", bytes_str).unwrap();
        Ok(())
    }
}

impl JsCore {
    /// Create a new language-specific JsCore instance with sandboxed permissions.
    /// A non-system language gets no filesystem permission at all: its storage
    /// files go through the host's storage ops (`LANGUAGE_CONTROLLER.readStorageFile`
    /// / `writeStorageFile`), which seal them. System/bootstrap languages (bundled
    /// by the developer and trusted) keep read and write access to their storage
    /// directory and the executor's CWD.
    /// Network access is allowed (languages need HTTP for peers/DHT).
    /// All other capabilities (env, run, ffi, sys) are denied.
    pub fn new_for_language(storage_directory: PathBuf, is_system_language: bool) -> Self {
        let permission_desc_parser = Arc::new(RuntimePermissionDescriptorParser::new(
            sys_traits::impls::RealSys,
        ));

        let storage_dir_str = storage_directory.to_string_lossy().to_string();
        info!(
            "Creating {} language runtime with storage: {}",
            if is_system_language {
                "system"
            } else {
                "sandboxed"
            },
            storage_dir_str
        );

        // The filesystem allow list. `Some(vec![])` would allow every path, so a
        // language without file access gets `None`.
        let allowed_paths = if is_system_language {
            let mut allowed = vec![storage_dir_str.clone()];
            if let Ok(cwd) = std::env::current_dir() {
                let cwd_str = cwd.to_string_lossy().to_string();
                info!("System language also gets CWD access: {}", cwd_str);
                allowed.push(cwd_str);
            }
            Some(allowed)
        } else {
            None
        };

        // deno v2.9 removed `allow_all` from PermissionsOptions — the old
        // semantics of "allow_all = true bypasses everything" is now expressed
        // by passing None for each allow/deny list. When allow_all was false
        // (as in AD4M's sandboxed language runtime), the field was already a
        // no-op, so simply removing it preserves behavior.
        let permissions_opts = PermissionsOptions {
            allow_read: allowed_paths.clone(),
            deny_read: None,
            allow_write: allowed_paths,
            deny_write: None,
            allow_net: Some(vec![]),
            deny_net: None,
            allow_import: Some(vec!["ad4m.language".to_string()]),
            allow_env: None,
            deny_env: None,
            allow_sys: None,
            deny_sys: None,
            allow_run: None,
            deny_run: None,
            allow_ffi: None,
            deny_ffi: None,
            prompt: false,
            ..Default::default()
        };

        let permissions = Permissions::from_options(&*permission_desc_parser, &permissions_opts)
            .expect("Failed to create sandboxed permissions for language runtime");
        let container = PermissionsContainer::new(permission_desc_parser, permissions);

        let mut core = Self::new_with_options(
            options::language_main_module_url(),
            options::language_module_loader(),
            options::language_worker_options(),
            container,
        );
        core.system_language = is_system_language;
        core
    }

    fn new_with_options(
        module_url: Url,
        module_loader: Rc<string_module_loader::StringModuleLoader>,
        worker_options: WorkerOptions,
        permissions: PermissionsContainer,
    ) -> Self {
        // In tests, start V8 with the process's flags before the worker can start it without
        // them: a test that sets them after that aborts the process (`!IsFrozen()`).
        #[cfg(test)]
        crate::test_utils::init_v8_platform();
        let fs = Arc::new(RealFs);

        let mut worker = MainWorker::bootstrap_from_options(
            &module_url,
            WorkerServiceOptions::<
                DenoInNpmPackageChecker,
                NpmResolver<sys_traits::impls::RealSys>,
                sys_traits::impls::RealSys,
            > {
                deno_rt_native_addon_loader: None,
                module_loader,
                permissions,
                // deno v2.9: blob_store takes Arc<dyn BlobStoreTrait>; dyn Trait
                // doesn't implement Default. deno_web is re-exported by
                // deno_runtime, so we can construct its concrete BlobStore (empty).
                blob_store: std::sync::Arc::new(deno_runtime::deno_web::BlobStore::default()),
                broadcast_channel: Default::default(),
                feature_checker: Default::default(),
                node_services: Default::default(),
                npm_process_state_provider: Default::default(),
                root_cert_store_provider: Default::default(),
                fetch_dns_resolver: Default::default(),
                shared_array_buffer_store: Default::default(),
                compiled_wasm_module_store: Default::default(),
                v8_code_cache: Default::default(),
                // deno v2.9 added a bundle_provider field to WorkerServiceOptions
                // (Option<Arc<dyn BundleProvider>>). AD4M doesn't need Deno's
                // module-bundle facility — our language modules load via the
                // StringModuleLoader instead — so None is the right value.
                bundle_provider: None,
                fs,
            },
            worker_options,
        );

        // The headroom returned (`OutOfMemory::near_heap_limit`) is what lets V8 unwind the
        // terminated script instead of aborting the process; the isolate is dropped right after.
        let out_of_memory = Arc::<OutOfMemory>::default();
        {
            let isolate = worker.js_runtime.v8_isolate().thread_safe_handle();
            let out_of_memory = out_of_memory.clone();
            worker
                .js_runtime
                .add_near_heap_limit_callback(move |current, _initial| {
                    isolate.terminate_execution();
                    out_of_memory.near_heap_limit(current)
                });
        }

        JsCore {
            #[allow(clippy::arc_with_non_send_sync)]
            worker: Arc::new(TokioMutex::new(worker)),
            loaded_modules: Arc::new(TokioMutex::new(HashSet::new())),
            system_language: false,
            event_loop_errors: Default::default(),
            out_of_memory,
        }
    }

    /// Resolves once the isolate has reached its heap limit (at once when it already has).
    /// From then on the isolate runs no script: every call into it fails.
    pub async fn out_of_memory(&self) {
        if !self.is_out_of_memory() {
            self.out_of_memory.notify.notified().await;
        }
    }

    /// Whether the isolate has reached its heap limit.
    pub fn is_out_of_memory(&self) -> bool {
        self.out_of_memory
            .hit
            .load(std::sync::atomic::Ordering::SeqCst)
    }

    /// Set the language context into the thread-local IsolateState.
    /// Must be called before init_for_language() so the Deno ops can read it.
    pub fn set_language_context(
        &self,
        storage_directory: String,
        language_address: String,
        language_settings: String,
    ) {
        self.set_language_context_with_keys(
            storage_directory,
            language_address,
            language_settings,
            None,
        );
    }

    /// [`Self::set_language_context`] with the keys the language's storage files are sealed
    /// under given, not the installed ones: tests open their own keyring.
    pub fn set_language_context_with_keys(
        &self,
        storage_directory: String,
        language_address: String,
        language_settings: String,
        storage_keys: Option<Arc<crate::at_rest::DataKeys>>,
    ) {
        let mut state = IsolateState::new();
        state.language_storage_directory = Some(storage_directory);
        state.language_address = Some(language_address);
        state.language_settings = Some(language_settings);
        state.system_language = self.system_language;
        state.storage_keys = storage_keys;
        languages_extension::init_isolate_state(state);
    }

    pub async fn load_module(&self, file_path: &str) -> Result<(), AnyError> {
        let mut worker = self.worker.lock().await;
        let mut loaded_modules = self.loaded_modules.lock().await;
        let url = resolve_url_or_path(file_path, current_dir()?.as_path())?;
        if loaded_modules.contains(url.clone().as_str()) {
            return Ok(());
        }

        let module_id = worker.js_runtime.load_side_es_module(&url).await?;
        loaded_modules.insert(url.clone().to_string());
        let evaluate_fut = worker.js_runtime.mod_evaluate(module_id);
        worker
            .js_runtime
            .with_event_loop_future(evaluate_fut, PollEventLoopOptions::default())
            .await?;
        Ok(())
    }

    /// Loads an ES module from source code (no file I/O), registered under the
    /// synthetic URL `specifier`, and evaluates it as `agent`. A module loaded
    /// before is not evaluated again.
    ///
    /// `__ad4mEnterCallAgent` takes the agent's token (`agent_extension`,
    /// registered under `call_id`) into the isolate's async context the way
    /// `__ad4mRunCall` does (`agent_extension.js`); `mod_evaluate` runs the
    /// module's top-level code under it — deno_core carries the ambient
    /// continuation-preserved embedder data into the evaluation and every
    /// continuation it creates — and `__ad4mLeaveCallAgent` restores the
    /// context. The evaluation is driven by `with_event_loop_promise`, so an
    /// error the loop reports — a top-level throw, or a top-level await that
    /// can never settle — ends this load, not whatever call happened to be
    /// driving the loop.
    ///
    /// A stalled top-level await leaves the pending evaluation behind: deno
    /// reports it on every `poll_event_loop` while the loop is otherwise
    /// idle, and nothing retracts it. The caller is expected to end the
    /// isolate on this error (a failed load drops the runtime).
    pub async fn load_module_from_source(
        &self,
        specifier: &str,
        source: String,
        call_id: u64,
        agent: AgentContext,
    ) -> Result<(), AnyError> {
        let mut worker = self.worker.lock().await;
        let mut loaded_modules = self.loaded_modules.lock().await;
        if loaded_modules.contains(specifier) {
            return Ok(());
        }

        let url = Url::parse(specifier)
            .map_err(|e| anyhow!("Invalid module specifier '{}': {}", specifier, e))?;
        let module_id = worker
            .js_runtime
            .load_side_es_module_from_code(&url, source)
            .await?;
        loaded_modules.insert(specifier.to_string());

        agent_extension::register_call_agent(call_id, agent);
        let entered = worker.execute_script(
            "js_core",
            format!("globalThis.__ad4mEnterCallAgent({call_id})").into(),
        );
        // The token is taken out on entry; drop it if entry failed.
        agent_extension::forget_call_agent(call_id);
        entered.map_err(|e| anyhow!("Failed to enter the call's agent: {}", e))?;
        // `mod_evaluate` calls `module.evaluate` synchronously, under the
        // async context the isolate holds now, before the token is left.
        let evaluate = worker.js_runtime.mod_evaluate(module_id);
        let leave = worker.execute_script(
            "js_core",
            deno_core::FastString::from_static("globalThis.__ad4mLeaveCallAgent()"),
        );
        let evaluated = worker
            .js_runtime
            .with_event_loop_promise(evaluate, PollEventLoopOptions::default())
            .await;
        match (evaluated, leave) {
            (Err(e), _) => Err(e.into()),
            (Ok(_), Err(e)) => Err(anyhow!("Failed to restore the async context: {}", e)),
            (Ok(_), Ok(_)) => Ok(()),
        }
    }

    /// Initialize a language-specific runtime by executing the minimal bootstrap module.
    /// This makes Deno ops available without loading the full executor/main.js.
    pub async fn init_for_language(&self) -> Result<(), AnyError> {
        let mut worker = self.worker.lock().await;
        worker
            .execute_main_module(&options::language_main_module_url())
            .await
            .map_err(|e| {
                anyhow!(
                    "init_for_language(): could not execute bootstrap module: {}",
                    e
                )
            })?;
        Ok(())
    }

    /// Execute a script synchronously in this JsCore instance
    pub async fn execute(&self, script: &str) -> Result<String, String> {
        let script_fut = self
            .execute_async_smart(script.to_string())
            .await
            .map_err(|e| format!("Failed to create script future: {}", e))?;

        script_fut
            .await
            .map_err(|e| format!("Script execution failed: {}", e))
    }

    pub(crate) fn event_loop(&self) -> EventLoopFuture {
        EventLoopFuture::new(self.worker.clone(), self.event_loop_errors.clone())
    }

    async fn execute_async_smart(
        &self,
        script: String,
    ) -> Result<
        // deno v2.9: JsRuntime::resolve() now returns futures resolving to
        // Box<JsError> (was CoreError in older deno_core). SmartGlobalVariableFuture's
        // trait bound was updated to match.
        SmartGlobalVariableFuture<
            impl Future<Output = Result<v8::Global<v8::Value>, Box<deno_core::error::JsError>>>,
        >,
        AnyError,
    > {
        let wrapped_script = format!(
            r#"
            (async () => {{
                return ({});
            }})();
            "#,
            script
        );

        let resolve_fut = {
            let mut worker = self.worker.lock().await;
            // `execute_script` returns Err on a JS syntax error (e.g. a
            // dispatcher format! call that produced unbalanced braces or
            // an invalid identifier). The previous `.unwrap()` panicked
            // the entire language runtime thread in that case, which
            // aborted the per-isolate tokio runtime and left the
            // LanguageRuntimeHandle channel dangling — every subsequent
            // request to the language would stall on the oneshot
            // response forever. Propagate the compile error as a normal
            // AnyError so the caller gets `Err(String)` back and the
            // thread keeps running.
            let execute_async = worker
                .execute_script("js_core", wrapped_script.into())
                .map_err(|e| anyhow!("Failed to compile script: {}", e))?;
            worker.js_runtime.resolve(execute_async)
        };

        Ok(SmartGlobalVariableFuture::new(
            self.worker.clone(),
            self.event_loop_errors.clone(),
            resolve_fut,
        ))
    }
}

#[cfg(test)]
mod out_of_memory_tests {
    use super::{OutOfMemory, HEAP_LIMIT_HEADROOM};

    /// The isolate gets headroom past its limit once. If it reached the new limit again (the
    /// terminated script or a later turn allocating), more headroom each time would let one
    /// language grow the heap without end.
    #[test]
    fn the_heap_limit_grows_once_by_the_headroom() {
        let oom = OutOfMemory::default();
        let limit = super::LANGUAGE_HEAP_LIMIT;
        assert_eq!(oom.near_heap_limit(limit), limit + HEAP_LIMIT_HEADROOM);
        assert!(oom.hit.load(std::sync::atomic::Ordering::SeqCst));
        let raised = limit + HEAP_LIMIT_HEADROOM;
        assert_eq!(
            oom.near_heap_limit(raised),
            raised,
            "no headroom a second time"
        );
    }
}
