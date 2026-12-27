// `call_diag!` is `#[macro_export]` here, at the real crate root. Defining it in
// `call_diag.rs` puts the export inside `include!("lib_native.rs")`, and rustc 1.96
// then denies `crate::call_diag!` (`macro_expanded_macro_exports_accessed_by_absolute_paths`,
// #52234). Both crate roots have the `call_diag` module: the RPC loop (`api::rpc_session`)
// logs through it on native and in the web executor.
/// `call_diag!(level, "event", "key" => value, ...)`: one call-diagnostics line from the
/// calling module. Values are anything `Display`.
#[macro_export]
macro_rules! call_diag {
    (target: $target:expr, $level:expr, $event:expr $(, $key:literal => $value:expr)* $(,)?) => {
        $crate::call_diag::emit(
            $level,
            $target,
            $event,
            &[$(($key, ($value).to_string())),*],
        )
    };
    ($level:expr, $event:expr $(, $key:literal => $value:expr)* $(,)?) => {
        $crate::call_diag::emit(
            $level,
            module_path!(),
            $event,
            &[$(($key, ($value).to_string())),*],
        )
    };
}

#[cfg(not(target_arch = "wasm32"))]
include!("lib_native.rs");
#[cfg(target_arch = "wasm32")]
include!("lib_wasm.rs");
