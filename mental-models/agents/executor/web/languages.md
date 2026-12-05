# Web language host

The **web language host** is how the web executor (wasm32) calls a language. The executor has no [language isolate](../../../languages/runtime/isolates.md): a language lives on the page's JavaScript side as an object with flat exports, and the Wasm core reaches it through the **language host channel**, a typed `(language, export, args)` request per call.

**Why:** A Wasm module cannot start Deno workers. The page's event loop owns every JavaScript value, so the core keeps no JS value in its structs: it sends a request on a queue, and an owner task that holds the page's host function answers it. A fixed export table, not Rust-built JavaScript source as in the native controller, names what a call may run.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. At boot the Worker (`serveCore` in `worker.ts`) registers the page's host function with `register_language_host`.
2. `registerLanguage(address, exports)` registers one language: only the exports of the fixed table (`Capability::export_name`) are accepted. The capability set it reports is what `Language::has` answers.
3. A call from `crate::languages` (`LanguageController`, `Language`) goes to that language's mpsc queue. Its owner task (`spawn_local`) calls the host function, awaits the promise and answers the caller's oneshot.
4. Each language serves one call at a time, in send order. Once the running call has run for `LANGUAGE_CALL_DEADLINE` (60 s), queued callers get an error, new calls fail at once, and a request whose caller has gone is never started: the semantics of native `language_runtime_handle`.
5. A capability the language does not report gets native's absent answer (nothing to commit, sync or render; no peers). Install by address is not available: every other `LanguageController` call is `NotAvailable`.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/languages/mod.rs](../../../../rust-executor/src/web/languages/mod.rs): the channel, the per-language queues, `LANGUAGE_CALL_DEADLINE`.
- [rust-executor/src/web/languages/language.rs](../../../../rust-executor/src/web/languages/language.rs): the typed calls `crate::languages` makes.
- [rust-executor/src/web/stubs/languages/](../../../../rust-executor/src/web/stubs/languages/): the wasm32 `LanguageController` and `Language`.
- [web-executor/js/language-host.ts](../../../../web-executor/js/language-host.ts): the page side and its export table.
- [web-executor/AGENTS.md](../../../../web-executor/AGENTS.md): the JS exports and tests.

</details>
