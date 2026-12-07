# Web language host

The **web language host** is how the web executor (wasm32) calls a language. The executor has no [language isolate](../../../languages/runtime/isolates.md): a language lives on the page's JavaScript side as an object with flat exports, and the Wasm core reaches it through the **language host channel**, a typed `(language, export, args)` request per call.

**Why:** A Wasm module cannot start Deno workers. The page's event loop owns every JavaScript value, so the core keeps no JS value in its structs: it sends a request on a queue, and an owner task that holds the page's host function answers it. A fixed export table, not Rust-built JavaScript source as in the native controller, names what a call may run.

**Parent:** [Web executor](README.md)

<details><summary>How it works</summary>

1. At boot the Worker (`serveCore` in `worker.ts`) registers the page's host function with `register_language_host`.
2. `registerLanguage(address, exports)` registers one language: only the exports of the fixed table (`Capability::export_name`) are accepted. The capability set it reports is what `Language::has` answers.
3. A call from `crate::languages` (`LanguageController`, `Language`) goes to that language's mpsc queue. Its owner task (`spawn_local`) calls the host function, awaits the promise and answers the caller's oneshot.
4. Each language serves ordered calls one at a time, in send order; concurrent calls (`CallKind::Concurrent`, the same exports native marks — `expressionGet`, `languageGetSource`, `peersRemote`, `telepresenceGetOnlineAgents`, `sendSignal`, `sendBroadcast`) run beside the ordered call and each other, up to `MAX_CONCURRENT_CALLS` (16). Once the running ordered call has run for `LANGUAGE_CALL_DEADLINE` (60 s), queued ordered callers get an error, new ordered calls fail at once, a concurrent call that has not started by its deadline gets an error, and a request whose caller has gone is never started — checked again when a concurrent call finally gets its slot: the semantics of native `language_runtime_handle`.
5. A capability the language does not report gets native's absent answer (nothing to commit, sync or render; no peers).
6. A local bundle (`loadLocalLanguage` in `local-language.ts`) runs in the Worker beside the core. Before any bundle evaluates, `language-globals.ts` gives the Worker's global scope what native's isolate bootstrap gives each language realm: `Buffer` (the npm package where the builtin is absent) inert `HTMLElement`/`document`/`customElements` stubs, and `window` set to the Worker's own `globalThis` (not a stub), because bundles reference them at module load. The bundle's bare `ad4m:host` import resolves to `ad4m-host-shim.mjs`, keyed by address. The shim gives the bundle the `ad4m:host` exports it calls: signing and hashing are synchronous Wasm exports, and emits of perspective diffs and sync state go back to the core. Holochain exports throw an explicit unsupported error.
7. `attach_link_language` in `boot.rs` binds one link language per perspective for the Worker's lifetime: the same address again is a no-op, a different address is refused, and detach is refused.
8. Install by address (`install.rs`) has two trust paths, as native. Hash-only (joins, the boot seed's pins, `knownLinkLanguages`) checks that the fetched source hashes to the requested address. The trusted path (`language.get`) also needs a meta expression whose signature holds under its `did:key` author (`signature_holds`, not the link verdict) and whose author is trusted, or a templated meta whose template a trusted author signed. On both paths the bytes must hash to the requested address before the bundle is evaluated.
9. One install record per address dedups concurrent installs; a failed record re-runs on the next caller, and a `language.get` during a running install waits for it. At boot the seed's `languageLanguageBundle` is evaluated directly as the trust root, and the seed's system languages install by address through it, each on its own record — the load runs in the background and a call that needs one language waits on that language's record (`wait_language_ready`, with a timeout and the install's error), never on the whole load. A source that verified once is kept in the web file store keyed by its address (`verified_source`), so a reload skips the fetch — the cached bytes still hash-check before they load; each boot step and install emits a `boot-progress` event.
10. Brotli in the language's global scope: in a browser Worker without brotli in `CompressionStream` (Chromium), `browser-worker.ts` wraps `CompressionStream` and `DecompressionStream` (`brotli-shim.ts`) so the `'brotli'` format is a Wasm brotli (brotli-wasm, the Rust `brotli` crate) and every other format stays native. Decompression streams in bounded steps with a hard output cap (32 MiB by default), so a brotli bomb from a room member cannot fill the Worker. server-link-language seals each commit batch with it; the bundle stays as it is, because its hash is its address. Brotli is a standard format, so Node peers read what the shim writes. The Wasm loads on the first brotli stream only. Where brotli is native (Node, a later browser) the shim does not install.
11. RPC: `language.get` and `language.applyTemplate` are the only `language.*` methods; the native `neighbourhood.*` handlers (`join`, `publish`, telepresence) and `expression.*` run unchanged.
12. `language.applyTemplate` (`apply_template_and_publish` in `install.rs`) fetches the template's source once. It refuses a source with a `var happ = ` line (no conductor), then templates those same bytes. It saves the bundle in the web file store (`/ad4m-web/languages/<hash>/bundle.js`), publishes `{ bundle, meta }` through the language language and loads the bundle in this Worker. Boot does not reload the saved bundle: after a restart the language comes back only through an install by address from the store.
13. Limit: the meta that `applyTemplate` publishes is signed by this tab's agent, but the tab did not authenticate the template. It does not check who signed the template's meta. An installer that trusts that agent takes the trusted path and loads the bundle without re-templating it. An installer that does not trust that agent takes the templated path, as in item 8. This PR does not change the trust rule; it adds a producer of signed metas.

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/web/languages/mod.rs](../../../../rust-executor/src/web/languages/mod.rs): the channel, the per-language queues, `LANGUAGE_CALL_DEADLINE`.
- [rust-executor/src/web/languages/install.rs](../../../../rust-executor/src/web/languages/install.rs): install by address, trust paths, install records, the system-language load.
- [rust-executor/src/api/languages_ws_wasm.rs](../../../../rust-executor/src/api/languages_ws_wasm.rs): `language.get`, `language.applyTemplate`.
- [rust-executor/src/web/languages/language.rs](../../../../rust-executor/src/web/languages/language.rs): the typed calls `crate::languages` makes.
- [rust-executor/src/web/stubs/languages/](../../../../rust-executor/src/web/stubs/languages/): the wasm32 `LanguageController` and `Language`.
- [web-executor/js/local-language.ts](../../../../web-executor/js/local-language.ts), [web-executor/js/ad4m-host-shim.mjs](../../../../web-executor/js/ad4m-host-shim.mjs): local bundles and their `ad4m:host`.
- [web-executor/js/language-globals.ts](../../../../web-executor/js/language-globals.ts): the realm globals a bundle's module-level code expects.
- [rust-executor/src/web/boot.rs](../../../../rust-executor/src/web/boot.rs): `attach_link_language`, `detach_link_language`.
- [web-executor/js/brotli-shim.ts](../../../../web-executor/js/brotli-shim.ts): the brotli fallback; installed in [web-executor/js/browser-worker.ts](../../../../web-executor/js/browser-worker.ts).
- [web-executor/js/language-host.ts](../../../../web-executor/js/language-host.ts): the page side and its export table.
- [web-executor/AGENTS.md](../../../../web-executor/AGENTS.md): the JS exports and tests.

</details>
