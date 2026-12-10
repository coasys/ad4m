//! What the link probe reaches also runs: under Node, an in-memory SQLite database, an
//! in-memory Oxigraph store, and the handler map of the methods the web executor serves.
#![cfg(target_arch = "wasm32")]

use rust_executor::api::ws_handler::build_handler_map;
use rust_executor::db::Ad4mDb;
use rust_executor::perspectives::sparql_store::SparqlStore;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
fn sqlite_and_oxigraph_open_in_memory() {
    Ad4mDb::init_global_instance(":memory:").expect("SQLite opens :memory: on wasm32");
    SparqlStore::new(None).expect("Oxigraph opens in memory on wasm32");
}

#[wasm_bindgen_test]
fn the_handler_map_serves_the_ring_2_namespaces_only() {
    let map = build_handler_map();
    let methods: Vec<&str> = map.guards().into_iter().map(|(name, _)| name).collect();
    // agent_ws, perspectives_ws and perspective_instances_ws register ring 2;
    // expressions_ws the native `expression.*` reads and creates; languages_ws
    // registers `language.get` and `language.applyTemplate`; neighbourhoods_ws
    // the `neighbourhood.*` handlers (S13 install-by-address and join),
    // runtime_ws `runtime.linkLanguageTemplates`, sfu_ws `sfu.getConfig` (mesh
    // calls on the stored ICE servers), ai_ws the `ai.*` handlers of the
    // configured endpoints (the `ai.local*`/`ai.session*` names stay
    // stubs), identity_ws `identity.status` alone. `unsupported_wasm` registers
    // every other SDK method as a 501 stub — including names inside these
    // namespaces (`language.publish`, `perspective.runAgent`), which is why
    // "outside the set" reads by namespace minus the stub table. Anything
    // else still answers 404 (api/mod_wasm.rs).
    let unsupported = rust_executor::api::unsupported_wasm::UNSUPPORTED;
    let outside: Vec<&&str> = methods
        .iter()
        .filter(|m| {
            !m.starts_with("agent.")
                && !m.starts_with("perspective.")
                && !m.starts_with("language.")
                && !m.starts_with("neighbourhood.")
                && !m.starts_with("expression.")
                && !m.starts_with("ai.")
                && **m != "runtime.linkLanguageTemplates"
                && **m != "sfu.getConfig"
                && **m != "identity.status"
                && !unsupported.contains(m)
        })
        .collect();
    assert!(
        outside.is_empty(),
        "methods outside the web set and the 501 table: {outside:?}"
    );
    for method in unsupported {
        assert!(methods.contains(method), "{method} lost its 501 stub");
    }
    // The real `language.*`: the other SDK names of the namespace are 501 stubs.
    let mut languages: Vec<&str> = methods
        .iter()
        .filter(|m| m.starts_with("language.") && !unsupported.contains(m))
        .copied()
        .collect();
    languages.sort();
    assert_eq!(languages, ["language.applyTemplate", "language.get"]);
    let mut expressions: Vec<&str> = methods
        .iter()
        .filter(|m| m.starts_with("expression.") && !unsupported.contains(m))
        .copied()
        .collect();
    expressions.sort();
    assert_eq!(
        expressions,
        [
            "expression.create",
            "expression.get",
            "expression.getMany",
            "expression.getRaw"
        ]
    );
    let identity: Vec<&str> = methods
        .iter()
        .filter(|m| m.starts_with("identity.") && !unsupported.contains(m))
        .copied()
        .collect();
    assert_eq!(identity, ["identity.status"]);
    // The calls the in-memory boot (S9) answers first, and the S13 installs.
    for method in [
        "agent.generate",
        "agent.status",
        "perspective.create",
        "perspective.addLink",
        "perspective.queryLinks",
        "perspective.querySparql",
        "language.get",
        "neighbourhood.publish",
        "neighbourhood.join",
        "runtime.linkLanguageTemplates",
        "sfu.getConfig",
        "expression.get",
        "expression.getMany",
        "expression.create",
        "identity.status",
    ] {
        assert!(methods.contains(&method), "{method} is not registered");
    }
}

/// Every SDK method is either served by the web handler map or answers 501:
/// the list is `RpcMethods.ts`, generated from the native handler map, so a
/// method the SDK gains cannot be forgotten in `UNSUPPORTED` (it would answer
/// 404 "Unknown type"). No second hand-written list.
#[wasm_bindgen_test]
fn every_sdk_method_is_served_or_answers_501() {
    let table = include_str!("../../core/src/generated/api/RpcMethods.ts");
    let sdk: Vec<&str> = table
        .lines()
        .skip_while(|l| !l.starts_with("export interface RpcMethods"))
        .skip(1)
        .take_while(|l| !l.starts_with('}'))
        .filter_map(|l| l.trim().strip_prefix('"')?.split('"').next())
        .collect();
    assert!(sdk.len() > 100, "parsed only {} SDK methods", sdk.len());
    let map = build_handler_map();
    let served: Vec<&str> = map.guards().into_iter().map(|(name, _)| name).collect();
    let unsupported = rust_executor::api::unsupported_wasm::UNSUPPORTED;
    // `events.watch`/`events.unwatch` are inline in the socket reader, not in the map.
    let missing: Vec<&&str> = sdk
        .iter()
        .filter(|m| !served.contains(m) && !m.starts_with("events."))
        .collect();
    assert!(
        missing.is_empty(),
        "SDK methods neither served nor in UNSUPPORTED (they answer 404): {missing:?}"
    );
    // The reverse: a stub for a name the SDK does not know would hide a 404.
    let stale: Vec<&&str> = unsupported.iter().filter(|m| !sdk.contains(m)).collect();
    assert!(
        stale.is_empty(),
        "UNSUPPORTED names unknown to the SDK: {stale:?}"
    );
}
