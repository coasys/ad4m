//! Phase A1: `rt::fs` writes through to a page-given file store (IndexedDB in a browser) and
//! `restore` loads that store back into the map at boot. The store here is a JS fake with
//! the same three methods the IndexedDB store has (`load`, `put`); it keeps every `put` in
//! call order, so the test sees what reached the store and in which order.
//!
//! One test function: the store is a per-Worker global that is attached once.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
export function fakeStore(initial, failPath, slowPath) {
  const puts = [];
  let release = () => {};
  return {
    puts,
    release() { release(); },
    load() {
      return Promise.resolve(initial.map(([p, s]) => [p, new TextEncoder().encode(s)]));
    },
    put(path, bytes) {
      puts.push([path, new TextDecoder().decode(bytes)]);
      if (path === failPath) return Promise.reject(new Error('quota exceeded'));
      if (path === slowPath) return new Promise((resolve) => { release = resolve; });
      return new Promise((resolve) => setTimeout(resolve, 1));
    },
  };
}
export function putsOf(store) { return JSON.stringify(store.puts); }
export function release(store) { store.release(); }
export function tick(ms) { return new Promise((resolve) => setTimeout(resolve, ms)); }
export function badStore() { return { load() { return Promise.resolve([['/x', 'not bytes']]); }, put() { return Promise.resolve(); } }; }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store(initial: JsValue, fail_path: &str, slow_path: &str) -> js_sys::Object;
    fn release(store: &js_sys::Object);
    fn tick(ms: u32) -> js_sys::Promise;
    #[wasm_bindgen(js_name = putsOf)]
    fn puts_of(store: &js_sys::Object) -> String;
    #[wasm_bindgen(js_name = badStore)]
    fn bad_store() -> js_sys::Object;
}

fn initial(entries: &[(&str, &str)]) -> JsValue {
    let array = js_sys::Array::new();
    for (path, text) in entries {
        array.push(&js_sys::Array::of2(&(*path).into(), &(*text).into()));
    }
    array.into()
}

#[wasm_bindgen_test]
async fn files_restore_from_the_store_and_write_through_in_order() {
    // Not persistent before a store is attached: flush has nothing to wait for.
    assert!(!fs::is_persistent());
    fs::flush().await.unwrap();

    // A store whose entry is not bytes is refused, and nothing is attached.
    let err = fs::restore(bad_store()).await.unwrap_err();
    assert!(err.contains("/x"), "{err}");
    assert!(!fs::is_persistent());

    // A file written before restore is kept (the store wins on the same path) and written
    // through once the store is attached.
    fs::write("/ad4m-web/early.json", "early").unwrap();

    let store = fake_store(
        initial(&[
            ("/ad4m-web/agent.json", "{\"did\":\"did:key:z6Mk\"}"),
            ("/ad4m-web/profile.json", "{}"),
        ]),
        "/ad4m-web/full.json",
        "/ad4m-web/slow.json",
    );
    let restored = fs::restore(store.clone()).await.unwrap();
    assert_eq!(restored, 2);
    assert!(fs::is_persistent());
    assert_eq!(
        fs::read_to_string("/ad4m-web/agent.json").unwrap(),
        "{\"did\":\"did:key:z6Mk\"}"
    );
    assert!(fs::exists("/ad4m-web/profile.json").unwrap());
    assert_eq!(fs::read_to_string("/ad4m-web/early.json").unwrap(), "early");

    // A second restore is refused: one store per Worker.
    assert!(fs::restore(fake_store(initial(&[]), "", "")).await.is_err());

    // Writes reach the store in call order, synchronously started.
    fs::write("/ad4m-web/agent.json", "v2").unwrap();
    fs::write("/ad4m-web/profile.json", "p2").unwrap();
    fs::write("/ad4m-web/agent.json", "v3").unwrap();
    // The map answers at once, before the store finished.
    assert_eq!(fs::read_to_string("/ad4m-web/agent.json").unwrap(), "v3");
    assert_eq!(
        puts_of(&store),
        r#"[["/ad4m-web/early.json","early"],["/ad4m-web/agent.json","v2"],["/ad4m-web/profile.json","p2"],["/ad4m-web/agent.json","v3"]]"#
    );
    fs::flush().await.unwrap();

    // A failed put surfaces at the next flush, once, with its path.
    fs::write("/ad4m-web/full.json", "x").unwrap();
    let err = fs::flush().await.unwrap_err();
    assert!(err.contains("/ad4m-web/full.json"), "{err}");
    assert!(err.contains("quota exceeded"), "{err}");
    fs::flush().await.unwrap();

    // Settled puts are not kept: only unsettled ones are tracked.
    for i in 0..50 {
        fs::write("/ad4m-web/agent.json", format!("v{i}")).unwrap();
    }
    wasm_bindgen_futures::JsFuture::from(tick(30))
        .await
        .unwrap();
    assert_eq!(fs::unsettled_puts(), 0);

    // Two concurrent flushes both wait for a put in flight (the second does not return Ok
    // while the first holds it), and a failure is reported once.
    fs::write("/ad4m-web/slow.json", "s").unwrap();
    fs::write("/ad4m-web/full.json", "y").unwrap();
    let done = std::rc::Rc::new(std::cell::RefCell::new(Vec::new()));
    for _ in 0..2 {
        let done = done.clone();
        wasm_bindgen_futures::spawn_local(async move {
            let r = fs::flush().await;
            done.borrow_mut().push(r);
        });
    }
    wasm_bindgen_futures::JsFuture::from(tick(30))
        .await
        .unwrap();
    assert!(
        done.borrow().is_empty(),
        "a flush returned with a put in flight"
    );
    assert_eq!(fs::unsettled_puts(), 1);
    release(&store);
    wasm_bindgen_futures::JsFuture::from(tick(30))
        .await
        .unwrap();
    let done = done.borrow();
    assert_eq!(done.len(), 2);
    assert_eq!(done.iter().filter(|r| r.is_err()).count(), 1, "{done:?}");
    fs::flush().await.unwrap();
}
