//! The boot restore gives the Worker's event loop a turn between slices (Lal, #2198 P1).
//! A host task (`setTimeout(0)`, a macrotask like a worker message) queued before a
//! multi-slice restore must run before the restore completes. Before the fix the slice
//! boundary awaited `sleep(Duration::ZERO)`, which is ready at once on wasm32, so every
//! slice ran in the same poll and the host task ran only after the whole restore.
#![cfg(target_arch = "wasm32")]

use rust_executor::perspectives::sparql_store::{RowReceipt, SparqlStore};
use rust_executor::rt::time::{sleep, yield_now};
use rust_executor::types::{ExpressionProof, Link, LinkExpression, LinkStatus};
use std::cell::{Cell, RefCell};
use std::rc::Rc;
use std::time::Duration;
use wasm_bindgen::closure::Closure;
use wasm_bindgen::prelude::wasm_bindgen;
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen]
extern "C" {
    #[wasm_bindgen(js_name = setTimeout)]
    fn set_timeout(handler: &js_sys::Function, ms: i32) -> JsValue;
}

/// Queues a host macrotask that sets the returned flag.
fn queue_host_task() -> Rc<Cell<bool>> {
    let ran = Rc::new(Cell::new(false));
    let flag = ran.clone();
    let cb = Closure::once_into_js(move || flag.set(true));
    set_timeout(cb.unchecked_ref(), 0);
    ran
}

fn link(n: usize) -> LinkExpression {
    LinkExpression {
        author: "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".into(),
        timestamp: "2026-12-10T00:00:00.000Z".into(),
        data: Link {
            source: "test://interleave/s".into(),
            predicate: Some("test://interleave/p".into()),
            target: format!("test://interleave/t{n}"),
        },
        proof: ExpressionProof {
            key: "#key".into(),
            signature: "00".into(),
            anchor: None,
        },
        status: Some(LinkStatus::Shared),
    }
}

#[wasm_bindgen_test]
async fn a_zero_sleep_does_not_yield_but_yield_now_does() {
    let ran = queue_host_task();
    sleep(Duration::ZERO).await;
    assert!(!ran.get(), "sleep(ZERO) is ready at once on wasm32");
    yield_now().await;
    assert!(ran.get(), "yield_now gives the host event loop a turn");
}

#[wasm_bindgen_test]
async fn a_host_task_runs_between_restore_slices() {
    let store = SparqlStore::new(None).expect("in-memory store");
    let rows: Vec<_> = (0..5)
        .map(|n| (link(n), true, None, RowReceipt::Fresh))
        .collect();
    let ran = queue_host_task();
    // What the host task's flag read at each slice's progress report.
    let seen = Rc::new(RefCell::new(Vec::<(usize, bool)>::new()));
    let record = seen.clone();
    let probe = ran.clone();
    store
        .reload_rows_sliced(
            rows,
            Some(move |done: usize| record.borrow_mut().push((done, probe.get()))),
            Duration::ZERO,
        )
        .await
        .expect("sliced reload");
    let seen = seen.borrow().clone();
    // One row per slice: five slices, five reports.
    assert_eq!(
        seen.iter().map(|(d, _)| *d).collect::<Vec<_>>(),
        vec![1, 2, 3, 4, 5]
    );
    // Slice 1 ran before any yield; the host task ran at the first slice boundary,
    // so slice 2 (and every later one) saw it — strictly before the restore finished.
    assert_eq!(
        seen.iter().map(|(_, r)| *r).collect::<Vec<_>>(),
        vec![false, true, true, true, true],
        "the host task must run between slices 1 and 2"
    );
    assert_eq!(
        store
            .get_all_links(&rust_executor::perspectives::sparql_store::EvalStop::none())
            .expect("read")
            .len(),
        5
    );
}
