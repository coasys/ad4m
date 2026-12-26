//! The store accepts format 2 of the key log only by its own `format-2` feature, never because
//! another crate of the same cargo build turned the core's feature on (cargo unifies features).
//! `src/lib.rs` also refuses to compile in that case; this test pins what the default build does.
#![cfg(not(feature = "format-2"))]

use ad4m_identity_core::{Event, FoldError, FormatError, KNOWS_FORMAT_2};
use serde_json::json;

#[test]
fn the_default_store_build_does_not_know_format_2() {
    assert!(!std::hint::black_box(KNOWS_FORMAT_2));
    let event = json!({"format": "coasys/2", "seq": 2, "op": "guard", "recovery": "Qmx"});
    let FoldError::Format(err) = Event::from_json(&event).unwrap_err() else {
        panic!("not a format error");
    };
    assert_eq!(
        err,
        FormatError::Version {
            format: "coasys/2".into(),
            seq: Some(2)
        }
    );
}
