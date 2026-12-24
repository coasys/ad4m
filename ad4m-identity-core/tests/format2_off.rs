//! Without the `format-2` feature, a build refuses format 2 as a later format: the store, the
//! executor and the wallet are such builds. The same input is what a format-1 fold of the
//! origin branch sees (`docs-src/identity/format-2-guardian-check.md`).
#![cfg(not(feature = "format-2"))]

use ad4m_identity_core::{Event, FoldError, FormatError};
use serde_json::json;

#[test]
fn a_build_without_format_2_names_it_as_a_later_format() {
    for op in [
        json!({"op": "guard", "recovery": "Qmx"}),
        json!({"op": "rotate", "x": 1.5}),
    ] {
        let mut value = json!({"format": "coasys/2", "seq": 2});
        for (k, v) in op.as_object().unwrap() {
            value[k] = v.clone();
        }
        let FoldError::Format(err) = Event::from_json(&value).unwrap_err() else {
            panic!("not a format error");
        };
        assert_eq!(
            err,
            FormatError::Version {
                format: "coasys/2".into(),
                seq: Some(2)
            }
        );
        assert_eq!(err.later_format(), Some((2, "coasys/2".to_string())));
    }
}
