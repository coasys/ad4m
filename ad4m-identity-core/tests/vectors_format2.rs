//! The vectors of format 2 (`vectors/guard.json`, `vectors/recover.json`), recomputed from their
//! inputs. They sit beside the format-1 vectors and run on native and on wasm32-unknown-unknown
//! (`--features wasm,build,format-2`). Regenerate after an intended change with
//! `AD4M_IDENTITY_WRITE_VECTORS=1 cargo test -p ad4m-identity-core --all-features --test vectors_format2`.
#![cfg(all(feature = "build", feature = "format-2"))]

mod format2;

#[cfg(target_arch = "wasm32")]
use wasm_bindgen_test::wasm_bindgen_test as test;

const FILES: &[(&str, &str)] = &[
    ("guard", include_str!("../vectors/guard.json")),
    ("recover", include_str!("../vectors/recover.json")),
];

#[test]
fn every_format_2_vector_file_holds() {
    for (name, text) in FILES {
        let file: serde_json::Value = serde_json::from_str(text).unwrap();
        format2::check_format2_vector(name, &file);
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[test]
fn format_2_vectors_are_fresh() {
    let write = std::env::var_os("AD4M_IDENTITY_WRITE_VECTORS").is_some();
    let built = [
        ("guard", format2::build_guard_vector()),
        ("recover", format2::build_recover_vector()),
    ];
    for (name, value) in built {
        let text = serde_json::to_string_pretty(&value).unwrap() + "\n";
        let path = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("vectors")
            .join(format!("{name}.json"));
        if write {
            std::fs::write(&path, &text).unwrap();
        } else {
            let committed = std::fs::read_to_string(&path)
                .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
            assert_eq!(
                committed, text,
                "{name}.json is stale: regenerate with AD4M_IDENTITY_WRITE_VECTORS=1"
            );
        }
    }
}
