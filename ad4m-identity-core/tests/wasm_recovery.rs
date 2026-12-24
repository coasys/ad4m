//! The format-2 wasm-bindgen exports (`foldWith`, `importWith`, `verifyRecover`, `policyHash`,
//! `approvalBytes`) give the answers of the shared vectors `guard.json` and `recover.json`
//! (wasm32 + features `wasm` and `format-2`).
#![cfg(all(target_arch = "wasm32", feature = "wasm", feature = "format-2"))]

use ad4m_identity_core::wasm::{approval_bytes, policy_hash, KelChainJs};
use ad4m_identity_core::{verify_signed, RecoverStatement, APPROVAL_DOMAIN};
use serde_json::{json, Value};
use wasm_bindgen::JsValue;
use wasm_bindgen_test::wasm_bindgen_test;

fn js(value: &Value) -> JsValue {
    js_sys::JSON::parse(&value.to_string()).unwrap()
}

fn rust(value: &JsValue) -> Value {
    serde_json::from_str(&js_sys::JSON::stringify(value).unwrap().as_string().unwrap()).unwrap()
}

fn pinned(code: &Value) -> Value {
    let mut out = serde_json::Map::new();
    for key in ["code", "reason", "format"] {
        if let Some(v) = code.get(key) {
            out.insert(key.into(), v.clone());
        }
    }
    Value::Object(out)
}

fn recover_vector() -> Value {
    serde_json::from_str(include_str!("../vectors/recover.json")).unwrap()
}

fn guard_vector() -> Value {
    serde_json::from_str(include_str!("../vectors/guard.json")).unwrap()
}

#[wasm_bindgen_test]
fn fold_with_matches_the_recover_vector() {
    let file = recover_vector();
    let handle = KelChainJs::fold_with(js(&file["events"]), js(&file["guardians"])).unwrap();
    assert_eq!(json!(handle.hashes()), file["hashes"]);
    assert_eq!(rust(&handle.state().unwrap()), file["state"]);
    // The plain fold refuses a log with a recover: nobody checked the approvals.
    let err = KelChainJs::fold(js(&file["events"])).err().unwrap();
    assert_eq!(rust(&err)["reason"], "ApprovalsUnchecked");
    // A guardian key revoked after the head the approval names does not end the approval.
    let later = &file["alsoAccepted"][0];
    assert!(KelChainJs::fold_with(js(&later["events"]), js(&later["guardians"])).is_ok());
}

#[wasm_bindgen_test]
fn fold_with_refuses_every_forged_variant_of_the_vector() {
    let file = recover_vector();
    assert!(!file["refused"].as_array().unwrap().is_empty());
    for case in file["refused"].as_array().unwrap() {
        let err = match KelChainJs::fold_with(js(&case["events"]), js(&case["guardians"])) {
            Ok(_) => panic!("{} folds", case["name"]),
            Err(e) => rust(&e),
        };
        assert_eq!(pinned(&err), pinned(&case["error"]), "{}", case["name"]);
    }
    // Guardian logs that are no object of event arrays are malformed, not a policy error.
    let events = &file["events"];
    for bad in [json!([]), json!({"did:scid:coasys:1:x": 1})] {
        let err = KelChainJs::fold_with(js(events), js(&bad)).err().unwrap();
        assert_eq!(rust(&err)["code"], "malformed");
    }
}

#[wasm_bindgen_test]
fn import_with_appends_the_recover_and_changes_nothing_when_it_fails() {
    let file = recover_vector();
    let events = file["events"].as_array().unwrap();
    let (last, owner) = events.split_last().unwrap();
    let mut handle = KelChainJs::fold(js(&json!(owner))).unwrap();
    let before = rust(&handle.state().unwrap());
    let head = rust(&handle.head().unwrap());
    // A forged variant is refused and the handle stays as it was.
    let case = &file["refused"][0];
    let forged = case["events"].as_array().unwrap().last().unwrap().clone();
    let err = KelChainJs::import_with(&mut handle, js(&json!([forged])), js(&case["guardians"]))
        .err()
        .unwrap();
    assert_eq!(pinned(&rust(&err)), pinned(&case["error"]));
    assert_eq!(rust(&handle.state().unwrap()), before);
    assert_eq!(rust(&handle.head().unwrap()), head);
    // The honest one appends.
    let outcome =
        KelChainJs::import_with(&mut handle, js(&json!([last])), js(&file["guardians"])).unwrap();
    assert_eq!(rust(&outcome)["kind"], "appended");
    assert_eq!(json!(handle.hashes()), file["hashes"]);
    assert_eq!(rust(&handle.state().unwrap()), file["state"]);
}

#[wasm_bindgen_test]
fn verify_recover_checks_the_guardians_logs_of_a_folded_log() {
    let file = recover_vector();
    let handle = KelChainJs::fold_with(js(&file["events"]), js(&file["guardians"])).unwrap();
    handle.verify_recover(js(&file["guardians"])).unwrap();
    // A guardian key revoked after the head: still valid.
    let later = &file["alsoAccepted"][0];
    handle.verify_recover(js(&later["guardians"])).unwrap();
    // A guardian log that is not given.
    let missing = file["refused"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["error"]["reason"] == "GuardianLogUnavailable")
        .unwrap();
    let err = handle
        .verify_recover(js(&missing["guardians"]))
        .err()
        .unwrap();
    assert_eq!(pinned(&rust(&err)), pinned(&missing["error"]));
    // A guardian key that had ended at the head the approval names: another log, other approvals.
    let ended = file["refused"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["error"]["reason"] == "GuardianKeyRevoked")
        .unwrap();
    let folded = KelChainJs::fold_with(js(&ended["events"]), js(&ended["guardians"]));
    assert_eq!(
        pinned(&rust(&folded.err().unwrap())),
        pinned(&ended["error"])
    );
}

#[wasm_bindgen_test]
fn policy_hash_matches_the_guard_vector() {
    let file = guard_vector();
    let hash = policy_hash(js(&file["policy"])).unwrap();
    assert_eq!(json!(hash), file["policyHash"]);
    let rot = &file["rotateWithRecovery"];
    assert_eq!(
        json!(policy_hash(js(&rot["policy"])).unwrap()),
        rot["policyHash"]
    );
    // The guard of the vector carries it.
    let handle = KelChainJs::fold(js(&file["events"])).unwrap();
    assert_eq!(
        rust(&handle.state().unwrap())["recovery"],
        file["policyHash"]
    );
    // A rotate with `recovery` replaces it at once.
    let rotated = KelChainJs::fold(js(&rot["events"])).unwrap();
    assert_eq!(
        rust(&rotated.state().unwrap())["recovery"],
        rot["policyHash"]
    );
    // A policy with an unknown member is malformed.
    let mut bad = file["policy"].clone();
    bad["extra"] = json!(1);
    assert_eq!(
        rust(&policy_hash(js(&bad)).err().unwrap())["code"],
        "malformed"
    );
}

#[wasm_bindgen_test]
fn approval_bytes_are_what_the_guardians_device_key_signed() {
    let file = recover_vector();
    let events = file["events"].as_array().unwrap();
    let recover = events.last().unwrap();
    let owner = KelChainJs::fold(js(&json!(&events[..events.len() - 1]))).unwrap();
    let prev = owner.hashes().last().unwrap().clone();
    let scid = owner.id();
    for approval in recover["approvals"].as_array().unwrap() {
        let did = approval["guardian"].as_str().unwrap();
        let statement = json!({
            "scid": scid,
            "prev": prev,
            "newMaster": recover["newMaster"],
            "next": recover["next"],
            "guardian": did,
            "guardianHead": approval["head"],
            "nonce": approval["nonce"],
            "vrc": approval["vrc"]["id"],
        });
        let bytes = approval_bytes(js(&statement)).unwrap();
        // The same bytes as the Rust function gives.
        let typed: RecoverStatement = serde_json::from_value(statement.clone()).unwrap();
        assert_eq!(bytes, ad4m_identity_core::approval_bytes(&typed).unwrap());
        // The guardian's key `d1` verifies them, in the domain of approvals.
        let guardian = KelChainJs::fold(js(&json!(file["guardians"][did]))).unwrap();
        let state = rust(&guardian.state().unwrap());
        let key = state["keys"]["d1"]["sign"].as_str().unwrap().to_string();
        let sig = bs58::decode(approval["sig"].as_str().unwrap())
            .into_vec()
            .unwrap();
        assert!(verify_signed(APPROVAL_DOMAIN, &typed, &key, &sig), "{did}");
        // Another head, another bytes.
        let mut other = statement;
        other["guardianHead"]["seq"] = json!(other["guardianHead"]["seq"].as_u64().unwrap() + 1);
        assert_ne!(bytes, approval_bytes(js(&other)).unwrap());
    }
    // A statement with a member missing is malformed.
    let err = approval_bytes(js(&json!({"scid": scid}))).err().unwrap();
    assert_eq!(rust(&err)["code"], "malformed");
}
