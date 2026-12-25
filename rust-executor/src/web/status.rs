//! What Connect's "ADAM status" panel asks the Worker's `call` ops for. These
//! answers go around the RPC layer (`dispatch`, `connect`): a locked reload
//! asks them while the boot's storage wait still queues RPC frames, so nothing
//! here may wait on `boot` having run or on the agent being unlocked.

use serde_json::json;

use super::boot;

/// The main agent's file as it sits on `rt::fs`: `{"initialized": bool, "did":
/// string|null}`, without the agent service (it does not exist before `boot`,
/// and this answers before `boot` all the same). `initialized` says whether
/// Connect shows create or unlock; `did` names the agent either way.
pub fn agent_peek() -> String {
    let agent_file = format!("{}/ad4m/agent.json", boot::VIRTUAL_APP_PATH);
    let peek = crate::rt::fs::read_to_string(&agent_file)
        .ok()
        .and_then(|text| {
            serde_json::from_str::<serde_json::Value>(&text)
                .ok()
                .map(|agent| {
                    json!({
                        "initialized": true,
                        "did": agent.get("did").and_then(|did| did.as_str()),
                    })
                })
        })
        .unwrap_or_else(|| json!({ "initialized": false, "did": null }));
    peek.to_string()
}

/// One JSON object for the panel's executor fields: `version` and `commit` of
/// this build (`runtime.info`'s answers on native), and `languages`, every
/// language the boot plan or an install record knows, as
/// `install::languages_status` lists them.
pub fn executor_status() -> String {
    json!({
        "version": crate::globals::AD4M_VERSION.as_str(),
        "commit": crate::globals::AD4M_COMMIT.as_deref().unwrap_or(""),
        "languages": crate::language_host::install::languages_status(),
    })
    .to_string()
}
