//! The methods the SDK knows that the web executor does not serve, registered
//! so each answers a clear 501 ("not supported in the web executor") instead
//! of 404 "Unknown type". A method name a caller could never have known stays
//! 404; a real method the web executor lacks says so.
//!
//! The list is `core/src/generated/api/RpcMethods.ts` minus what the wasm
//! handler map registers (`api/mod_wasm.rs`): agent.*, perspective.*,
//! neighbourhood.*, language.get, language.applyTemplate,
//! runtime.linkLanguageTemplates and expression.* (but the interactions) are real, and
//! `events.watch`/`events.unwatch` are served by the socket reader, not the
//! map. A new method the SDK gains registers here until the web executor
//! serves it.

use serde_json::Value;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsFn, WsRpcError};
use crate::types::RequestContext;
use std::sync::Arc;

/// Every method name the handler map does not implement in the web executor.
/// `pub` so the link-test asserts the map holds exactly these beside the web
/// set — a name dropped here would answer 404 again, the bug this file fixes.
pub const UNSUPPORTED: &[&str] = &[
    // agent.* (key-login signing: no did:scid identity in the tab)
    "agent.signSessionStatement",
    // ai.* (no model service, endpoints, transcription or agent sessions)
    "ai.addEndpoint",
    "ai.addModel",
    "ai.addTask",
    "ai.deleteUpstreamModel",
    "ai.detectEndpoints",
    "ai.discoverModels",
    "ai.embed",
    "ai.endpoints",
    "ai.getDefaultModel",
    "ai.localHardware",
    "ai.localInstall",
    "ai.localPlan",
    "ai.localRemove",
    "ai.localStart",
    "ai.localStatus",
    "ai.localStop",
    "ai.modelStatus",
    "ai.models",
    "ai.prompt",
    "ai.pullModel",
    "ai.removeEndpoint",
    "ai.removeModel",
    "ai.removeTask",
    "ai.sessionCancel",
    "ai.sessionCreate",
    "ai.sessionDelete",
    "ai.sessionList",
    "ai.sessionMessages",
    "ai.sessionSend",
    "ai.sessionUpdate",
    "ai.setDefaultModel",
    "ai.tasks",
    "ai.transcriptionClose",
    "ai.transcriptionOpen",
    "ai.updateEndpoint",
    "ai.updateModel",
    "ai.updateTask",
    // data.* (the chunked data-folder export/import stream: no web path)
    "data.exportChunk",
    "data.exportPrepare",
    "data.importBegin",
    "data.importChunk",
    "data.importCommit",
    // expression.* interactions (the language host's export table has no
    // interaction dispatch; get/getMany/getRaw/create are real)
    "expression.interact",
    "expression.interactions",
    // host.* (tenant hosting: the tab hosts nobody)
    "host.createInvite",
    "host.info",
    "host.join",
    "host.joinStatus",
    "host.leave",
    "host.listInvites",
    "host.policy",
    "host.removeTenant",
    "host.revokeInvite",
    "host.setPolicy",
    "host.tenants",
    "host.usage",
    // hosting.* (no hosting service)
    "hosting.info",
    "hosting.requestPayment",
    "hosting.setHotWallet",
    "hosting.wallet",
    "hosting.walletHistory",
    // identity.* (no did:scid identity service, key log, inbox or custody)
    "identity.acceptJoin",
    "identity.cancelJoin",
    "identity.claimOffer",
    "identity.cosignIncept",
    "identity.custodyStatus",
    "identity.deleteRequest",
    "identity.devices",
    "identity.endPrepared",
    "identity.inbox",
    "identity.inboxAck",
    "identity.inboxPut",
    "identity.inboxSealed",
    "identity.joinStatus",
    "identity.keyOwner",
    "identity.log",
    "identity.offers",
    "identity.openOffer",
    "identity.postRequest",
    "identity.prepareDevice",
    "identity.publish",
    "identity.record",
    "identity.recordPut",
    "identity.rekey",
    "identity.requests",
    "identity.resetLog",
    "identity.resolve",
    "identity.signHolderFact",
    "identity.status",
    "identity.unlinkSelf",
    "identity.unwrapRecordKey",
    // language.* (install-by-address reads and templates run; publishing,
    // removal, meta/source reads and settings writes have no web path)
    "language.all",
    "language.applyTemplateLocal",
    "language.meta",
    "language.publish",
    "language.remove",
    "language.source",
    "language.writeSettings",
    // perspective.* (agent sessions run in the native executor only)
    "perspective.runAgent",
    // runtime.* (admin, config file, import/export, friends, notifications,
    // metrics, restart and Unyt calls have no web path)
    "runtime.addFriends",
    "runtime.addHcAgentInfos",
    "runtime.addLinkLanguageTemplates",
    "runtime.computeLog",
    "runtime.config",
    "runtime.createNotification",
    "runtime.deleteNotification",
    "runtime.exportData",
    "runtime.freeHostingEnabled",
    "runtime.friendStatus",
    "runtime.friends",
    "runtime.grantNotification",
    "runtime.hcAgentInfos",
    "runtime.hostRates",
    "runtime.importData",
    "runtime.inbox",
    "runtime.info",
    "runtime.logFilter",
    "runtime.logTail",
    "runtime.networkMetrics",
    "runtime.notifications",
    "runtime.openLink",
    "runtime.outbox",
    "runtime.quit",
    "runtime.removeFriends",
    "runtime.removeLinkLanguageTemplates",
    "runtime.restart",
    "runtime.restartHolochain",
    "runtime.sendFriendMessage",
    "runtime.setConfig",
    "runtime.setFreeHostingEnabled",
    "runtime.setHostRates",
    "runtime.setLogFilter",
    "runtime.setStatus",
    "runtime.setUnytMembraneProof",
    "runtime.tlsDomain",
    "runtime.unytAgentKey",
    "runtime.unytCommit",
    "runtime.unytHotAgentPubkey",
    "runtime.unytIncomingProposals",
    "runtime.unytInitializeNetwork",
    "runtime.unytJoin",
    "runtime.unytReinstallDna",
    "runtime.unytReset",
    "runtime.unytSendHot",
    "runtime.unytStatus",
    "runtime.unytVersionInfo",
    "runtime.unytWalletBalance",
    "runtime.unytWalletHistory",
    "runtime.updateNotification",
    "runtime.verifySignature",
    // sfu.* (no SFU client in the tab)
    "sfu.addIceCandidate",
    "sfu.callAnswerServerOffer",
    "sfu.callJoin",
    "sfu.callLeave",
    "sfu.callRestartIce",
    "sfu.callResume",
    "sfu.callSetQualityPreference",
    "sfu.cascadeStatus",
    "sfu.ensureMembership",
    "sfu.getConfig",
    "sfu.listRooms",
    "sfu.qualityPreferences",
    "sfu.sendData",
    "sfu.servesAllMembers",
    "sfu.setConfig",
    "sfu.sfuPeerForNeighbourhood",
    "sfu.sfuPeersForNeighbourhood",
    "sfu.startRoom",
    "sfu.status",
    "sfu.stopRoom",
    // user.* (key sessions and multi-user management: the tab is the operator)
    "user.credits",
    "user.currentSession",
    "user.endAllSessions",
    "user.freeAccess",
    "user.list",
    "user.loginWithKey",
    "user.logout",
    "user.multiUserEnabled",
    "user.redeemCode",
    "user.renewSession",
    "user.revokeAllSessions",
    "user.sessionChallenge",
    "user.setMultiUserEnabled",
    "user.wallet",
];

async fn not_supported(name: &'static str) -> Result<Value, WsRpcError> {
    Err(WsRpcError::not_implemented(format!(
        "{name} is not supported in the web executor"
    )))
}

fn unsupported(name: &'static str) -> impl WsFn {
    move |_: Value, _: Arc<RequestContext>| not_supported(name)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    for &name in UNSUPPORTED {
        // A method that always refuses holds no data and asks nothing of the
        // caller, so every caller may reach the refusal.
        map.method::<NoParams, Value>(name, unsupported(name))
            .guard(Guard::Open);
    }
}
