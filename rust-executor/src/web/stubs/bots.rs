//! `crate::bots` on wasm32: the web executor runs no bots. `bot.*` is not registered, so no
//! managed agent can be made a bot and no session is one: [`classify`] and [`delivery`] give
//! native's answers for an agent that is not a bot.

use crate::api::guards::Guard;
use crate::api::ws_handler::WsRpcError;
use crate::db::BotRow;
use crate::types::RequestContext;
use serde_json::Value;

pub mod log {
    use crate::api::ws_handler::WsRpcError;

    /// Native's entry of an admitted bot call. Never built: [`super::admit`] admits none.
    pub enum Pending {}

    impl Pending {
        pub fn finish(self, _answer: Result<(), &WsRpcError>) {
            match self {}
        }
    }
}

/// No agent is a bot.
pub fn classify(_did: &str) -> Result<Option<BotRow>, WsRpcError> {
    Ok(None)
}

/// Refuses every call. Not reached: [`classify`] names no bot to check.
pub async fn admit(
    _bot: &BotRow,
    method: &str,
    _guard: &Guard,
    _params: &Value,
    _ctx: &RequestContext,
    _record: bool,
) -> Result<Option<log::Pending>, WsRpcError> {
    Err(WsRpcError::forbidden(format!(
        "{}: a bot may not call {method}",
        crate::web::stubs::NotAvailable("bots")
    )))
}

/// What a managed agent's event stream does with one event, as native names it.
pub enum Delivery {
    Send,
    Drop(&'static str),
    End,
}

/// Every event is sent: the agent is not a bot.
pub async fn delivery(_did: &str, _perspective: Option<&str>) -> Delivery {
    Delivery::Send
}
