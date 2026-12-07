//! The `bot.*` WS RPC calls with their guards. The work is in `bots::service`, which shows a
//! caller other than the operator only the bots owned by the identity of the agent it acts as.
//!
//! `bot.setGrant`, `bot.grant` and `bot.list` are `Guard::Cap`, so the owner of a bot reaches
//! them from a managed session too. An app there or on the main agent may narrow or pause;
//! only the operator or a user's login widens (`bots::widens`) or revokes, which is final.
//! `bot.createAgent` and
//! `bot.log` take the operator or a grant on the main agent (`Guard::Executor`). A bot never
//! sets its own grant: no `bot.*` method is in any grant (`bots::reach`).

use std::sync::Arc;

use serde_json::Value;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};
use crate::agent::capabilities::{AGENT_READ_CAPABILITY, AGENT_UPDATE_CAPABILITY};
use crate::bots::service::{
    self, BotActivity, BotAgent, BotLogParams, BotParams, CreateBotParams, CreatedBot,
    SetGrantParams,
};
use crate::types::RequestContext;

fn parse<T: serde::de::DeserializeOwned>(params: Value) -> Result<T, WsRpcError> {
    serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {e}")))
}

fn answer<T: serde::Serialize>(value: T) -> Result<Value, WsRpcError> {
    Ok(serde_json::to_value(value)?)
}

async fn create_agent(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(service::create(parse(params)?).await?)
}

async fn set_grant(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(service::set_grant(parse(params)?, ctx).await?)
}

async fn grant(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(service::grant(parse(params)?, ctx).await?)
}

async fn list(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(service::list(ctx).await?)
}

async fn log(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    answer(service::activity(parse(params)?, ctx).await?)
}

/// The `bot.*` methods and their guards.
pub fn register_ws_handlers(map: &mut HandlerMap) {
    // Makes a managed agent and claims a bot offer with its key. A bot acts for a person, so
    // this takes `agent:UPDATE` (as `identity.openOffer`), never a sign-up's capability:
    // `user.create`'s is the anonymous caller's too. It does not check whose offer it is.
    map.method::<CreateBotParams, CreatedBot>("bot.createAgent", create_agent)
        .long()
        .guard(Guard::Executor(AGENT_UPDATE_CAPABILITY.clone()));
    // The owner's own session: the capability, then `bots::service` checks the owner (404)
    // and, for a change that widens or revokes, the operator or a login (403).
    map.method::<SetGrantParams, BotAgent>("bot.setGrant", set_grant)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // What a change of the grant starts from (its version): the same owner check.
    map.method::<BotParams, BotAgent>("bot.grant", grant)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    map.method::<NoParams, Vec<BotAgent>>("bot.list", list)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    map.method::<BotLogParams, Vec<BotActivity>>("bot.log", log)
        .read()
        .guard(Guard::Executor(AGENT_READ_CAPABILITY.clone()));
}
