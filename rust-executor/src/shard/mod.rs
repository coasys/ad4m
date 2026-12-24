//! Space shards: the perspective, not the executor instance, is the unit a hosted fleet places,
//! routes to and moves. The design is `mental-models/agents/executor/space-shards.md`.
//!
//! This module is the executor's half: the write gate of one perspective ([`gate`], checked in
//! `HandlerMap::dispatch`) and the export, import and release of one perspective
//! ([`transfer`], the `shard.*` methods of `api/shard_ws.rs`), and the drop of copies that moved
//! away while the executor was down ([`reconcile`]). The directory records where each
//! perspective is ([`crate::directory`] `ShardView`), the gateway routes each call by it
//! ([`crate::gateway::shard`]), and [`mover`] runs a move across the two.

pub mod delta;
pub mod gate;
pub mod mover;
pub mod reconcile;
pub mod rpc;
pub mod transfer;
