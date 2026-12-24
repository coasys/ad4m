//! The copies a tenant executor keeps of perspectives that live elsewhere.
//!
//! A move ends with `shard.release` on the source. An executor killed between the directory's
//! finish and that release comes back with the perspective's row in its database and opens it:
//! a copy no call reaches, and a stale one the day the perspective moves back (an import never
//! merges). The node agent checks every executor it starts: it lists the perspectives the
//! executor holds, asks the directory where each one is, and has the executor drop (`shard.release`)
//! the ones the directory has placed on another instance. A shard that is `moving`, to or from
//! this instance, is left alone: the mover decides it.

use super::rpc::ShardRpc;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, ShardState};
use serde_json::{json, Value};
use std::time::Duration;

const CALL_LIMIT: Duration = Duration::from_secs(60);
const DIRECTORY_DEADLINE_MS: u32 = 10_000;

/// Drops from the executor of `instance` (listening on `api_port`) every perspective the
/// directory places on another instance. Returns their uuids.
pub async fn drop_moved_away(
    directory: &DirectoryClient,
    instance: &str,
    api_port: u16,
    admin_credential: &str,
) -> Result<Vec<String>, String> {
    let url = format!(
        "ws://127.0.0.1:{api_port}/api/v1/ws?token={}",
        urlencoding::encode(admin_credential)
    );
    let mut socket = ShardRpc::open(&url).await?;
    let result = drop_on(&mut socket, directory, instance).await;
    socket.close().await;
    result
}

async fn drop_on(
    socket: &mut ShardRpc,
    directory: &DirectoryClient,
    instance: &str,
) -> Result<Vec<String>, String> {
    let held = socket
        .call("perspective.all", json!({}), CALL_LIMIT)
        .await?;
    let uuids: Vec<String> = held
        .as_array()
        .map(|all| {
            all.iter()
                .filter_map(|h| h["uuid"].as_str().map(str::to_string))
                .collect()
        })
        .unwrap_or_default();
    let mut dropped = Vec::new();
    for uuid in uuids {
        let reply = directory
            .send(
                DirectoryRequest::ResolveShard {
                    perspective: uuid.clone(),
                },
                DIRECTORY_DEADLINE_MS,
            )
            .await
            .map_err(|e| format!("ask where {uuid} is: {e}"))?;
        if let DirectoryReply::Shard(view) = reply {
            if view.state == ShardState::Placed && view.instance != instance {
                socket
                    .call("shard.release", json!({"uuid": uuid}), CALL_LIMIT)
                    .await
                    .map(|_: Value| ())
                    .map_err(|e| format!("drop {uuid}: {e}"))?;
                dropped.push(uuid);
            }
        }
    }
    Ok(dropped)
}
