//! The copies a tenant executor keeps of perspectives that live elsewhere.
//!
//! A move ends with `shard.release` on the source. An executor killed between the directory's
//! finish and that release comes back with the perspective's row in its database and opens it:
//! a copy no call reaches, and a stale one the day the perspective moves back (an import never
//! merges). The node agent checks every executor it starts: it lists the perspectives the
//! executor holds, asks the directory where each one is, and has the executor drop (`shard.release`)
//! the ones the directory has placed on another instance. A shard that is `moving`, to or from
//! this instance, is left alone: the mover decides it.
//!
//! The other direction, for an instance restored from a snapshot (a failover, a move from a
//! snapshot): a shard that moved onto the instance after the snapshot is on no node, and the
//! directory still places it there. The node agent lists the shards the directory places on the
//! instance and tells it (`LoseShard`, guarded by the epoch it read) about each one the executor
//! does not hold: the shard turns `lost` and the gateway answers `410` for it.

use super::rpc::ShardRpc;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, ShardState};
use serde_json::{json, Value};
use std::time::Duration;

const CALL_LIMIT: Duration = Duration::from_secs(60);
const DIRECTORY_DEADLINE_MS: u32 = 10_000;

/// What a start-time reconcile did, by perspective uuid.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Reconciled {
    /// Held here, placed on another instance: dropped from the executor.
    pub dropped: Vec<String>,
    /// Placed here, held by the executor no more: marked lost in the directory.
    pub lost: Vec<String>,
}

/// Drops from the executor of `instance` (listening on `api_port`) every perspective the
/// directory places on another instance. When `restored` (the executor started from a
/// snapshot), also marks lost every shard the directory places on `instance` that the executor
/// does not hold.
pub async fn reconcile(
    directory: &DirectoryClient,
    instance: &str,
    api_port: u16,
    admin_credential: &str,
    restored: bool,
) -> Result<Reconciled, String> {
    let url = format!(
        "ws://127.0.0.1:{api_port}/api/v1/ws?token={}",
        urlencoding::encode(admin_credential)
    );
    let mut socket = ShardRpc::open(&url).await?;
    let result = reconcile_on(&mut socket, directory, instance, restored).await;
    socket.close().await;
    result
}

async fn reconcile_on(
    socket: &mut ShardRpc,
    directory: &DirectoryClient,
    instance: &str,
    restored: bool,
) -> Result<Reconciled, String> {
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
    let mut done = Reconciled::default();
    for uuid in &uuids {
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
                done.dropped.push(uuid.clone());
            }
        }
    }
    if restored {
        let placed = match directory
            .send(
                DirectoryRequest::ShardsOn {
                    instance: instance.to_string(),
                },
                DIRECTORY_DEADLINE_MS,
            )
            .await
            .map_err(|e| format!("list the shards on {instance}: {e}"))?
        {
            DirectoryReply::Shards(shards) => shards,
            other => return Err(format!("the directory answered ShardsOn with {other:?}")),
        };
        for shard in placed {
            if shard.state != ShardState::Placed || uuids.contains(&shard.perspective) {
                continue;
            }
            match directory
                .send(
                    DirectoryRequest::LoseShard {
                        perspective: shard.perspective.clone(),
                        instance: instance.to_string(),
                        epoch: shard.epoch,
                    },
                    DIRECTORY_DEADLINE_MS,
                )
                .await
                .map_err(|e| format!("mark {} lost: {e}", shard.perspective))?
            {
                DirectoryReply::Shard(_) => done.lost.push(shard.perspective),
                // The shard moved or was removed since the list: not lost.
                DirectoryReply::Refused(_) => {}
                other => return Err(format!("the directory answered LoseShard with {other:?}")),
            }
        }
    }
    Ok(done)
}
