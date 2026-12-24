//! The operator's move of one shard between two instances.
//!
//! 1. `BeginShardMove` (directory): the shard is `moving`, at the next epoch. Gateways hold the
//!    perspective's calls from here on.
//! 2. `shard.export` on the source: the perspective's write gate closes, the writes in flight
//!    finish, the store is checkpointed and archived.
//! 3. `shard.import` on the target: the archive is unpacked and the perspective opens.
//! 4. `FinishShardMove` (directory): the shard is on the target. Held calls go there.
//! 5. `shard.release` on the source: the perspective is removed there.
//!
//! A failure before step 4 opens the source's gate again and abandons the move: the shard stays
//! where it was. After step 4 the shard is on the target for good, and a failed release leaves
//! a copy on the source that no call reaches.

use super::rpc::ShardRpc;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, ShardView};
use serde::Serialize;
use serde_json::{json, Value};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// How long one call of a move may take.
const CALL_LIMIT: Duration = Duration::from_secs(60);
const DIRECTORY_DEADLINE_MS: u32 = 10_000;

/// The operator credential of an instance, to open its socket.
pub type Credentials = Arc<dyn Fn(&str) -> String + Send + Sync>;

pub struct Mover {
    pub directory: DirectoryClient,
    pub credentials: Credentials,
}

/// Where the time of a move went, in milliseconds.
#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ShardMoveReport {
    pub perspective: String,
    pub from: String,
    pub to: String,
    /// The source waited for writes in flight, with its gate closed.
    pub drain_ms: u64,
    /// The source checkpointed and archived the store.
    pub checkpoint_ms: u64,
    /// The whole `shard.export` call, as the mover saw it.
    pub export_ms: u64,
    /// The whole `shard.import` call.
    pub import_ms: u64,
    /// From `BeginShardMove` to `FinishShardMove`: how long gateways hold the perspective.
    pub held_ms: u64,
    pub release_ms: u64,
    pub total_ms: u64,
    pub archive_bytes: u64,
}

impl Mover {
    async fn ask(&self, request: DirectoryRequest) -> Result<DirectoryReply, String> {
        self.directory
            .send(request, DIRECTORY_DEADLINE_MS)
            .await
            .map_err(|e| e.to_string())
    }

    async fn shard_of(&self, perspective: &str) -> Result<ShardView, String> {
        match self
            .ask(DirectoryRequest::ResolveShard {
                perspective: perspective.to_string(),
            })
            .await?
        {
            DirectoryReply::Shard(view) => Ok(view),
            other => Err(format!("shard {perspective}: the directory said {other:?}")),
        }
    }

    /// The URL of an instance's executor socket, through its node's proxy.
    async fn socket_of(&self, instance: &str) -> Result<String, String> {
        let reply = self
            .ask(DirectoryRequest::Resolve {
                tenant: instance.to_string(),
            })
            .await?;
        let DirectoryReply::Placement(view) = reply else {
            return Err(format!("instance {instance}: the directory said {reply:?}"));
        };
        let proxy = view
            .proxy_url
            .filter(|_| view.node.is_some())
            .ok_or_else(|| format!("instance {instance} is not on a node that is ready"))?;
        Ok(format!(
            "{}/t/{instance}/api/v1/ws?token={}",
            proxy.replacen("http", "ws", 1),
            urlencoding::encode(&(self.credentials)(instance))
        ))
    }

    /// Opens the gate of `perspective` on `instance` again, on a socket of its own: the one the
    /// move used sat unread while the target worked, and the executor closes such a socket.
    async fn reopen(&self, instance: &str, perspective: &str) -> Result<Value, String> {
        let mut socket = ShardRpc::open(&self.socket_of(instance).await?).await?;
        let reopened = socket
            .call("shard.reopen", json!({"uuid": perspective}), CALL_LIMIT)
            .await;
        socket.close().await;
        reopened
    }

    /// Moves the shard `perspective` to the instance `to`.
    pub async fn move_shard(&self, perspective: &str, to: &str) -> Result<ShardMoveReport, String> {
        let began = Instant::now();
        let shard = self.shard_of(perspective).await?;
        let from = shard.instance.clone();
        let mut source = ShardRpc::open(&self.socket_of(&from).await?).await?;
        let mut target = ShardRpc::open(&self.socket_of(to).await?).await?;

        let epoch = match self
            .ask(DirectoryRequest::BeginShardMove {
                perspective: perspective.to_string(),
                to: to.to_string(),
            })
            .await?
        {
            DirectoryReply::Shard(view) => view.epoch,
            other => return Err(format!("begin the move of {perspective}: {other:?}")),
        };
        let held = Instant::now();

        let transfer = match self.transfer(&mut source, &mut target, perspective).await {
            Ok(done) => done,
            Err(e) => {
                // The source still has the perspective: it takes writes again, and the shard
                // stays where it was.
                let reopened = self.reopen(&from, perspective).await;
                let abandoned = self
                    .ask(DirectoryRequest::AbandonShardMove {
                        perspective: perspective.to_string(),
                        epoch,
                    })
                    .await;
                source.close().await;
                target.close().await;
                return Err(format!(
                    "move of {perspective} to {to} failed: {e} (reopen: {reopened:?}, abandon: {abandoned:?})"
                ));
            }
        };

        match self
            .ask(DirectoryRequest::FinishShardMove {
                perspective: perspective.to_string(),
                epoch,
            })
            .await
        {
            Ok(DirectoryReply::Shard(_)) => {}
            other => {
                let _ = self.reopen(&from, perspective).await;
                let _ = target
                    .call("shard.release", json!({"uuid": perspective}), CALL_LIMIT)
                    .await;
                let _ = self
                    .ask(DirectoryRequest::AbandonShardMove {
                        perspective: perspective.to_string(),
                        epoch,
                    })
                    .await;
                source.close().await;
                target.close().await;
                return Err(format!("finish the move of {perspective}: {other:?}"));
            }
        }
        let held_ms = held.elapsed().as_millis() as u64;

        let released = Instant::now();
        let release = source
            .call("shard.release", json!({"uuid": perspective}), CALL_LIMIT)
            .await;
        let release_ms = released.elapsed().as_millis() as u64;
        source.close().await;
        target.close().await;
        release
            .map_err(|e| format!("{perspective} is on {to}; the release on {from} failed: {e}"))?;

        Ok(ShardMoveReport {
            perspective: perspective.to_string(),
            from,
            to: to.to_string(),
            drain_ms: transfer.drain_ms,
            checkpoint_ms: transfer.checkpoint_ms,
            export_ms: transfer.export_ms,
            import_ms: transfer.import_ms,
            held_ms,
            release_ms,
            total_ms: began.elapsed().as_millis() as u64,
            archive_bytes: transfer.archive_bytes,
        })
    }

    async fn transfer(
        &self,
        source: &mut ShardRpc,
        target: &mut ShardRpc,
        perspective: &str,
    ) -> Result<Transfer, String> {
        let began = Instant::now();
        let exported = source
            .call("shard.export", json!({"uuid": perspective}), CALL_LIMIT)
            .await?;
        let export_ms = began.elapsed().as_millis() as u64;
        let began = Instant::now();
        target
            .call(
                "shard.import",
                json!({"handle": exported["handle"], "archive": exported["archive"]}),
                CALL_LIMIT,
            )
            .await?;
        Ok(Transfer {
            drain_ms: ms(&exported, "drainMs"),
            checkpoint_ms: ms(&exported, "checkpointMs"),
            archive_bytes: ms(&exported, "archiveBytes"),
            export_ms,
            import_ms: began.elapsed().as_millis() as u64,
        })
    }
}

struct Transfer {
    drain_ms: u64,
    checkpoint_ms: u64,
    archive_bytes: u64,
    export_ms: u64,
    import_ms: u64,
}

fn ms(value: &Value, key: &str) -> u64 {
    value[key].as_u64().unwrap_or(0)
}
