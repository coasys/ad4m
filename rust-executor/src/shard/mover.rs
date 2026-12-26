//! The operator's move of one shard between two instances.
//!
//! 0. `shard.prepare` on the source and `shard.stage` on the target, with writes going on and no
//!    call held: the source checkpoints the store (the base), the target pulls and unpacks it.
//!    Then catch-ups, the same two calls with `catchUp`: the source checkpoints again without
//!    compacting and archives only the files the previous checkpoint lacks, the target lays them
//!    over its base. They repeat until one is under 1 MiB (at most 4). When RocksDB compacts
//!    while the base travels, the first catch-up carries the rewritten tables, with the gate
//!    open, and the one after it is small.
//! 1. `BeginShardMove` (directory): the shard is `moving`, at the next epoch. Gateways hold the
//!    perspective's calls from here on.
//! 2. `shard.export` (delta) on the source: the perspective's write gate closes, the writes in
//!    flight finish, the store is checkpointed again and only the files the base lacks are
//!    archived.
//! 3. `shard.import` on the target: it pulls that archive in chunks, checks its hash, lays it
//!    over the base and opens the perspective. The hold follows the size of the delta, not of the
//!    store, unless RocksDB compacted after the last catch-up (see `delta`).
//! 4. `FinishShardMove` (directory): the shard is on the target. Held calls go there.
//! 5. `shard.release` on the source: the perspective is removed there.
//!
//! A failure before step 4 opens the source's gate again, stops and cleans the target (`shard.abandon`:
//! an import whose call timed out here may still run there) and abandons the move: the shard stays
//! where it was. After step 4 the shard is on the target for good; the release is tried again
//! for a while, and a copy it could not remove is dropped when that executor starts the next
//! time (the node agent asks the directory, `crate::node::supervisor`).

use super::rpc::ShardRpc;
use crate::api::shard_ws::ShardStat;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, ShardState, ShardView};
use crate::svc_kit::Backoff;
use serde::Serialize;
use serde_json::{json, Value};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// How long one call of a move may take.
const CALL_LIMIT: Duration = Duration::from_secs(60);
/// The export checkpoints and compresses the whole store.
const EXPORT_LIMIT: Duration = Duration::from_secs(600);
/// The import pulls the archive, unpacks it and opens the store.
const IMPORT_LIMIT: Duration = Duration::from_secs(1800);
/// How long a call to the directory is sent again while the directory is not reachable (it was
/// killed and starts again). The cleanup of a failed move must get through: a move left `moving`
/// holds every call of the perspective, and nothing else ends it.
const DIRECTORY_DEADLINE_MS: u32 = 30_000;
const DIRECTORY_BACKOFF: Backoff = Backoff {
    first_ms: 100,
    max_ms: 1_000,
    stable_run_ms: 5_000,
};
/// A catch-up round of phase one smaller than this ends the rounds.
const CATCH_UP_GOAL: u64 = 1024 * 1024;
/// The most catch-up rounds of one move. A store that compacts without end still moves: the
/// delta of phase two is then larger, and nothing else is wrong.
const MAX_CATCH_UPS: u64 = 4;
/// How long the release on the source is tried again after the finish.
const RELEASE_RETRY: Duration = Duration::from_secs(120);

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
    /// The first phase: the base and the catch-ups copied to the target while the perspective
    /// took writes. Not part of `held_ms`.
    pub prepare_ms: u64,
    /// The size of the base archive, moved in phase one.
    pub base_bytes: u64,
    /// How many catch-up rounds followed the base, with the gate open.
    pub catch_ups: u64,
    /// The size of the catch-up archives together, moved with the gate open: the files RocksDB
    /// wrote or rewrote since the base.
    pub catch_up_bytes: u64,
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
    /// The size of the delta archive, moved with the gate closed.
    pub archive_bytes: u64,
}

impl Mover {
    async fn ask(&self, request: DirectoryRequest) -> Result<DirectoryReply, String> {
        self.directory
            .send_retrying(request, DIRECTORY_DEADLINE_MS, &DIRECTORY_BACKOFF)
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

    /// One call on `instance`'s executor, on a socket of its own: a socket that sat unread while
    /// another call ran (a long import) is closed by the executor.
    async fn call_on(
        &self,
        instance: &str,
        method: &str,
        params: Value,
        limit: Duration,
    ) -> Result<Value, String> {
        let mut socket = ShardRpc::open(&self.socket_of(instance).await?).await?;
        let reply = socket.call(method, params, limit).await;
        socket.close().await;
        reply
    }

    /// The size and write count of every perspective `instance` holds (`shard.stats`).
    pub async fn stats_of(&self, instance: &str) -> Result<Vec<ShardStat>, String> {
        let reply = self
            .call_on(instance, "shard.stats", json!({}), CALL_LIMIT)
            .await?;
        serde_json::from_value(reply)
            .map_err(|e| format!("instance {instance}: shard.stats answered {e}"))
    }

    /// Opens the gate of `perspective` on `instance` again, and removes its staging file.
    async fn reopen(&self, instance: &str, perspective: &str) -> Result<Value, String> {
        self.call_on(
            instance,
            "shard.reopen",
            json!({"uuid": perspective}),
            CALL_LIMIT,
        )
        .await
    }

    /// Stops an import of `perspective` on `instance` that may still run, and removes what it
    /// left. Repeating it is harmless.
    async fn abandon_on(&self, instance: &str, perspective: &str) -> Result<Value, String> {
        self.call_on(
            instance,
            "shard.abandon",
            json!({"uuid": perspective}),
            CALL_LIMIT,
        )
        .await
    }

    /// Removes `perspective` from the source after the move. The call is repeated until it
    /// answers: an executor that was killed between the finish and the release comes back
    /// (the node starts it again on the next call), and a copy left on it would be stale the
    /// next time the shard moves there. Gives up after [`RELEASE_RETRY`]; the next start of
    /// that executor drops the copy then (the node asks the directory where it lives).
    async fn release_on(&self, instance: &str, perspective: &str) -> Result<Value, String> {
        let end = Instant::now() + RELEASE_RETRY;
        let mut pause = Duration::from_millis(100);
        loop {
            match self
                .call_on(
                    instance,
                    "shard.release",
                    json!({"uuid": perspective}),
                    CALL_LIMIT,
                )
                .await
            {
                Ok(done) => return Ok(done),
                Err(e) if Instant::now() >= end => return Err(e),
                Err(_) => {
                    tokio::time::sleep(pause).await;
                    pause = (pause * 2).min(Duration::from_secs(2));
                }
            }
        }
    }

    /// Moves the shard `perspective` to the instance `to`.
    pub async fn move_shard(&self, perspective: &str, to: &str) -> Result<ShardMoveReport, String> {
        let began = Instant::now();
        let shard = self.shard_of(perspective).await?;
        let from = shard.instance.clone();
        // Fail before the move begins when an instance has no socket.
        let source_url = self.socket_of(&from).await?;
        self.socket_of(to).await?;

        // Phase one, with writes going on and nobody held: the target gets a base.
        let prepare = Instant::now();
        let base = match self.base(&from, &source_url, to, perspective).await {
            Ok(base) => base,
            Err(e) => {
                let reopened = self.reopen(&from, perspective).await;
                let cleaned = self.abandon_on(to, perspective).await;
                return Err(format!(
                    "move of {perspective} to {to} failed in its first phase: {e} (source cleanup: {reopened:?}, target cleanup: {cleaned:?})"
                ));
            }
        };
        let prepare_ms = prepare.elapsed().as_millis() as u64;

        let begun = self
            .ask(DirectoryRequest::BeginShardMove {
                perspective: perspective.to_string(),
                to: to.to_string(),
            })
            .await;
        let epoch = match begun {
            Ok(DirectoryReply::Shard(view)) => view.epoch,
            other => {
                // Only a lost reply can hide a begun move (the directory was killed after it
                // wrote the row): when the shard is then moving to `to`, this move began, and
                // the epoch is the row's. A row left `moving` that nobody ends would hold the
                // perspective's calls for good. A refusal began nothing: a shard moving to
                // `to` then is another mover's.
                let ours = match (&other, self.shard_of(perspective).await) {
                    (Err(_), Ok(view))
                        if view.state == ShardState::Moving
                            && view.moving_to.as_deref() == Some(to) =>
                    {
                        Some(view.epoch)
                    }
                    _ => None,
                };
                match ours {
                    Some(epoch) => epoch,
                    None => {
                        let _ = self.reopen(&from, perspective).await;
                        let _ = self.abandon_on(to, perspective).await;
                        return Err(format!("begin the move of {perspective}: {other:?}"));
                    }
                }
            }
        };
        let held = Instant::now();

        let transfer = match self
            .transfer(&from, &source_url, to, perspective, prepare_ms, base)
            .await
        {
            Ok(done) => done,
            Err(e) => {
                // The source still has the perspective: it takes writes again, and the shard
                // stays where it was.
                let reopened = self.reopen(&from, perspective).await;
                // The target may still import (its call timed out here, not there): it
                // stops, and what it holds goes.
                let cleaned = self.abandon_on(to, perspective).await;
                let abandoned = self
                    .ask(DirectoryRequest::AbandonShardMove {
                        perspective: perspective.to_string(),
                        epoch,
                    })
                    .await;
                return Err(format!(
                    "move of {perspective} to {to} failed: {e} (reopen: {reopened:?}, target cleanup: {cleaned:?}, abandon: {abandoned:?})"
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
                // The reply may be what was lost: when the directory has the shard placed on
                // the target, the move is done and must not be undone.
                let finished = matches!(
                    self.shard_of(perspective).await,
                    Ok(view) if view.instance == to && view.state == ShardState::Placed
                );
                if finished {
                    return self
                        .released(began, held, transfer, perspective, &from, to)
                        .await;
                }
                let _ = self.reopen(&from, perspective).await;
                let _ = self.abandon_on(to, perspective).await;
                let _ = self
                    .ask(DirectoryRequest::AbandonShardMove {
                        perspective: perspective.to_string(),
                        epoch,
                    })
                    .await;
                return Err(format!("finish the move of {perspective}: {other:?}"));
            }
        }
        self.released(began, held, transfer, perspective, &from, to)
            .await
    }

    /// Ends a move that nobody runs any more (its mover died: the directory process with the
    /// balancer in it, an operator's CLI): the source opens its gate, the target drops what it
    /// holds, and the directory takes the shard back as `placed` on the source. Does nothing
    /// when the shard is not `moving` at `epoch` any more. On an error the directory row is
    /// left as it is, so that the next try runs the whole cleanup again.
    pub async fn end_stale_move(&self, perspective: &str, epoch: u64) -> Result<bool, String> {
        let view = self.shard_of(perspective).await?;
        if view.state != ShardState::Moving || view.epoch != epoch {
            return Ok(false);
        }
        self.reopen(&view.instance, perspective).await?;
        if let Some(target) = &view.moving_to {
            self.abandon_on(target, perspective).await?;
        }
        match self
            .ask(DirectoryRequest::AbandonShardMove {
                perspective: perspective.to_string(),
                epoch,
            })
            .await?
        {
            DirectoryReply::Shard(_) => Ok(true),
            // A move that finished meanwhile is not undone.
            _ => Ok(false),
        }
    }

    /// The last step of a move the directory has finished: the source lets go of the shard.
    async fn released(
        &self,
        began: Instant,
        held: Instant,
        transfer: Transfer,
        perspective: &str,
        from: &str,
        to: &str,
    ) -> Result<ShardMoveReport, String> {
        let held_ms = held.elapsed().as_millis() as u64;
        let released = Instant::now();
        let release = self.release_on(from, perspective).await;
        let release_ms = released.elapsed().as_millis() as u64;
        release
            .map_err(|e| format!("{perspective} is on {to}; the release on {from} failed: {e}"))?;

        Ok(ShardMoveReport {
            perspective: perspective.to_string(),
            from: from.to_string(),
            to: to.to_string(),
            prepare_ms: transfer.prepare_ms,
            base_bytes: transfer.base.bytes,
            catch_ups: transfer.base.catch_ups,
            catch_up_bytes: transfer.base.catch_up_bytes,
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

    /// Phase one: `from` checkpoints the perspective (the base) and `to` pulls and unpacks it.
    /// The perspective takes writes meanwhile. Then catch-ups: each one sends what the store
    /// gained since the previous checkpoint (all of it, when RocksDB compacted while the base
    /// travelled) until a round is smaller than [`CATCH_UP_GOAL`], so the delta of phase two,
    /// with the gate closed, is what one short round leaves.
    async fn base(
        &self,
        from: &str,
        source_url: &str,
        to: &str,
        perspective: &str,
    ) -> Result<Base, String> {
        let mut base = Base {
            bytes: self
                .checkpoint_round(from, source_url, to, perspective, false)
                .await?,
            catch_ups: 0,
            catch_up_bytes: 0,
        };
        while base.catch_ups < MAX_CATCH_UPS {
            let bytes = self
                .checkpoint_round(from, source_url, to, perspective, true)
                .await?;
            base.catch_ups += 1;
            base.catch_up_bytes += bytes;
            if bytes <= CATCH_UP_GOAL {
                break;
            }
        }
        Ok(base)
    }

    /// One checkpoint of phase one: `from` takes it (`shard.prepare`), `to` pulls it
    /// (`shard.stage`). Returns the size of the archive.
    async fn checkpoint_round(
        &self,
        from: &str,
        source_url: &str,
        to: &str,
        perspective: &str,
        catch_up: bool,
    ) -> Result<u64, String> {
        let prepared = self
            .call_on(
                from,
                "shard.prepare",
                json!({"uuid": perspective, "catchUp": catch_up}),
                EXPORT_LIMIT,
            )
            .await?;
        self.call_on(
            to,
            "shard.stage",
            json!({
                "uuid": perspective,
                "source": source_url,
                "token": prepared["token"],
                "bytes": prepared["bytes"],
                "sha256": prepared["sha256"],
                "keep": prepared["keep"],
            }),
            IMPORT_LIMIT,
        )
        .await?;
        Ok(ms(&prepared, "bytes"))
    }

    /// Phase two: export on `from` what the base lacks, then import on `to`, which pulls it from
    /// `from` itself (`source_url` is `from`'s socket).
    async fn transfer(
        &self,
        from: &str,
        source_url: &str,
        to: &str,
        perspective: &str,
        prepare_ms: u64,
        base: Base,
    ) -> Result<Transfer, String> {
        let began = Instant::now();
        let exported = self
            .call_on(
                from,
                "shard.export",
                json!({"uuid": perspective, "delta": true}),
                EXPORT_LIMIT,
            )
            .await?;
        let export_ms = began.elapsed().as_millis() as u64;
        let began = Instant::now();
        self.call_on(
            to,
            "shard.import",
            json!({
                "handle": exported["handle"],
                "source": source_url,
                "token": exported["token"],
                "bytes": exported["bytes"],
                "sha256": exported["sha256"],
                "keep": exported["keep"],
            }),
            IMPORT_LIMIT,
        )
        .await?;
        Ok(Transfer {
            prepare_ms,
            base,
            drain_ms: ms(&exported, "drainMs"),
            checkpoint_ms: ms(&exported, "checkpointMs"),
            archive_bytes: ms(&exported, "bytes"),
            export_ms,
            import_ms: began.elapsed().as_millis() as u64,
        })
    }
}

/// What phase one copied.
struct Base {
    /// The size of the base archive.
    bytes: u64,
    catch_ups: u64,
    /// The sizes of the catch-up archives together.
    catch_up_bytes: u64,
}

struct Transfer {
    prepare_ms: u64,
    base: Base,
    drain_ms: u64,
    checkpoint_ms: u64,
    archive_bytes: u64,
    export_ms: u64,
    import_ms: u64,
}

fn ms(value: &Value, key: &str) -> u64 {
    value[key].as_u64().unwrap_or(0)
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::routing::post;
    use axum::{Json, Router};
    use tokio::net::TcpListener;

    /// The cleanup of a failed move asks the directory to abandon it. A directory that was
    /// killed and starts again a moment later must still get that call: a move left `moving`
    /// holds every call of the perspective for good.
    #[tokio::test]
    async fn a_call_to_a_directory_that_starts_again_gets_through() {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        drop(listener);
        let back = tokio::spawn(async move {
            tokio::time::sleep(Duration::from_millis(700)).await;
            let listener = TcpListener::bind(addr).await.unwrap();
            let router = Router::new().route(
                "/directory",
                post(|| async { Json(serde_json::to_value(DirectoryReply::Ok).unwrap()) }),
            );
            let _ = axum::serve(listener, router).await;
        });
        let mover = Mover {
            directory: DirectoryClient::new(&format!("http://{addr}"), "t"),
            credentials: Arc::new(|_| String::new()),
        };
        let reply = mover
            .ask(DirectoryRequest::AbandonShardMove {
                perspective: "p".into(),
                epoch: 1,
            })
            .await;
        assert_eq!(reply, Ok(DirectoryReply::Ok));
        back.abort();
    }
}
