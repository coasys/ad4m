//! What the balancer reads of an executor: for each perspective it holds, the size of its store
//! on disk and the writes it took ([`gate::admitted_writes`]). The `shard.stats` method
//! (`api/shard_ws.rs`) answers it.

use super::gate;
use crate::api::shard_ws::ShardStat;
use crate::perspectives;

/// One entry for each perspective this executor holds. A neighbourhood is `movable: false`:
/// its link language does not move with a shard (`shard.export` refuses it).
pub async fn collect() -> Vec<ShardStat> {
    let writes = gate::admitted_writes();
    let held: Vec<_> = perspectives::all_perspectives()
        .into_iter()
        .map(|instance| instance.persisted.snapshot())
        .collect();
    // The walk of a store's folder blocks: it runs off the async workers.
    tokio::task::spawn_blocking(move || {
        held.into_iter()
            .map(|handle| ShardStat {
                bytes: perspectives::perspective_dir(&handle.uuid)
                    .map(|dir| perspectives::memory_diagnostics::dir_size(&dir))
                    .unwrap_or(0),
                writes: writes.get(&handle.uuid).copied().unwrap_or(0),
                movable: handle.neighbourhood.is_none() && handle.shared_url.is_none(),
                uuid: handle.uuid,
            })
            .collect()
    })
    .await
    .unwrap_or_default()
}
