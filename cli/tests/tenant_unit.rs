//! The tenant unit (`rust_executor::hosting::tenant_unit`) against real processes: the hosting
//! backend (`ad4m-executor hosting-backend`) and one `ad4m-executor run` child per tenant, over
//! real sockets. A tenant is started, written to, stopped and snapshotted, restored into another
//! folder and started again; the DID, the perspectives and the links must match.
//!
//! Numbers (start, stop, snapshot, restore) are printed with `--nocapture`.
#![cfg(unix)]

use ad4m_client::types::LinkInput;
use ad4m_client::Ad4mClient;
use rust_executor::hosting::tenant_unit::{
    self, StopReason, TenantHandle, TenantUnitConfig, TenantUnitError,
};
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const EXECUTOR_TOKEN_KEY: &str = "throwaway-backend-token";
const ADMIN: &str = "throwaway-admin-credential";
const PASSPHRASE: &str = "throwaway-passphrase";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");

/// The hosting backend as a child process, ended when this drops.
struct Backend {
    child: Child,
    port: u16,
    _root: tempfile::TempDir,
}

impl Backend {
    fn start() -> Backend {
        let root = tempfile::tempdir().unwrap();
        let port_file = root.path().join("port");
        let child = Command::new(EXECUTOR)
            .args(["hosting-backend", "--root"])
            .arg(root.path().join("store"))
            .arg("--port-file")
            .arg(&port_file)
            .env("EXECUTOR_TOKEN_KEY", EXECUTOR_TOKEN_KEY)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the hosting backend");
        let mut backend = Backend {
            child,
            port: 0,
            _root: root,
        };
        let deadline = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(status) = backend.child.try_wait().unwrap() {
                panic!("the hosting backend exited with {status}");
            }
            if let Some(port) = std::fs::read_to_string(&port_file)
                .ok()
                .and_then(|s| s.trim().parse().ok())
            {
                backend.port = port;
                return backend;
            }
            assert!(
                Instant::now() < deadline,
                "the hosting backend did not listen"
            );
            std::thread::sleep(Duration::from_millis(50));
        }
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }
}

impl Drop for Backend {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn config(backend: &Backend, tenant: &str, data_path: &Path) -> TenantUnitConfig {
    TenantUnitConfig {
        tenant: tenant.to_string(),
        data_path: data_path.to_path_buf(),
        run_holochain: false,
        hosting_backend_url: backend.url(),
        snapshot_interval_secs: 0,
        live_snapshot: None,
        executor_bin: PathBuf::from(EXECUTOR),
        internal_api_token: rust_executor::node::supervisor::tenant_instance_token(
            EXECUTOR_TOKEN_KEY,
            tenant,
        ),
        admin_credential: ADMIN.to_string(),
        launcher: Vec::new(),
        unlock_passphrase_file: None,
        public_origin: None,
    }
}

async fn connect(handle: &TenantHandle) -> Ad4mClient {
    Ad4mClient::connect(
        format!("http://127.0.0.1:{}", handle.api_port),
        ADMIN.to_string(),
    )
    .await
    .expect("connect to the tenant executor")
}

/// A connected client whose agent is generated (first start) or unlocked (a start on a
/// restored folder), and its DID.
async fn ready(handle: &TenantHandle) -> (Ad4mClient, String) {
    let client = connect(handle).await;
    let status = client.agent.status().await.unwrap();
    let status = if !status.is_initialized {
        client.agent.generate(PASSPHRASE.to_string()).await.unwrap()
    } else if !status.is_unlocked {
        client
            .agent
            .unlock(PASSPHRASE.to_string(), false)
            .await
            .unwrap()
    } else {
        status
    };
    assert!(status.is_unlocked, "agent status: {status:?}");
    let did = client.agent.me().await.unwrap().did;
    (client, did)
}

async fn write_links(client: &Ad4mClient, uuid: &str, count: usize, tag: &str) {
    for i in 0..count {
        client
            .perspectives
            .add_link(
                uuid.to_string(),
                LinkInput {
                    source: format!("test://{tag}/source/{i}"),
                    predicate: Some("test://knows".to_string()),
                    target: format!("test://{tag}/target/{i}"),
                },
            )
            .await
            .unwrap();
    }
}

async fn link_set(client: &Ad4mClient, uuid: &str) -> BTreeSet<(String, String, String)> {
    client
        .perspectives
        .query_links(uuid.to_string(), None, None, None, None, None, None)
        .await
        .unwrap()
        .into_iter()
        .map(|l| {
            (
                l.data.source,
                l.data.predicate.unwrap_or_default(),
                l.data.target,
            )
        })
        .collect()
}

async fn perspective_list(client: &Ad4mClient) -> BTreeSet<(String, String)> {
    client
        .perspectives
        .all()
        .await
        .unwrap()
        .into_iter()
        .map(|p| (p.uuid, p.name.unwrap_or_default()))
        .collect()
}

fn dir_size(path: &Path) -> u64 {
    std::fs::read_dir(path)
        .map(|entries| {
            entries
                .flatten()
                .map(|e| {
                    let p = e.path();
                    if p.is_dir() {
                        dir_size(&p)
                    } else {
                        e.metadata().map(|m| m.len()).unwrap_or(0)
                    }
                })
                .sum()
        })
        .unwrap_or(0)
}

#[tokio::test]
async fn a_moved_tenant_keeps_its_did_perspectives_and_links() {
    let backend = Backend::start();
    let work = tempfile::tempdir().unwrap();
    let from = work.path().join("from");
    let to = work.path().join("elsewhere").join("to");

    let handle = tenant_unit::start(config(&backend, "acme", &from))
        .await
        .unwrap();
    let (client, did) = ready(&handle).await;
    let big = client
        .perspectives
        .add("big".to_string())
        .await
        .unwrap()
        .uuid;
    let small = client
        .perspectives
        .add("small".to_string())
        .await
        .unwrap()
        .uuid;
    write_links(&client, &big, 1000, "big").await;
    write_links(&client, &small, 3, "small").await;
    let perspectives = perspective_list(&client).await;
    let big_links = link_set(&client, &big).await;
    let small_links = link_set(&client, &small).await;
    assert_eq!(big_links.len(), 1000);
    drop(client);

    let snapshot = tenant_unit::stop(handle, StopReason::Move).await.unwrap();
    assert!(snapshot.files > 0);
    assert!(
        snapshot.excluded.iter().all(|(p, _)| p != "ad4m_db.sqlite"),
        "the database is part of the snapshot"
    );

    let handle = tenant_unit::restore(config(&backend, "acme", &to), snapshot)
        .await
        .unwrap();
    let (client, restored_did) = ready(&handle).await;
    assert_eq!(restored_did, did, "same DID");
    assert_eq!(
        perspective_list(&client).await,
        perspectives,
        "same perspectives"
    );
    assert_eq!(
        link_set(&client, &big).await,
        big_links,
        "same links in big"
    );
    assert_eq!(
        link_set(&client, &small).await,
        small_links,
        "same links in small"
    );
    drop(client);
    tenant_unit::stop(handle, StopReason::Shutdown)
        .await
        .unwrap();
}

#[tokio::test]
async fn a_second_start_on_the_same_folder_is_refused() {
    let backend = Backend::start();
    let work = tempfile::tempdir().unwrap();
    let folder = work.path().join("tenant");
    let first = tenant_unit::start(config(&backend, "acme", &folder))
        .await
        .unwrap();
    let port_before = std::fs::read_to_string(folder.join("executor-port")).unwrap();

    let second = tenant_unit::start(config(&backend, "acme", &folder)).await;
    assert!(
        matches!(second, Err(TenantUnitError::FolderLocked(_))),
        "second start: {:?}",
        second.err()
    );
    // The refused start leaves the running executor's folder as it was.
    assert_eq!(
        std::fs::read_to_string(folder.join("executor-port")).unwrap(),
        port_before
    );
    let health = reqwest::get(format!("http://127.0.0.1:{}/health", first.api_port))
        .await
        .unwrap();
    assert!(health.status().is_success());
    tenant_unit::stop(first, StopReason::Shutdown)
        .await
        .unwrap();
}

#[tokio::test]
async fn a_killed_tenant_restores_from_its_last_snapshot_and_loses_the_writes_after_it() {
    let backend = Backend::start();
    let work = tempfile::tempdir().unwrap();

    let handle = tenant_unit::start(config(&backend, "acme", &work.path().join("a")))
        .await
        .unwrap();
    let (client, did) = ready(&handle).await;
    let uuid = client.perspectives.add("p".to_string()).await.unwrap().uuid;
    write_links(&client, &uuid, 100, "before").await;
    let snapshotted = link_set(&client, &uuid).await;
    drop(client);
    let snapshot = tenant_unit::stop(handle, StopReason::Move).await.unwrap();

    // The tenant runs on from the snapshot, writes more, and is killed.
    let handle = tenant_unit::restore(
        config(&backend, "acme", &work.path().join("b")),
        snapshot.clone(),
    )
    .await
    .unwrap();
    let (client, _) = ready(&handle).await;
    write_links(&client, &uuid, 40, "after").await;
    let at_kill = link_set(&client, &uuid).await;
    drop(client);
    let pid = handle.pid;
    tenant_unit::kill(handle).await.unwrap();
    // The process is gone, and the OS freed its lock.
    assert!(
        rust_executor::exit::DataFolderLock::take(&work.path().join("b")).is_ok(),
        "executor.lock still held after SIGKILL of pid {pid}"
    );

    // Failover: the last snapshot restores into a third folder.
    let handle = tenant_unit::restore(config(&backend, "acme", &work.path().join("c")), snapshot)
        .await
        .unwrap();
    let (client, restored_did) = ready(&handle).await;
    assert_eq!(restored_did, did);
    let restored = link_set(&client, &uuid).await;
    assert_eq!(restored, snapshotted, "the state of the last snapshot");
    let lost = at_kill.difference(&restored).count();
    println!(
        "NUMBERS killed tenant: {} links at kill, {} restored, {lost} lost",
        at_kill.len(),
        restored.len()
    );
    assert_eq!(lost, 40);
    drop(client);
    tenant_unit::stop(handle, StopReason::Shutdown)
        .await
        .unwrap();
}

#[tokio::test]
async fn numbers_at_1_5_and_30_perspectives() {
    let backend = Backend::start();
    let work = tempfile::tempdir().unwrap();
    for count in [1usize, 5, 30] {
        let from = work.path().join(format!("from-{count}"));
        let to = work.path().join(format!("to-{count}"));
        let tenant = format!("t{count}");

        let t = Instant::now();
        let handle = tenant_unit::start(config(&backend, &tenant, &from))
            .await
            .unwrap();
        let first_start = t.elapsed();
        let (client, did) = ready(&handle).await;
        let mut uuids = Vec::new();
        for i in 0..count {
            let uuid = client
                .perspectives
                .add(format!("perspective-{i}"))
                .await
                .unwrap()
                .uuid;
            write_links(&client, &uuid, 20, &format!("p{i}")).await;
            uuids.push(uuid);
        }
        let perspectives = perspective_list(&client).await;
        drop(client);
        let folder_bytes = dir_size(&from);

        let t = Instant::now();
        let snapshot = tenant_unit::stop(handle, StopReason::Move).await.unwrap();
        let stop_and_snapshot = t.elapsed();

        let t = Instant::now();
        let handle = tenant_unit::restore(config(&backend, &tenant, &to), snapshot.clone())
            .await
            .unwrap();
        let restore_and_start = t.elapsed();
        let (client, restored_did) = ready(&handle).await;
        assert_eq!(restored_did, did);
        assert_eq!(perspective_list(&client).await, perspectives);
        for uuid in &uuids {
            assert_eq!(link_set(&client, uuid).await.len(), 20);
        }
        drop(client);
        tenant_unit::stop(handle, StopReason::Shutdown)
            .await
            .unwrap();
        println!(
            "NUMBERS perspectives={count} first_start_ms={} stop_and_snapshot_ms={} restore_and_start_ms={} snapshot_bytes={} files={} folder_bytes={folder_bytes}",
            first_start.as_millis(),
            stop_and_snapshot.as_millis(),
            restore_and_start.as_millis(),
            snapshot.bytes,
            snapshot.files,
        );
    }
}
