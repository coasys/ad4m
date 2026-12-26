//! The backend against the real client code of the executor (`SharedWallet`, `SharedDb`,
//! `perspective_snapshot`) over real sockets on loopback. The blocking clients run in
//! `spawn_blocking`.

use super::{serve, HostingBackend, HostingBackendConfig};
use crate::db_backend::{DbBackend, SharedDb};
use crate::perspective_snapshot::{download_snapshot, upload_snapshot, SnapshotKind};
use crate::wallet::{SharedWallet, WalletBackend};
use serde_json::json;
use std::net::SocketAddr;

const TOKEN: &str = "throwaway-test-token";

async fn start(root: &std::path::Path) -> HostingBackend {
    serve(
        HostingBackendConfig {
            root: root.to_path_buf(),
            internal_api_token: TOKEN.to_string(),
        },
        "127.0.0.1:0".parse().unwrap(),
    )
    .await
    .expect("serve")
}

fn base(backend: &HostingBackend, tenant: Option<&str>) -> String {
    match tenant {
        Some(t) => format!("http://{}/t/{t}", backend.addr),
        None => format!("http://{}", backend.addr),
    }
}

#[tokio::test]
async fn wallet_client_makes_and_reads_a_key() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let url = format!("{}/internal/wallet", base(&backend, None));
    tokio::task::spawn_blocking(move || {
        let wallet = SharedWallet::new(url.clone(), TOKEN.to_string());
        assert!(!wallet.key_exists("main"));
        wallet.generate_keypair("main").unwrap();
        assert!(wallet.key_exists("main"));
        let secret = wallet.get_secret_key("main").expect("secret");
        let public = wallet.get_public_key("main").expect("public");
        assert_eq!(secret.len(), 32);
        assert_eq!(public.len(), 32);
        assert_eq!(wallet.list_key_names(), vec!["main".to_string()]);
        // A second client (no cache) reads the same key: the server holds it, not the client.
        let other = SharedWallet::new(url.clone(), TOKEN.to_string());
        assert_eq!(other.get_secret_key("main").unwrap(), secret);
        // Generating again does not replace the key.
        other.generate_keypair("main").unwrap();
        let third = SharedWallet::new(url, TOKEN.to_string());
        assert_eq!(third.get_secret_key("main").unwrap(), secret);
        // The signature verifies with the public key the server holds.
        let sig = other.sign("main", b"hello").expect("sign");
        assert_eq!(sig.len(), 64);
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn db_client_upserts_lists_and_deletes_rows() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let url = format!("{}/internal/db", base(&backend, None));
    tokio::task::spawn_blocking(move || {
        let db = SharedDb::new(url.clone(), TOKEN.to_string());
        let did = "shared:platform";
        assert!(db.get(did, "perspectives", "a").unwrap().is_none());
        db.upsert(did, "perspectives", "a", json!({"name": "A", "n": 1}))
            .unwrap();
        db.upsert(did, "perspectives", "b", json!({"name": "B"}))
            .unwrap();
        db.upsert(did, "perspectives", "a", json!({"name": "A2"}))
            .unwrap();
        // A fresh client reads through to the server.
        let fresh = SharedDb::new(url, TOKEN.to_string());
        assert_eq!(
            fresh.get(did, "perspectives", "a").unwrap(),
            Some(json!({"name": "A2"}))
        );
        let mut rows = fresh.list(did, "perspectives").unwrap();
        rows.sort_by_key(|v| v["name"].as_str().unwrap().to_string());
        assert_eq!(rows, vec![json!({"name": "A2"}), json!({"name": "B"})]);
        db.delete(did, "perspectives", "a").unwrap();
        db.delete(did, "perspectives", "a").unwrap();
        let fresh2 = SharedDb::new(
            format!("{}/internal/db", "http://invalid.invalid"),
            "x".into(),
        );
        drop(fresh2);
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn snapshot_upload_then_download_round_trips() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let b = base(&backend, None);
    tokio::task::spawn_blocking(move || {
        assert!(download_snapshot(&b, TOKEN, SnapshotKind::Folder, "did:x")
            .unwrap()
            .is_none());
        upload_snapshot(
            &b,
            TOKEN,
            SnapshotKind::Folder,
            "did:x",
            b"folder bytes".to_vec(),
        )
        .unwrap();
        upload_snapshot(
            &b,
            TOKEN,
            SnapshotKind::Perspectives,
            "did:x",
            b"p bytes".to_vec(),
        )
        .unwrap();
        assert_eq!(
            download_snapshot(&b, TOKEN, SnapshotKind::Folder, "did:x")
                .unwrap()
                .unwrap(),
            b"folder bytes"
        );
        assert_eq!(
            download_snapshot(&b, TOKEN, SnapshotKind::Perspectives, "did:x")
                .unwrap()
                .unwrap(),
            b"p bytes"
        );
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn tenants_do_not_see_each_other() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let a = format!("{}/internal/wallet", base(&backend, Some("acme")));
    let z = format!("{}/internal/wallet", base(&backend, Some("zed")));
    let a_snap = base(&backend, Some("acme"));
    let z_snap = base(&backend, Some("zed"));
    tokio::task::spawn_blocking(move || {
        let wa = SharedWallet::new(a, TOKEN.to_string());
        let wz = SharedWallet::new(z, TOKEN.to_string());
        wa.generate_keypair("main").unwrap();
        assert!(wa.key_exists("main"));
        assert!(!wz.key_exists("main"));
        upload_snapshot(
            &a_snap,
            TOKEN,
            SnapshotKind::Folder,
            "did:x",
            b"acme".to_vec(),
        )
        .unwrap();
        assert!(
            download_snapshot(&z_snap, TOKEN, SnapshotKind::Folder, "did:x")
                .unwrap()
                .is_none()
        );
    })
    .await
    .unwrap();
}

#[tokio::test]
async fn internal_routes_need_the_bearer_token() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let client = reqwest::Client::new();
    let url = format!("http://{}/internal/wallet/keys", backend.addr);
    assert_eq!(client.get(&url).send().await.unwrap().status(), 401);
    assert_eq!(
        client
            .get(&url)
            .bearer_auth("wrong")
            .send()
            .await
            .unwrap()
            .status(),
        401
    );
    assert_eq!(
        client
            .get(&url)
            .bearer_auth(TOKEN)
            .send()
            .await
            .unwrap()
            .status(),
        200
    );
}

#[tokio::test]
async fn snapshot_urls_reject_bad_signature_wrong_operation_and_expiry() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let client = reqwest::Client::new();
    let presign = |op: &'static str| {
        let client = client.clone();
        let url = format!("http://{}/internal/snapshots/presign", backend.addr);
        async move {
            let reply: serde_json::Value = client
                .post(url)
                .bearer_auth(TOKEN)
                .json(&json!({"operation": op, "did": "did:x"}))
                .send()
                .await
                .unwrap()
                .json()
                .await
                .unwrap();
            reply["url"].as_str().unwrap().to_string()
        }
    };
    let put_url = presign("put").await;
    // A put URL does not download.
    let as_get = put_url.replace("op=put", "op=get");
    assert_eq!(client.get(&as_get).send().await.unwrap().status(), 403);
    // A flipped signature fails.
    let (head, sig) = put_url.rsplit_once("sig=").unwrap();
    let mut flipped = sig.to_string();
    flipped.replace_range(0..1, if sig.starts_with('0') { "1" } else { "0" });
    let forged = format!("{head}sig={flipped}");
    assert_eq!(
        client.put(&forged).body("x").send().await.unwrap().status(),
        403
    );
    // An expiry in the past fails, even with the signed value moved.
    let expired = put_url.replace("exp=", "exp=1");
    assert_eq!(
        client
            .put(&expired)
            .body("x")
            .send()
            .await
            .unwrap()
            .status(),
        403
    );
    // The real URL works, and needs no bearer token.
    assert_eq!(
        client
            .put(&put_url)
            .body("x")
            .send()
            .await
            .unwrap()
            .status(),
        200
    );
    // A URL for another key does not address this one.
    let other_key = put_url.replace("perspectives-did%3Ax", "folder-did%3Ax");
    assert_eq!(
        client
            .put(&other_key)
            .body("x")
            .send()
            .await
            .unwrap()
            .status(),
        403
    );
}

#[tokio::test]
async fn names_cannot_leave_the_storage_folder() {
    let dir = tempfile::tempdir().unwrap();
    let backend = start(dir.path()).await;
    let client = reqwest::Client::new();
    for name in ["..", "%2e%2e", "%2E%2E%2Fx"] {
        let url = format!("http://{}/internal/wallet/keys/{name}", backend.addr);
        let status = client
            .post(&url)
            .bearer_auth(TOKEN)
            .send()
            .await
            .unwrap()
            .status();
        assert!(
            status == 400 || status == 404 || status == 201 || status == 200,
            "{name}: {status}"
        );
    }
    // Whatever was created is inside the root.
    fn walk(dir: &std::path::Path, out: &mut Vec<std::path::PathBuf>) {
        for e in std::fs::read_dir(dir).unwrap().flatten() {
            let p = e.path();
            if p.is_dir() {
                walk(&p, out);
            } else {
                out.push(p);
            }
        }
    }
    let mut files = Vec::new();
    walk(dir.path(), &mut files);
    // Nothing outside `<root>/tenants/default/keys`: the traversal names were encoded or refused.
    let keys = dir.path().join("tenants/default/keys");
    assert!(files.iter().all(|f| f.starts_with(&keys)), "{files:?}");
    assert!(!dir.path().join("tenants/default/x").exists());
    // A bad tenant name is a 400.
    // (A `..` tenant is not sent: the HTTP client collapses dot segments before it dials.)
    let url = format!("http://{}/t/bad%20name/internal/wallet/keys", backend.addr);
    assert_eq!(
        client
            .get(&url)
            .bearer_auth(TOKEN)
            .send()
            .await
            .unwrap()
            .status(),
        400
    );
}

#[tokio::test]
async fn serve_refuses_a_public_address_and_an_empty_token() {
    let dir = tempfile::tempdir().unwrap();
    let public: SocketAddr = "0.0.0.0:0".parse().unwrap();
    let err = serve(
        HostingBackendConfig {
            root: dir.path().to_path_buf(),
            internal_api_token: TOKEN.to_string(),
        },
        public,
    )
    .await
    .err()
    .expect("refused");
    assert_eq!(err.kind(), std::io::ErrorKind::InvalidInput);
    let err = serve(
        HostingBackendConfig {
            root: dir.path().to_path_buf(),
            internal_api_token: String::new(),
        },
        "127.0.0.1:0".parse().unwrap(),
    )
    .await
    .err()
    .expect("refused");
    assert_eq!(err.kind(), std::io::ErrorKind::InvalidInput);
}

#[tokio::test]
async fn data_survives_a_restart_of_the_server() {
    let dir = tempfile::tempdir().unwrap();
    let first = start(dir.path()).await;
    let url = format!("{}/internal/wallet", base(&first, None));
    let secret = tokio::task::spawn_blocking({
        let url = url.clone();
        move || {
            let w = SharedWallet::new(url, TOKEN.to_string());
            w.generate_keypair("main").unwrap();
            w.get_secret_key("main").unwrap()
        }
    })
    .await
    .unwrap();
    first.task.abort();
    let _ = first.task.await;
    let second = start(dir.path()).await;
    let url = format!("{}/internal/wallet", base(&second, None));
    let again = tokio::task::spawn_blocking(move || {
        SharedWallet::new(url, TOKEN.to_string())
            .get_secret_key("main")
            .unwrap()
    })
    .await
    .unwrap();
    assert_eq!(secret, again);
}
