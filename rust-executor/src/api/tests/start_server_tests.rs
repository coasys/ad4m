//! `start_server` failure paths: which ones are fatal to the API.
//!
//! The launcher embeds the executor, so a bad TLS certificate must leave the
//! cleartext API serving.

use crate::api::{bind_api_listeners, start_server, AppState};
use crate::config::TlsConfig;
use crate::Ad4mConfig;
use std::time::Duration;
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpStream;

/// Two distinct free ports. Both probe listeners are held until both ports
/// are read, so the OS can't hand out the same port twice.
fn two_free_ports() -> (u16, u16) {
    let a = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let b = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    (
        a.local_addr().unwrap().port(),
        b.local_addr().unwrap().port(),
    )
}

/// GET /health on 127.0.0.1:`port`. `None` while nothing answers there.
async fn get_health(port: u16) -> Option<String> {
    let mut stream = TcpStream::connect(("127.0.0.1", port)).await.ok()?;
    stream
        .write_all(b"GET /health HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n")
        .await
        .ok()?;
    let mut response = String::new();
    stream.read_to_string(&mut response).await.ok()?;
    Some(response)
}

#[tokio::test]
async fn a_bad_tls_certificate_leaves_the_cleartext_api_serving() {
    // Distinct, or the cleartext listener would answer on `tls_port` and
    // fail the "HTTPS listener did not start" assertion below.
    let (port, tls_port) = two_free_ports();
    let data = tempfile::tempdir().unwrap();
    let config = Ad4mConfig {
        port: Some(port),
        app_data_path: Some(data.path().to_str().unwrap().to_string()),
        tls: Some(TlsConfig {
            cert_file_path: "/nonexistent/ad4m-test-cert.pem".to_string(),
            key_file_path: "/nonexistent/ad4m-test-key.pem".to_string(),
            tls_port,
        }),
        // Pin the security property: TLS being *configured* must keep the
        // cleartext listener on loopback even though `localhost` here asks
        // for 0.0.0.0. Without this, `localhost: None` (-> loopback anyway)
        // can't distinguish "TLS configured -> loopback" from "fell through
        // to whatever `localhost` says".
        localhost: Some(false),
        ..Default::default()
    };
    let server = tokio::spawn(start_server(config));

    let mut health = None;
    for _ in 0..100 {
        if server.is_finished() {
            break;
        }
        health = get_health(port).await;
        if health.is_some() {
            break;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }

    // Checked before the response: if start_server returned, say what it
    // returned instead of only "no response".
    if server.is_finished() {
        panic!(
            "start_server returned instead of serving cleartext: {:?}",
            server.await.unwrap()
        );
    }
    let health = health.expect("no response on the cleartext port within 5 s");
    assert!(
        health.starts_with("HTTP/1.1 200") && health.contains(r#""status":"ok""#),
        "unexpected /health response: {health}"
    );
    assert_eq!(
        std::fs::read_to_string(data.path().join("executor-port")).unwrap(),
        port.to_string()
    );
    // The HTTPS listener did not start.
    assert!(TcpStream::connect(("127.0.0.1", tls_port)).await.is_err());

    // The cleartext listener is bound to 127.0.0.1, not 0.0.0.0, even though
    // `localhost: Some(false)` asked for the latter. On Linux the whole
    // 127/8 range routes to `lo`, so a 0.0.0.0 listener accepts a connection
    // on 127.0.0.2 while a 127.0.0.1 listener refuses it: this is the mutant
    // that matters (falling back to `config.localhost` instead of pinning
    // loopback when TLS is configured).
    #[cfg(target_os = "linux")]
    assert!(
        TcpStream::connect(("127.0.0.2", port)).await.is_err(),
        "127.0.0.2:{port} accepted a connection: the cleartext listener is bound to \
         0.0.0.0, not 127.0.0.1, which would downgrade TLS-configured setups to a \
         non-loopback cleartext listener"
    );

    server.abort();
}

/// With a good certificate, the HTTPS listener answers beside the cleartext one.
#[tokio::test]
async fn a_good_tls_certificate_serves_the_api_over_https() {
    // `run()` installs this before any listener starts; the test binary has to do it itself.
    let _ = rustls::crypto::aws_lc_rs::default_provider().install_default();

    let cert = rcgen::generate_simple_self_signed(vec!["localhost".to_string()]).unwrap();
    let dir = tempfile::tempdir().unwrap();
    let cert_path = dir.path().join("cert.pem");
    let key_path = dir.path().join("key.pem");
    std::fs::write(&cert_path, cert.cert.pem()).unwrap();
    std::fs::write(&key_path, cert.signing_key.serialize_pem()).unwrap();

    let (port, tls_port) = two_free_ports();
    let data = tempfile::tempdir().unwrap();
    let server = tokio::spawn(start_server(Ad4mConfig {
        port: Some(port),
        app_data_path: Some(data.path().to_str().unwrap().to_string()),
        tls: Some(TlsConfig {
            cert_file_path: cert_path.to_string_lossy().into_owned(),
            key_file_path: key_path.to_string_lossy().into_owned(),
            tls_port,
        }),
        ..Default::default()
    }));

    // Both listeners are bound before the cleartext one answers.
    tokio::time::timeout(Duration::from_secs(5), async {
        while get_health(port).await.is_none() {
            assert!(!server.is_finished(), "start_server returned");
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
    })
    .await
    .expect("no response on the cleartext port within 5 s");

    let health = reqwest::Client::builder()
        .add_root_certificate(reqwest::Certificate::from_pem(cert.cert.pem().as_bytes()).unwrap())
        .timeout(Duration::from_secs(10))
        .build()
        .unwrap()
        .get(format!("https://localhost:{tls_port}/health"))
        .send()
        .await
        .expect("GET /health over HTTPS")
        .text()
        .await
        .unwrap();
    assert!(health.contains(r#""status":"ok""#), "{health}");
    assert_eq!(
        std::fs::read_to_string(data.path().join("executor-port")).unwrap(),
        port.to_string()
    );

    server.abort();
}

/// A taken API port ends the server with exit code 80 (`BindFailed`): a supervisor picks
/// another port and starts the executor again, which it does not do for a crash.
#[tokio::test]
async fn a_taken_port_ends_the_server_with_exit_code_80() {
    let taken = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let data = tempfile::tempdir().unwrap();
    let config = Ad4mConfig {
        port: Some(taken.local_addr().unwrap().port()),
        app_data_path: Some(data.path().to_str().unwrap().to_string()),
        ..Default::default()
    };
    let error = tokio::time::timeout(Duration::from_secs(10), start_server(config))
        .await
        .expect("start_server returns at once")
        .expect_err("the port is taken");
    assert_eq!(crate::exit::exit_code_of(&error), 80, "{error:?}");
    assert!(
        !data.path().join("executor-port").exists(),
        "a failed bind recorded a port"
    );
}

/// Configured port 0 is an ephemeral bind. The file holds the port that was
/// bound, and `/health` answers there.
#[tokio::test]
async fn the_bound_port_is_recorded_when_the_configured_port_is_zero() {
    let data = tempfile::tempdir().unwrap();
    let server = tokio::spawn(start_server(Ad4mConfig {
        port: Some(0),
        app_data_path: Some(data.path().to_str().unwrap().to_string()),
        ..Ad4mConfig::unprepared()
    }));
    let path = data.path().join("executor-port");
    let started = std::time::Instant::now();
    let recorded = loop {
        if server.is_finished() {
            break None;
        }
        if let Ok(text) = std::fs::read_to_string(&path) {
            if let Ok(port) = text.trim().parse::<u16>() {
                if port != 0 {
                    break Some(port);
                }
            }
        }
        if started.elapsed() > Duration::from_secs(5) {
            panic!("executor-port was not written");
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    };
    let Some(recorded) = recorded else {
        panic!("start_server returned: {:?}", server.await.unwrap());
    };
    let health = get_health(recorded)
        .await
        .expect("no /health on the recorded port");
    assert!(
        health.starts_with("HTTP/1.1 200") && health.contains(r#""status":"ok""#),
        "{health}"
    );
    server.abort();
}

/// A data directory that cannot be written fails the start. The API does not
/// stay up with no record of the port it bound.
#[tokio::test]
async fn a_missing_data_directory_fails_before_the_api_serves() {
    let root = tempfile::tempdir().unwrap();
    let missing = root.path().join("no-such-dir");
    let error = start_server(Ad4mConfig {
        port: Some(0),
        app_data_path: Some(missing.to_str().unwrap().to_string()),
        ..Ad4mConfig::unprepared()
    })
    .await
    .expect_err("served without a data directory");
    assert!(error.to_string().contains("cannot record"), "{error}");
}

/// A connection the API accepts has `TCP_NODELAY` set (`send_at_once` says why).
#[tokio::test]
async fn the_api_listener_sends_each_reply_at_once() {
    use axum::serve::Listener;

    let state = AppState {
        admin_credential: None,
    };
    let listeners = bind_api_listeners(state, 0, true, None).await.unwrap();
    let (mut listener, _) = listeners.http;
    let address = listener.local_addr().unwrap();
    let (_client, (accepted, _)) = tokio::join!(
        async { TcpStream::connect(address).await.unwrap() },
        // The listener's accept, as `axum::serve` calls it.
        Listener::accept(&mut listener),
    );
    assert!(accepted.nodelay().unwrap());
}
