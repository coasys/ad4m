//! The test clock: present only in a build with the `test-clock` feature.
//!
//! With the feature, `serve --clock-offset` starts the clock ahead and `POST /v1/test/clock`
//! moves it on while the process runs. Without it, the option and the route do not exist.

#![cfg(unix)]

use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;
use std::process::{Child, Command, Stdio};

struct Serving {
    child: Child,
    addr: String,
    _dir: tempfile::TempDir,
}

impl Drop for Serving {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn serve(args: &[&str]) -> Serving {
    let dir = tempfile::tempdir().unwrap();
    let mut child = Command::new(env!("CARGO_BIN_EXE_identity-store"))
        .arg("serve")
        .args(args)
        .env("IDENTITY_STORE_DB", dir.path().join("store.sqlite"))
        .env("IDENTITY_STORE_KEY", dir.path().join("store-key"))
        .env("IDENTITY_STORE_LISTEN", "127.0.0.1:0")
        .stdout(Stdio::piped())
        .spawn()
        .expect("identity-store starts");
    let mut line = String::new();
    BufReader::new(child.stdout.take().unwrap())
        .read_line(&mut line)
        .unwrap();
    let addr = line
        .split("http://")
        .nth(1)
        .and_then(|rest| rest.split_whitespace().next())
        .unwrap_or_else(|| panic!("no address in {line:?}"))
        .to_string();
    Serving {
        child,
        addr,
        _dir: dir,
    }
}

/// One HTTP/1.1 call; the status and the body.
fn call(addr: &str, method: &str, path: &str, body: &str) -> (u16, String) {
    let mut stream = TcpStream::connect(addr).unwrap();
    write!(
        stream,
        "{method} {path} HTTP/1.1\r\nHost: {addr}\r\nConnection: close\r\n\
         Content-Type: application/json\r\nContent-Length: {}\r\n\r\n{body}",
        body.len()
    )
    .unwrap();
    let mut answer = String::new();
    stream.read_to_string(&mut answer).unwrap();
    let status = answer.split_whitespace().nth(1).unwrap().parse().unwrap();
    let body = answer
        .split("\r\n\r\n")
        .nth(1)
        .unwrap_or_default()
        .to_string();
    (status, body)
}

#[cfg(feature = "test-clock")]
fn unix_now() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_secs()
}

#[cfg(feature = "test-clock")]
#[test]
fn clock_starts_at_the_offset_and_moves_on_request() {
    const DAY: u64 = 86_400;
    let store = serve(&["--clock-offset", &(3 * DAY).to_string()]);
    let before = unix_now();
    let (status, body) = call(&store.addr, "GET", "/v1/test/clock", "");
    assert_eq!(status, 200, "{body}");
    let first: serde_json::Value = serde_json::from_str(&body).unwrap();
    assert_eq!(first["offsetS"], 3 * DAY);
    let now = first["now"].as_u64().unwrap();
    assert!(
        now >= before + 3 * DAY && now <= unix_now() + 3 * DAY,
        "{now}"
    );

    let (status, body) = call(
        &store.addr,
        "POST",
        "/v1/test/clock",
        r#"{"seconds":604800}"#,
    );
    assert_eq!(status, 200, "{body}");
    let moved: serde_json::Value = serde_json::from_str(&body).unwrap();
    assert_eq!(moved["offsetS"], 3 * DAY + 7 * DAY);
    assert!(moved["now"].as_u64().unwrap() >= now + 7 * DAY);

    let (status, _) = call(&store.addr, "POST", "/v1/test/clock", r#"{"seconds":-1}"#);
    assert_eq!(status, 422, "the clock does not run backwards");
}

#[cfg(feature = "test-clock")]
#[test]
fn clock_offset_must_be_a_whole_number() {
    let dir = tempfile::tempdir().unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_identity-store"))
        .args(["serve", "--clock-offset", "soon"])
        .env("IDENTITY_STORE_DB", dir.path().join("store.sqlite"))
        .env("IDENTITY_STORE_KEY", dir.path().join("store-key"))
        .env("IDENTITY_STORE_LISTEN", "127.0.0.1:0")
        .output()
        .unwrap();
    assert!(!out.status.success());
    assert!(String::from_utf8_lossy(&out.stderr).contains("not a whole number"));
}

/// A default build: no option, no route.
#[cfg(not(feature = "test-clock"))]
#[test]
fn default_build_has_no_test_clock() {
    let dir = tempfile::tempdir().unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_identity-store"))
        .args(["serve", "--clock-offset", "86400"])
        .env("IDENTITY_STORE_DB", dir.path().join("store.sqlite"))
        .env("IDENTITY_STORE_KEY", dir.path().join("store-key"))
        .env("IDENTITY_STORE_LISTEN", "127.0.0.1:0")
        .output()
        .unwrap();
    assert!(!out.status.success(), "the option must not exist");
    assert!(String::from_utf8_lossy(&out.stderr).contains("serve takes no option"));

    let store = serve(&[]);
    let (status, _) = call(&store.addr, "GET", "/v1/test/clock", "");
    assert_eq!(status, 404);
    let (status, _) = call(&store.addr, "POST", "/v1/test/clock", r#"{"seconds":1}"#);
    assert!(status == 404 || status == 405, "{status}");
}
