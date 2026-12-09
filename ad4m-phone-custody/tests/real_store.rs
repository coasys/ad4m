//! Make, replace and restore on two phones against a real `identity-store` binary over HTTP: the
//! path a phone with no computer takes, end to end.
//!
//! Ignored by default (it needs the binary):
//!
//! ```sh
//! IDENTITY_STORE_BIN=/path/to/identity-store cargo test --test real_store -- --ignored
//! ```
//!
//! The store runs on a free `127.0.0.1` port with its own temporary folder, and is stopped when
//! the test ends.

use std::io::{BufRead, BufReader, Read, Write};
use std::net::TcpStream;
use std::process::{Child, Command, Stdio};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use ad4m_phone_custody::{
    DeviceKeys, Header, MasterSealError, MasterSealer, PhoneIdentity, PhoneInput, PhoneScreen,
    SealError, Sealer, StoreConfig, StoreReply, StoreRequest, StoreTransport, TransportError,
};

use std::panic::AssertUnwindSafe;

/// How long the store has to say where it listens, and to take or give bytes on a request.
const STORE_WAIT: Duration = Duration::from_secs(30);

/// A child process, killed and reaped when dropped.
struct Running(Child);

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// The store's process, stopped when dropped.
struct Store {
    _process: Running,
    url: String,
    key: String,
    _dir: tempfile::TempDir,
}

/// Starts `command` and reads its first line within `wait`. The process is guarded from the
/// start: whatever fails from here on, it is stopped.
fn started(command: &mut Command, wait: Duration) -> (Running, String) {
    let mut process = Running(
        command
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("the identity store starts"),
    );
    let stdout = process.0.stdout.take().unwrap();
    // The read runs apart, so that it can be given up on; stopping the process ends it.
    let (said, first) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut line = String::new();
        let read = BufReader::new(stdout).read_line(&mut line);
        let _ = said.send(read.map(|_| line));
    });
    let line = first
        .recv_timeout(wait)
        .unwrap_or_else(|_| panic!("the store said nothing within {wait:?}"))
        .unwrap();
    (process, line)
}

/// The store `command` starts, once its first line says where it listens and with which key.
fn listening(command: &mut Command, dir: tempfile::TempDir, wait: Duration) -> Store {
    let (process, line) = started(command, wait);
    // `identity-store listening on http://<addr> store-key <multikey>`
    let mut words = line.split_whitespace();
    let url = words
        .find(|w| w.starts_with("http://"))
        .unwrap_or_else(|| panic!("the store's first line: {line}"))
        .to_string();
    let key = line
        .split_whitespace()
        .skip_while(|w| *w != "store-key")
        .nth(1)
        .unwrap_or_else(|| panic!("the store's key: {line}"))
        .to_string();
    Store {
        _process: process,
        url,
        key,
        _dir: dir,
    }
}

fn store() -> Store {
    let bin = std::env::var("IDENTITY_STORE_BIN")
        .expect("IDENTITY_STORE_BIN names the identity-store binary to run");
    let dir = tempfile::tempdir().unwrap();
    let mut command = Command::new(bin);
    command
        .env("IDENTITY_STORE_LISTEN", "127.0.0.1:0")
        .env("IDENTITY_STORE_KEY", dir.path().join("store-key"))
        .env("IDENTITY_STORE_DB", dir.path().join("store.sqlite"))
        // The store's own default for what a new log costs: what a deployed one asks.
        .env_remove("POW_BITS");
    listening(&mut command, dir, STORE_WAIT)
}

/// HTTP/1.1 over a plain socket, one connection per request: the app's transport, in the
/// smallest form a test needs.
struct Http {
    /// Each events POST sent: whether it carried a proof of work.
    appends: Mutex<Vec<bool>>,
    /// How long one read or write of the socket may wait.
    wait: Duration,
}

fn chunked(mut body: &[u8]) -> Vec<u8> {
    let mut out = Vec::new();
    loop {
        let end = body.windows(2).position(|w| w == b"\r\n").unwrap();
        let size = usize::from_str_radix(
            std::str::from_utf8(&body[..end])
                .unwrap()
                .split(';')
                .next()
                .unwrap()
                .trim(),
            16,
        )
        .unwrap();
        body = &body[end + 2..];
        if size == 0 {
            return out;
        }
        out.extend_from_slice(&body[..size]);
        body = &body[size + 2..];
    }
}

impl StoreTransport for Http {
    fn send(&self, request: StoreRequest) -> Result<StoreReply, TransportError> {
        let failed = |e: std::io::Error| TransportError::Failed {
            reason: format!("{} {}: {e}", request.method, request.url),
        };
        let rest = request.url.strip_prefix("http://").unwrap();
        let (host, path) = rest.split_at(rest.find('/').unwrap_or(rest.len()));
        let path = if path.is_empty() { "/" } else { path };
        let mut stream = TcpStream::connect(host).map_err(failed)?;
        stream.set_read_timeout(Some(self.wait)).map_err(failed)?;
        stream.set_write_timeout(Some(self.wait)).map_err(failed)?;
        let mut head = format!(
            "{} {path} HTTP/1.1\r\nhost: {host}\r\nconnection: close\r\ncontent-length: {}\r\n",
            request.method,
            request.body.len()
        );
        for h in &request.headers {
            head.push_str(&format!("{}: {}\r\n", h.name, h.value));
        }
        head.push_str("\r\n");
        stream.write_all(head.as_bytes()).map_err(failed)?;
        stream.write_all(&request.body).map_err(failed)?;
        let mut raw = Vec::new();
        stream.read_to_end(&mut raw).map_err(failed)?;
        let split = raw.windows(4).position(|w| w == b"\r\n\r\n").unwrap();
        let head = String::from_utf8_lossy(&raw[..split]).to_string();
        let mut lines = head.split("\r\n");
        let status: u16 = lines
            .next()
            .unwrap()
            .split_whitespace()
            .nth(1)
            .unwrap()
            .parse()
            .unwrap();
        let headers: Vec<Header> = lines
            .filter_map(|l| l.split_once(':'))
            .map(|(n, v)| Header {
                name: n.trim().to_lowercase(),
                value: v.trim().to_string(),
            })
            .collect();
        let body = &raw[split + 4..];
        let body = if headers
            .iter()
            .any(|h| h.name == "transfer-encoding" && h.value.contains("chunked"))
        {
            chunked(body)
        } else {
            body.to_vec()
        };
        if request.method == "POST" && request.url.ends_with("/events") {
            let sent: serde_json::Value = serde_json::from_slice(&request.body).unwrap();
            self.appends.lock().unwrap().push(!sent["pow"].is_null());
        }
        Ok(StoreReply {
            status,
            headers,
            body,
        })
    }
}

/// The device-key sealer: the label, then the bytes XORed.
struct DeviceSealer;

impl Sealer for DeviceSealer {
    fn seal(&self, label: String, plaintext: Vec<u8>) -> Result<Vec<u8>, SealError> {
        let mut out = label.into_bytes();
        out.push(0);
        out.extend(plaintext.iter().map(|b| b ^ 0x5a));
        Ok(out)
    }
    fn open(&self, label: String, sealed: Vec<u8>) -> Result<Vec<u8>, SealError> {
        let mut prefix = label.into_bytes();
        prefix.push(0);
        Ok(sealed[prefix.len()..].iter().map(|b| b ^ 0x5a).collect())
    }
    fn wipe(&self) {}
}

/// The master sealer, every prompt touched.
struct Keystore;

impl MasterSealer for Keystore {
    fn protection(&self) -> String {
        "strongbox".into()
    }
    fn seal(&self, label: String, plain: Vec<u8>, _: String) -> Result<Vec<u8>, MasterSealError> {
        let mut out = label.into_bytes();
        out.push(0);
        out.extend(plain.iter().map(|b| b ^ 0xa5));
        Ok(out)
    }
    fn open(&self, label: String, sealed: Vec<u8>, _: String) -> Result<Vec<u8>, MasterSealError> {
        let mut prefix = label.into_bytes();
        prefix.push(0);
        Ok(sealed[prefix.len()..].iter().map(|b| b ^ 0xa5).collect())
    }
    fn wipe(&self) {}
}

fn phone(store: &Store, http: &Arc<Http>) -> (tempfile::TempDir, Arc<PhoneIdentity>) {
    let dir = tempfile::tempdir().unwrap();
    let keys =
        DeviceKeys::open(dir.path().to_string_lossy().into(), Arc::new(DeviceSealer)).unwrap();
    keys.create().unwrap();
    let identity = PhoneIdentity::new(
        keys,
        http.clone(),
        Arc::new(Keystore),
        StoreConfig {
            url: store.url.clone(),
            keys: vec![store.key.clone()],
        },
    )
    .unwrap();
    (dir, identity)
}

#[test]
#[ignore = "runs the identity-store binary named by IDENTITY_STORE_BIN"]
fn make_replace_and_restore_against_the_store_binary() {
    let store = store();
    let http = Arc::new(Http {
        appends: Mutex::new(Vec::new()),
        wait: STORE_WAIT,
    });

    // Make, on the first phone.
    let (_first_dir, first) = phone(&store, &http);
    let steps = first.start_make(false).unwrap();
    let PhoneScreen::ShowWords { words } = steps.next().unwrap() else {
        panic!("the words");
    };
    let PhoneScreen::ConfirmWords { positions, .. } = steps.step(PhoneInput::WordsWritten).unwrap()
    else {
        panic!("two asked back");
    };
    steps
        .step(PhoneInput::ConfirmWords {
            first: words[positions[0] as usize - 1].clone(),
            second: words[positions[1] as usize - 1].clone(),
        })
        .unwrap();
    let started = Instant::now();
    let made = steps
        .step(PhoneInput::NameDevice {
            name: Some("First phone".into()),
        })
        .unwrap();
    let took: Duration = started.elapsed();
    let PhoneScreen::IdentityReady { did, key_id, .. } = made else {
        panic!("expected the identity, got {made:?}");
    };
    assert_eq!(key_id, "d1");
    let appends = http.appends.lock().unwrap().clone();
    assert_eq!(
        appends,
        vec![false],
        "the incept went out once, with no proof"
    );
    eprintln!("naming the device to a published identity: {took:?}");

    // Replace, on the same phone.
    let steps = first.start_rotate(false).unwrap();
    steps.next().unwrap();
    let replaced = steps
        .step(PhoneInput::TwelveWords {
            words: words.join(" "),
        })
        .unwrap();
    assert!(
        matches!(replaced, PhoneScreen::MasterReplaced { index: 1, .. }),
        "{replaced:?}"
    );

    // Restore, on a second phone, locking the first one out.
    let (_second_dir, second) = phone(&store, &http);
    let steps = second.start_restore(false).unwrap();
    steps.next().unwrap();
    let listed = steps
        .step(PhoneInput::TwelveWords {
            words: words.join(" "),
        })
        .unwrap();
    let PhoneScreen::RestoreDevices { devices, .. } = listed else {
        panic!("expected the devices, got {listed:?}");
    };
    assert_eq!(devices.len(), 1);
    assert_eq!(devices[0].name.as_deref(), Some("First phone"));
    assert_eq!(devices[0].kind.as_deref(), Some("phone-app"));
    let restored = steps
        .step(PhoneInput::LockOut {
            key_ids: vec!["d1".into()],
            name: Some("Second phone".into()),
        })
        .unwrap();
    let PhoneScreen::Restored {
        did: restored_did,
        revoked,
        ..
    } = restored
    else {
        panic!("expected restored, got {restored:?}");
    };
    assert_eq!(restored_did, did);
    assert_eq!(revoked, vec!["d1".to_string()]);
    let status = second.status().unwrap();
    assert_eq!(status.master_index, Some(2));
    assert!(
        first.status().unwrap().revoked.is_some(),
        "the first phone is locked out"
    );
}

/// Whether the process `pid` is still there, running or not yet reaped.
#[cfg(unix)]
fn alive(pid: &str) -> bool {
    Command::new("kill")
        .args(["-0", pid])
        .stderr(Stdio::null())
        .status()
        .unwrap()
        .success()
}

/// `script` in a shell, which writes its process id to `pid` and then becomes `sleep`.
#[cfg(unix)]
fn stand_in(dir: &std::path::Path, script: &str) -> Command {
    let mut command = Command::new("sh");
    command
        .arg("-c")
        .arg(format!("echo $$ > pid; {script}; exec sleep 600"))
        .current_dir(dir);
    command
}

#[cfg(unix)]
#[test]
fn a_store_with_the_wrong_first_line_or_none_is_stopped() {
    for (script, wait) in [
        ("echo something else", STORE_WAIT),
        ("true", Duration::from_millis(300)),
    ] {
        let ran = tempfile::tempdir().unwrap();
        let mut command = stand_in(ran.path(), script);
        let before = Instant::now();
        let failed = std::panic::catch_unwind(AssertUnwindSafe(|| {
            listening(&mut command, tempfile::tempdir().unwrap(), wait);
        }));
        assert!(failed.is_err(), "{script}: taken as the store");
        assert!(before.elapsed() < Duration::from_secs(60), "{script}");
        let pid = std::fs::read_to_string(ran.path().join("pid")).unwrap();
        assert!(!alive(pid.trim()), "{script}: the process was left running");
    }
}

#[test]
fn a_request_the_store_never_answers_fails_and_names_it() {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let url = format!("http://{}/v1/heads/none", listener.local_addr().unwrap());
    let http = Http {
        appends: Mutex::new(Vec::new()),
        wait: Duration::from_millis(300),
    };
    // Never accepted: the connection is made, and nothing ever comes back on it.
    let answered = http.send(StoreRequest {
        method: "GET".into(),
        url: url.clone(),
        headers: Vec::new(),
        body: Vec::new(),
    });
    let Err(TransportError::Failed { reason }) = answered else {
        panic!("no answer is a failed request");
    };
    assert!(reason.starts_with(&format!("GET {url}: ")), "{reason}");
    drop(listener);
}
