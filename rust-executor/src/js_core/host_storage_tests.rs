//! The key-value store of `ad4m:host` (`storageGet`, `storagePut`, `storageDelete`,
//! `storageListKeys`), run inside real language isolates on their language's SQLite file
//! (`language_kv.rs`).
//!
//! Each language runs on its own thread with its own isolate, as in the executor
//! (`LanguageRuntimeHandle::spawn`), so `in_language` starts one for each step. A second
//! call with the same directory is the same language after a restart.

use super::language_kv::{self, KV_FILE};
use super::JsCore;
use std::path::Path;
use std::time::{Duration, Instant};

/// Starts a language isolate on its own thread with `dir` as the language's storage
/// directory, loads a bundle that exposes the host's storage functions as `globalThis.kv`,
/// runs `script` and returns its result. The isolate ends with the call.
fn in_language(dir: &Path, address: &str, script: &str) -> Result<String, String> {
    let dir = dir.to_path_buf();
    let address = address.to_string();
    let script = script.to_string();
    std::thread::spawn(move || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .expect("tokio runtime")
            .block_on(async move {
                let js = JsCore::new_for_language(dir.clone(), false);
                js.set_language_context(
                    dir.to_string_lossy().into_owned(),
                    address.clone(),
                    "{}".to_string(),
                );
                js.init_for_language().await.expect("bootstrap");
                js.load_module_from_source(
                    &format!("https://ad4m.language/{address}/bundle.js"),
                    r#"import { storageGet, storagePut, storageDelete, storageListKeys } from "ad4m:host";
                       globalThis.kv = { get: storageGet, put: storagePut, del: storageDelete, list: storageListKeys };"#
                        .to_string(),
                    0,
                    crate::agent::AgentContext::main_agent(),
                )
                .await
                .expect("load test bundle");
                js.execute(&script).await
            })
    })
    .join()
    .expect("language thread")
}

#[test]
fn get_put_delete_and_list_round_trip() {
    let dir = tempfile::tempdir().unwrap();
    let out = in_language(
        dir.path(),
        "QmKvRoundTrip",
        r#"(() => {
            const seen = [];
            seen.push(kv.get("a") === null ? "none" : "some");
            kv.put("a", "1");
            kv.put("links/x", "lx");
            kv.put("links/y", "ly");
            kv.put("links0", "after the prefix");
            kv.put("linka", "before the prefix");
            kv.put("a", "2");
            seen.push(kv.get("a"));
            seen.push(kv.list("links/").join(","));
            seen.push(kv.list().length);
            kv.del("links/x");
            kv.del("never-put");
            seen.push(kv.list("links/").join(","));
            kv.put("empty", "");
            seen.push(JSON.stringify(kv.get("empty")));
            kv.put("unicode/é\u{1F600}", "\u{1F600}");
            seen.push(kv.get("unicode/é\u{1F600}"));
            return JSON.stringify(seen);
        })()"#,
    )
    .expect("the script ran");
    let seen: Vec<serde_json::Value> = serde_json::from_str(&out).unwrap();
    assert_eq!(
        seen,
        serde_json::json!([
            "none",
            "2",
            "links/x,links/y",
            5,
            "links/y",
            "\"\"",
            "\u{1F600}"
        ])
        .as_array()
        .unwrap()
        .clone()
    );
}

#[test]
fn two_languages_do_not_see_each_others_keys() {
    let a = tempfile::tempdir().unwrap();
    let b = tempfile::tempdir().unwrap();
    in_language(
        a.path(),
        "QmKvLanguageA",
        r#"(kv.put("shared-key", "from A"), "ok")"#,
    )
    .unwrap();
    in_language(
        b.path(),
        "QmKvLanguageB",
        r#"(kv.put("shared-key", "from B"), "ok")"#,
    )
    .unwrap();

    let read = r#"JSON.stringify([kv.get("shared-key"), kv.list("")])"#;
    assert_eq!(
        in_language(a.path(), "QmKvLanguageA", read).unwrap(),
        r#"["from A",["shared-key"]]"#
    );
    assert_eq!(
        in_language(b.path(), "QmKvLanguageB", read).unwrap(),
        r#"["from B",["shared-key"]]"#
    );
}

#[test]
fn the_store_survives_a_restart_of_the_isolate() {
    let dir = tempfile::tempdir().unwrap();
    in_language(
        dir.path(),
        "QmKvRestart",
        r#"(kv.put("kept", "yes"), kv.put("gone", "no"), kv.del("gone"), "ok")"#,
    )
    .unwrap();
    assert!(dir.path().join(KV_FILE).is_file());
    assert!(
        !dir.path().join("ad4m-language-kv.json").exists(),
        "no JSON KV file is written any more"
    );

    let out = in_language(
        dir.path(),
        "QmKvRestart",
        r#"JSON.stringify([kv.get("kept"), kv.get("gone"), kv.list("")])"#,
    )
    .unwrap();
    assert_eq!(out, r#"["yes",null,["kept"]]"#);
}

/// The bound is loose (a debug build on a loaded CI machine); the time and the file size are
/// printed for the record. The JSON store this replaces rewrote the whole file per write, so
/// 100,000 puts never finished in practice.
const BULK_PUTS: usize = 100_000;
const BULK_BOUND: Duration = Duration::from_secs(60);

#[test]
fn a_hundred_thousand_puts_finish_within_the_bound() {
    let dir = tempfile::tempdir().unwrap();
    let started = Instant::now();
    let out = in_language(
        dir.path(),
        "QmKvBulk",
        &format!(
            r#"(() => {{
                const value = "x".repeat(200);
                const t0 = Date.now();
                for (let i = 0; i < {BULK_PUTS}; i++) kv.put("links/" + String(i).padStart(6, "0"), value + i);
                const put = Date.now() - t0;
                const t1 = Date.now();
                let found = 0;
                for (let i = 0; i < {BULK_PUTS}; i += 10) if (kv.get("links/" + String(i).padStart(6, "0")) !== null) found++;
                const get = Date.now() - t1;
                const t2 = Date.now();
                const listed = kv.list("links/").length;
                const list = Date.now() - t2;
                return JSON.stringify({{ put, get, list, found, listed }});
            }})()"#
        ),
    )
    .expect("the bulk ran");
    let elapsed = started.elapsed();
    let m: serde_json::Value = serde_json::from_str(&out).unwrap();
    assert_eq!(m["found"], BULK_PUTS / 10);
    assert_eq!(m["listed"], BULK_PUTS);

    let on_disk: u64 = std::fs::read_dir(dir.path())
        .unwrap()
        .map(|e| e.unwrap())
        .filter(|e| e.file_name().to_string_lossy().starts_with(KV_FILE))
        .map(|e| e.metadata().unwrap().len())
        .sum();
    eprintln!(
        "{BULK_PUTS} puts: {} ms, {} gets: {} ms, list: {} ms, whole run {:?}, store on disk {} bytes",
        m["put"],
        BULK_PUTS / 10,
        m["get"],
        m["list"],
        elapsed,
        on_disk
    );
    assert!(
        elapsed < BULK_BOUND,
        "{BULK_PUTS} puts took {elapsed:?}, past {BULK_BOUND:?}"
    );
}

#[test]
fn a_failed_write_throws_to_the_language() {
    let dir = tempfile::tempdir().unwrap();
    // A store whose writes fail: SQLite runs the trigger inside the put's statement, the
    // same path a full disk or an I/O error takes.
    let conn = language_kv::open(&dir.path().join(KV_FILE)).unwrap();
    conn.execute_batch(
        "INSERT INTO kv (key, value) VALUES ('kept', 'yes');
         CREATE TRIGGER refuse_put BEFORE INSERT ON kv BEGIN SELECT RAISE(ABORT, 'disk refused'); END;
         CREATE TRIGGER refuse_delete BEFORE DELETE ON kv BEGIN SELECT RAISE(ABORT, 'disk refused'); END;",
    )
    .unwrap();
    drop(conn);

    let out = in_language(
        dir.path(),
        "QmKvFailedWrite",
        r#"(() => {
            const tried = (f) => { try { f(); return "returned"; } catch (e) { return "threw: " + e.message; } };
            return JSON.stringify([
                tried(() => kv.put("new", "v")),
                tried(() => kv.del("kept")),
                kv.get("kept"),
                kv.get("new"),
            ]);
        })()"#,
    )
    .unwrap();
    let seen: Vec<serde_json::Value> = serde_json::from_str(&out).unwrap();
    assert!(
        seen[0].as_str().is_some_and(
            |s| s.starts_with("threw: storagePut failed") && s.contains("disk refused")
        ),
        "{seen:?}"
    );
    assert!(
        seen[1]
            .as_str()
            .is_some_and(|s| s.starts_with("threw: storageDelete failed")),
        "{seen:?}"
    );
    assert_eq!(seen[2], "yes", "the failed delete left the key");
    assert!(seen[3].is_null(), "the failed put stored nothing");
}

#[test]
fn a_store_that_cannot_open_throws_on_every_call() {
    let dir = tempfile::tempdir().unwrap();
    // A directory where the file should be: SQLite cannot open it.
    std::fs::create_dir(dir.path().join(KV_FILE)).unwrap();
    let out = in_language(
        dir.path(),
        "QmKvCannotOpen",
        r#"(() => {
            try { kv.get("k"); return "returned"; } catch (e) { return "threw: " + e.message; }
        })()"#,
    )
    .unwrap();
    assert!(
        out.starts_with("threw: ") && out.contains("Cannot open the language's storage"),
        "{out}"
    );
}
