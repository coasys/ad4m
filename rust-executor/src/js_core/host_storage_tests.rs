//! The key-value store of `ad4m:host` (`storageGet`, `storagePut`, `storageDelete`,
//! `storageListKeys`), run inside real language isolates on their language's SQLite file
//! (`language_kv.rs`), and `writeStorageFile` of the storage file extension.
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

/// A lone surrogate would turn into U+FFFD on the way to SQLite, so a lone surrogate and
/// U+FFFD would be one key. Every storage call refuses a string that is not well-formed
/// UTF-16, and the refused calls change nothing.
#[test]
fn a_lone_surrogate_in_a_key_or_value_throws() {
    let dir = tempfile::tempdir().unwrap();
    let out = in_language(
        dir.path(),
        "QmKvLoneSurrogate",
        r#"(() => {
            const tried = (f) => { try { f(); return "returned"; } catch (e) { return e.name + ": " + e.message; } };
            const replacement = String.fromCharCode(0xFFFD);
            kv.put(replacement, "replacement char");
            kv.put("pair" + String.fromCodePoint(0x1F600), "a surrogate pair is well-formed");
            return JSON.stringify([
                tried(() => kv.put("\uD800", "lone high")),
                tried(() => kv.put("k", "lone low \uDC00")),
                tried(() => kv.get("\uD800")),
                tried(() => kv.del("\uD800")),
                tried(() => kv.list("\uDBFF")),
                kv.get(replacement),
                kv.get("k"),
                kv.list("").length,
            ]);
        })()"#,
    )
    .unwrap();
    let seen: Vec<serde_json::Value> = serde_json::from_str(&out).unwrap();
    for (i, call) in [
        "storagePut: the key",
        "storagePut: the value",
        "storageGet: the key",
        "storageDelete: the key",
        "storageListKeys: the prefix",
    ]
    .iter()
    .enumerate()
    {
        assert_eq!(
            seen[i],
            format!("TypeError: {call} is not well-formed UTF-16 (it has a lone surrogate)"),
            "{seen:?}"
        );
    }
    assert_eq!(
        seen[5], "replacement char",
        "the refused put left U+FFFD alone"
    );
    assert!(seen[6].is_null(), "the refused put stored nothing");
    assert_eq!(seen[7], 2);
}

/// `writeStorageFile` writes a temporary file in the target's directory and renames it. The
/// temporary name does not grow with the target's name, so a target name of 250 bytes (ext4
/// allows 255) is written, and no temporary file stays behind. Off Windows, `\` is a filename
/// character, not a separator: the name below holds one near its start.
#[test]
fn write_storage_file_replaces_a_file_with_a_long_name() {
    let dir = tempfile::tempdir().unwrap();
    let name = if cfg!(windows) {
        "f".repeat(250)
    } else {
        format!("f\\{}", "f".repeat(248))
    };
    let target = dir.path().join(&name);
    let target_js = serde_json::to_string(&target.to_string_lossy()).unwrap();
    let out = in_language(
        dir.path(),
        "QmWriteStorageFile",
        &format!(
            r#"(() => {{
                LANGUAGE_CONTROLLER.writeStorageFile({target_js}, "first");
                LANGUAGE_CONTROLLER.writeStorageFile({target_js}, "second");
                return LANGUAGE_CONTROLLER.readStorageFile({target_js});
            }})()"#
        ),
    )
    .expect("the writes ran");
    assert_eq!(out, "second");
    assert_eq!(std::fs::read_to_string(&target).unwrap(), "second");
    let names: Vec<String> = std::fs::read_dir(dir.path())
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    assert_eq!(names, vec![name], "no temporary file is left");
}

// ---------------------------------------------------------------------------
// Sealed storage: the files go through the host's storage ops, and a
// non-system language has no file permission of its own.
// ---------------------------------------------------------------------------

use crate::at_rest::lang_storage;
use crate::at_rest::DataKeys;
use std::sync::Arc;

fn open_keys(folder: &std::path::Path) -> Arc<DataKeys> {
    let keys = DataKeys::load(crate::at_rest::keyring_file::path_in(folder)).unwrap();
    keys.unlock(zeroize::Zeroizing::new([7u8; 32])).unwrap();
    Arc::new(keys)
}

/// A language isolate on `folder`, its files sealed under `keys`.
async fn sealed_isolate(
    folder: &std::path::Path,
    address: &str,
    system: bool,
    keys: Arc<DataKeys>,
) -> JsCore {
    std::fs::create_dir_all(folder).unwrap();
    let js = JsCore::new_for_language(folder.to_path_buf(), system);
    js.set_language_context_with_keys(
        folder.to_string_lossy().into_owned(),
        address.to_string(),
        "{}".to_string(),
        Some(keys),
    );
    js.init_for_language().await.expect("bootstrap");
    js.load_module_from_source(
        &format!("https://ad4m.language/{address}/bundle.js"),
        r#"import { storagePut, readStorageFile, writeStorageFile } from "ad4m:host";
           globalThis.__host = { storagePut, readStorageFile, writeStorageFile };"#
            .to_string(),
        0,
        crate::agent::AgentContext::main_agent(),
    )
    .await
    .expect("load test bundle");
    js
}

/// Runs `body` (JS statements that may throw) and returns "ok: <value>" or
/// "error: <name>: <message>".
fn outcome(body: &str) -> String {
    format!(
        r#"(async () => {{
            try {{ const v = await (async () => {{ {body} }})(); return "ok: " + String(v); }}
            catch (e) {{ return "error: " + (e && e.name) + ": " + (e && e.message); }}
        }})()"#
    )
}

fn js_str(s: &std::path::Path) -> String {
    serde_json::to_string(&s.to_string_lossy()).unwrap()
}

#[tokio::test]
async fn the_kv_file_is_sealed_on_disk_and_does_not_open_in_another_languages_folder() {
    let data = tempfile::tempdir().unwrap();
    let keys = open_keys(data.path());
    let a = data.path().join("languages").join("QmSealedA");
    let b = data.path().join("languages").join("QmSealedB");
    std::fs::create_dir_all(&b).unwrap();
    let js = sealed_isolate(&a, "QmSealedA", false, keys.clone()).await;

    js.execute(&outcome(
        r#"globalThis.__host.storagePut("secret-key", "a private value");
           await new Promise((r) => setTimeout(r, 0));"#,
    ))
    .await
    .unwrap();
    let raw = std::fs::read(a.join("ad4m-language-kv.json")).expect("KV file");
    assert!(
        raw.starts_with(lang_storage::MAGIC),
        "the KV file starts with the magic"
    );
    assert!(
        !raw.windows(15).any(|w| w == b"a private value"),
        "the value is not on disk in the clear"
    );
    assert!(
        std::str::from_utf8(&raw).is_err()
            || serde_json::from_slice::<serde_json::Value>(&raw).is_err(),
        "the file is not readable JSON"
    );

    // The language reads its own file back through the host.
    let path = js_str(&a.join("ad4m-language-kv.json"));
    let read = js
        .execute(&outcome(&format!(
            "return globalThis.__host.readStorageFile({path});"
        )))
        .await
        .unwrap();
    assert!(read.contains("a private value"), "{read}");

    // Moved into another language's folder, it does not open there.
    std::fs::copy(
        a.join("ad4m-language-kv.json"),
        b.join("ad4m-language-kv.json"),
    )
    .unwrap();
    let other = lang_storage::Caller {
        folder: &b,
        address: "QmSealedB",
        system: false,
    };
    let err = lang_storage::read_file(Some(&keys), other, "ad4m-language-kv.json").unwrap_err();
    assert!(
        matches!(err, lang_storage::LangStorageError::DoesNotOpen { .. }),
        "{err}"
    );
}

#[tokio::test]
async fn a_non_system_language_has_no_direct_file_access_to_its_storage_folder() {
    let data = tempfile::tempdir().unwrap();
    let keys = open_keys(data.path());
    let a = data.path().join("QmNoFiles");
    let js = sealed_isolate(&a, "QmNoFiles", false, keys).await;
    std::fs::write(a.join("planted.txt"), "plain").unwrap();
    let file = js_str(&a.join("planted.txt"));
    let new_file = js_str(&a.join("direct.txt"));
    let folder = js_str(&a);

    for body in [
        format!("return Deno.readTextFileSync({file});"),
        format!("return await Deno.readTextFile({file});"),
        format!("Deno.writeTextFileSync({new_file}, 'x'); return 'written';"),
        format!("await Deno.writeTextFile({new_file}, 'x'); return 'written';"),
        format!("return [...Deno.readDirSync({folder})].length;"),
        format!(
            "const {{ DatabaseSync }} = await import('node:sqlite'); \
             new DatabaseSync({new_file}); return 'opened';"
        ),
    ] {
        let out = js.execute(&outcome(&body)).await.unwrap();
        assert!(
            out.starts_with("error: NotCapable") || out.starts_with("error: PermissionDenied"),
            "{body}: {out}"
        );
    }
    assert!(
        !a.join("direct.txt").exists(),
        "nothing was written directly"
    );
    assert_eq!(
        std::fs::read_to_string(a.join("planted.txt")).unwrap(),
        "plain"
    );
}

#[tokio::test]
async fn a_language_cannot_read_or_write_another_languages_files() {
    let data = tempfile::tempdir().unwrap();
    let keys = open_keys(data.path());
    let a = data.path().join("QmReaderA");
    let b = data.path().join("QmOwnerB");
    std::fs::create_dir_all(&b).unwrap();
    let owner = lang_storage::Caller {
        folder: &b,
        address: "QmOwnerB",
        system: false,
    };
    lang_storage::write_file(Some(&keys), owner, "notes.json", "b's notes").unwrap();
    let js = sealed_isolate(&a, "QmReaderA", false, keys.clone()).await;

    let theirs = js_str(&b.join("notes.json"));
    for body in [
        format!("return globalThis.__host.readStorageFile({theirs});"),
        "return globalThis.__host.readStorageFile('../QmOwnerB/notes.json');".to_string(),
        format!("globalThis.__host.writeStorageFile({theirs}, 'overwritten'); return 'written';"),
        format!("return Deno.readTextFileSync({theirs});"),
    ] {
        let out = js.execute(&outcome(&body)).await.unwrap();
        assert!(out.starts_with("error:"), "{body}: {out}");
        assert!(!out.contains("b's notes"), "{body}: {out}");
    }
    assert_eq!(
        lang_storage::read_file(Some(&keys), owner, "notes.json").unwrap(),
        "b's notes"
    );
}

#[tokio::test]
async fn a_system_language_keeps_its_file_access() {
    let data = tempfile::tempdir().unwrap();
    let keys = open_keys(data.path());
    let a = data.path().join("QmSystemLanguage");
    let js = sealed_isolate(&a, "QmSystemLanguage", true, keys).await;
    let file = js_str(&a.join("direct.txt"));
    let out = js
        .execute(&outcome(&format!(
            "Deno.writeTextFileSync({file}, 'direct'); return Deno.readTextFileSync({file});"
        )))
        .await
        .unwrap();
    assert_eq!(out, "ok: direct");
    let out = js
        .execute(&outcome(
            "globalThis.__host.writeStorageFile('kept.json', 'sealed'); \
             return globalThis.__host.readStorageFile('kept.json');",
        ))
        .await
        .unwrap();
    assert_eq!(out, "ok: sealed");
    assert!(std::fs::read(a.join("kept.json"))
        .unwrap()
        .starts_with(lang_storage::MAGIC));
}
