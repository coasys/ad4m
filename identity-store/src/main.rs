//! `identity-store [serve]` runs the store; `identity-store keygen` makes the head key and
//! prints its public multikey for the executors' `identity.storeKeys`.
//!
//! `identity-store export [--db <file>]` writes every identity of the database (default
//! `IDENTITY_STORE_DB`) as NDJSON on stdout; `identity-store import [--db <file>]` reads that
//! NDJSON from stdin into a store database (default `IDENTITY_STORE_DB`) under the head key
//! file `IDENTITY_STORE_KEY`, which must be the old store's. That is how identities cross a
//! change the new build cannot read (the store has no migrations); see `transfer.rs`.
//!
//! `identity-store vouch-keys [--db <file>]` prints the vouching keys the store learned from
//! the service, one per line; `identity-store forget-vouch-key <multikey> [--db <file>]` drops
//! one for good, so the notes it signed stop passing and the store never learns it again
//! (`vouch.rs`). Both work on the file of a running
//! store, which reads the keys at every check.
//!
//! Configuration (environment):
//!
//! | Variable | Default | |
//! |---|---|---|
//! | `IDENTITY_STORE_DB` | `identity-store.sqlite` | the SQLite file |
//! | `IDENTITY_STORE_KEY` | `store-key` | the head key file; `serve` makes one when it is missing |
//! | `IDENTITY_STORE_LISTEN` | `0.0.0.0:8080` | the listen address; port 0 picks a free port |
//! | `POW_BITS` | `22` | the proof-of-work cost `GET /v1/pow` publishes |
//! | `CORS_ORIGINS` | none | comma-separated origins allowed from a browser; `*` allows any |
//! | `FEED_TOKEN` | none | the mirror token of `GET /v1/feed` |
//! | `IDENTITY_BURST` | `10` | writes per identity at once (the identity bucket); each writing key gets 6/10 of it; 0 counts as 1 |
//! | `IDENTITY_REFILL_S` | `60` | seconds per write the identity bucket refills; a key's bucket takes twice as long |
//! | `HELD_LOG_BYTES` | 256 MiB | the most heap the held folds take together; at least twice `LOG_FOLD_BYTES` |
//! | `LOG_FOLD_BYTES` | 16 MiB | the per-log budget: the most heap one log's fold may take without revoked keys; the whole fold at most twice it |
//! | `IDENTITY_SERVICES` | none | base URL of the identity services (`https://coasys.id`, no path): vouching tokens are redeemed at `{it}/api/vouch/redeem` |
//! | `VOUCH_CREDENTIAL`, `VOUCH_CREDENTIAL_FILE` | none | the store's bearer at the vouching service (the file wins; the secret is never logged) |
//! | `VOUCH_KEYS` | none | comma-separated vouching multikeys, the full list the store trusts (in a rotation, old and new); empty: every key `{IDENTITY_SERVICES}/api/vouch/key` answered, kept in the database |
//! | `MEMBRANE_AUD` | none | the store's own authority (`id-store.example` or `host:port`, as in the seed's identity store URL): `PUT /v1/agents/{did}` of a `did:key` then needs a membrane (`401 membrane-required`); set but blank: the store does not start; required for a Coasys store |
//! | `VOUCH_REQUIRED` | `false` | `true`: a new log needs a vouching token (`403 vouch-required`); needs `IDENTITY_SERVICES` |
//!
//! `serve` sweeps expired inbox messages and requests every minute.
//! On start, `serve` prints `identity-store listening on http://<addr> store-key <multikey>`.

use std::path::PathBuf;
use std::process::ExitCode;

use identity_store::{
    db::Db, router, system_clock, transfer, vouch, Settings, Store, StoreKey, SWEEP_EVERY_S,
};

fn env_or(name: &str, default: &str) -> String {
    std::env::var(name).unwrap_or_else(|_| default.to_string())
}

fn number<T: std::str::FromStr>(name: &str, default: T) -> Result<T, String> {
    match std::env::var(name) {
        Ok(v) => v
            .parse::<T>()
            .map_err(|_| format!("{name}={v} is not a whole number")),
        Err(_) => Ok(default),
    }
}

/// `MEMBRANE_AUD`, trimmed. Unset: no membrane for an agent record. Set but blank: refused, so
/// a value of only blanks never turns the membrane off without a word.
fn membrane_aud(value: Option<String>) -> Result<Option<String>, String> {
    match value {
        None => Ok(None),
        Some(value) if value.trim().is_empty() => Err(
            "MEMBRANE_AUD is set but blank: name the store's own host, or leave it unset".into(),
        ),
        Some(value) => Ok(Some(value.trim().to_string())),
    }
}

fn settings() -> Result<Settings, String> {
    let defaults = Settings::default();
    let cors_origins = std::env::var("CORS_ORIGINS")
        .map(|v| {
            v.split(',')
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
                .collect()
        })
        .unwrap_or_default();
    let feed_token = std::env::var("FEED_TOKEN").ok().filter(|t| !t.is_empty());
    let identity_services = std::env::var("IDENTITY_SERVICES")
        .ok()
        .map(|u| u.trim().trim_end_matches('/').to_string())
        .filter(|u| !u.is_empty());
    let credential_text = match std::env::var("VOUCH_CREDENTIAL_FILE") {
        Ok(path) => Some(
            std::fs::read_to_string(&path)
                .map_err(|e| format!("VOUCH_CREDENTIAL_FILE {path}: {e}"))?,
        ),
        Err(_) => std::env::var("VOUCH_CREDENTIAL").ok(),
    };
    let vouch_credential = credential_text
        .map(|t| t.trim().to_string())
        .filter(|t| !t.is_empty())
        .map(identity_store::vouch::Credential);
    let vouch_keys = std::env::var("VOUCH_KEYS")
        .map(|v| {
            v.split(',')
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
                .collect()
        })
        .unwrap_or_default();
    let deny_dids = std::env::var("DENY_DIDS")
        .map(|v| {
            v.split(',')
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
                .collect()
        })
        .unwrap_or_default();
    let membrane_aud = membrane_aud(std::env::var("MEMBRANE_AUD").ok())?;
    let vouch_required = match std::env::var("VOUCH_REQUIRED") {
        Ok(v) => match v.trim() {
            "true" | "1" => true,
            "false" | "0" | "" => false,
            other => return Err(format!("VOUCH_REQUIRED={other} is not true or false")),
        },
        Err(_) => false,
    };
    let settings = Settings {
        identity_services,
        vouch_credential,
        vouch_keys,
        vouch_required,
        deny_dids,
        membrane_aud,
        pow_bits: number("POW_BITS", defaults.pow_bits)?,
        feed_token,
        cors_origins,
        identity_burst: number("IDENTITY_BURST", defaults.identity_burst)?,
        identity_refill_s: number("IDENTITY_REFILL_S", defaults.identity_refill_s)?,
        held_log_bytes: number("HELD_LOG_BYTES", defaults.held_log_bytes)?,
        log_fold_bytes: number("LOG_FOLD_BYTES", defaults.log_fold_bytes)?,
    };
    settings.check()?;
    Ok(settings)
}

async fn serve() -> Result<(), String> {
    let key_path = PathBuf::from(env_or("IDENTITY_STORE_KEY", "store-key"));
    let key = StoreKey::load_or_create(&key_path).map_err(|e| e.to_string())?;
    let db = Db::open(env_or("IDENTITY_STORE_DB", "identity-store.sqlite"))
        .map_err(|e| format!("{:?}", e.body))?;
    let store = Store::new(db, key, system_clock(), settings()?);
    let listen = env_or("IDENTITY_STORE_LISTEN", "0.0.0.0:8080");
    let listener = tokio::net::TcpListener::bind(&listen)
        .await
        .map_err(|e| format!("bind {listen}: {e}"))?;
    let addr = listener.local_addr().map_err(|e| e.to_string())?;
    let shutdown = shutdown();
    println!(
        "identity-store listening on http://{addr} store-key {}",
        store.key.multikey()
    );
    let sweeper = store.clone();
    tokio::spawn(async move {
        let mut every = tokio::time::interval(std::time::Duration::from_secs(SWEEP_EVERY_S));
        loop {
            every.tick().await;
            if let Err(e) = sweeper.sweep() {
                eprintln!("identity-store: sweep failed: {:?}", e.body);
            }
        }
    });
    axum::serve(listener, router(store))
        .with_graceful_shutdown(shutdown)
        .await
        .map_err(|e| e.to_string())
}

/// Resolves on SIGINT, or on SIGTERM (what `docker stop` and service managers send).
///
/// The handlers are registered when this is called, not when the future is first polled:
/// `serve` calls it before it prints that it listens, so a signal sent from then on shuts it
/// down cleanly instead of taking the default action.
fn shutdown() -> impl std::future::Future<Output = ()> {
    #[cfg(unix)]
    {
        use tokio::signal::unix::{signal, SignalKind};
        let interrupt = signal(SignalKind::interrupt());
        let terminate = signal(SignalKind::terminate());
        async move {
            let wait = |stream: std::io::Result<tokio::signal::unix::Signal>| async move {
                match stream {
                    Ok(mut signal) => {
                        signal.recv().await;
                    }
                    Err(_) => std::future::pending().await,
                }
            };
            tokio::select! {
                () = wait(interrupt) => {}
                () = wait(terminate) => {}
            }
        }
    }
    #[cfg(not(unix))]
    async {
        let _ = tokio::signal::ctrl_c().await;
    }
}

fn keygen() -> Result<(), String> {
    let key_path = PathBuf::from(env_or("IDENTITY_STORE_KEY", "store-key"));
    let key = StoreKey::create(&key_path).map_err(|e| e.to_string())?;
    println!("{}", key.multikey());
    Ok(())
}

/// The database file named by `--db <file>` in `args`, else `IDENTITY_STORE_DB` as `serve` reads it.
fn db_path(args: &[String]) -> Result<PathBuf, String> {
    match args {
        [] => Ok(PathBuf::from(env_or(
            "IDENTITY_STORE_DB",
            "identity-store.sqlite",
        ))),
        [flag, file] if flag == "--db" => Ok(PathBuf::from(file)),
        _ => Err("the only option is --db <file>".into()),
    }
}

/// `export`: every identity of the database as NDJSON on stdout (`transfer.rs`).
fn export(args: &[String]) -> Result<ExitCode, String> {
    let path = db_path(args)?;
    let mut out = std::io::BufWriter::new(std::io::stdout().lock());
    let (identities, key_agents) = transfer::export(&path, &mut out)?;
    eprintln!(
        "identity-store: exported {identities} identities and {key_agents} did:key agent records"
    );
    Ok(ExitCode::SUCCESS)
}

/// `import`: NDJSON from stdin into the database, under the head key file (which must exist: a
/// new key would sign heads the old receipts do not match). Fails when a line did.
fn import(args: &[String]) -> Result<ExitCode, String> {
    let path = db_path(args)?;
    let key_path = PathBuf::from(env_or("IDENTITY_STORE_KEY", "store-key"));
    let key = StoreKey::load(&key_path).map_err(|e| e.to_string())?;
    let db = Db::open(&path).map_err(|e| format!("{:?}", e.body))?;
    let store = Store::new(db, key, system_clock(), settings()?);
    let summary = transfer::import(&store, std::io::stdin().lock(), &mut std::io::stderr())?;
    println!(
        "imported {} identities and {} did:key agent records, {} lines failed",
        summary.identities, summary.key_agents, summary.failed
    );
    Ok(if summary.failed == 0 {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    })
}

/// `vouch-keys`: the learned vouching keys of the database, one per line.
fn vouch_keys(args: &[String]) -> Result<ExitCode, String> {
    let db = Db::open(db_path(args)?).map_err(|e| format!("{:?}", e.body))?;
    let conn = db.lock().map_err(|e| format!("{:?}", e.body))?;
    for key in vouch::learned_keys(&conn).map_err(|e| format!("{:?}", e.body))? {
        println!("{key}");
    }
    Ok(ExitCode::SUCCESS)
}

/// `forget-vouch-key <multikey>`: drops a learned vouching key and keeps the store from learning
/// it again. A key the store has not learned yet is recorded as forgotten too. It takes the bare
/// multikey or `did:key:<multikey>`, and refuses anything else.
fn forget_vouch_key(args: &[String]) -> Result<ExitCode, String> {
    let Some((key, rest)) = args.split_first() else {
        return Err("forget-vouch-key needs the multikey".into());
    };
    // A note names its voucher as `did:key:<multikey>`: take that form too.
    let key = key.strip_prefix("did:key:").unwrap_or(key);
    if !ad4m_identity_core::is_ed25519_multikey(key) {
        return Err(format!(
            "forget-vouch-key: {key:?} is not an Ed25519 multikey (z6Mk…, or did:key:z6Mk…); \
             nothing was changed"
        ));
    }
    let db = Db::open(db_path(rest)?).map_err(|e| format!("{:?}", e.body))?;
    let conn = db.lock().map_err(|e| format!("{:?}", e.body))?;
    let held = vouch::forget_key(&conn, key, identity_store::system_clock()())
        .map_err(|e| format!("{:?}", e.body))?;
    let what = if held {
        "removed the learned vouching key"
    } else {
        "the store had not learned the vouching key"
    };
    eprintln!(
        "identity-store: {what} {key}; it is forgotten and never learned again. This does not \
         change VOUCH_KEYS: when VOUCH_KEYS is set, it alone decides which keys pass"
    );
    Ok(ExitCode::SUCCESS)
}

#[tokio::main]
async fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let command = args.first().map_or("serve", String::as_str);
    let rest = args.get(1..).unwrap_or_default();
    let result = match command {
        "serve" => serve().await.map(|()| ExitCode::SUCCESS),
        "keygen" => keygen().map(|()| ExitCode::SUCCESS),
        "export" => export(rest),
        "import" => import(rest),
        "vouch-keys" => vouch_keys(rest),
        "forget-vouch-key" => forget_vouch_key(rest),
        other => Err(format!(
            "unknown command {other}; use serve, keygen, export, import, vouch-keys or \
             forget-vouch-key"
        )),
    };
    match result {
        Ok(code) => code,
        Err(e) => {
            eprintln!("identity-store: {e}");
            ExitCode::FAILURE
        }
    }
}

#[cfg(test)]
mod tests {
    use super::membrane_aud;

    #[test]
    fn a_blank_membrane_aud_is_refused_and_an_unset_one_is_off() {
        for blank in ["", " ", "\t", " \t "] {
            assert!(membrane_aud(Some(blank.into())).is_err(), "{blank:?}");
        }
        assert_eq!(membrane_aud(None), Ok(None));
        assert_eq!(
            membrane_aud(Some(" ids.example ".into())),
            Ok(Some("ids.example".into()))
        );
    }
}
