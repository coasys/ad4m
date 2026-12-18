//! `ad4m-executor init --operator <did>`, `ad4m-executor claim <link>` and
//! `ad4m-executor link-code`: name the identity that operates this executor, and join it by
//! claiming an offer link that identity's app opened, or by showing a device string the app
//! scans.

use std::path::{Path, PathBuf};
use std::time::Duration;

use ad4m_client::ws_rpc::WsRpcClient;
use anyhow::{anyhow, bail, Context, Result};
use serde::Deserialize;
use serde_json::json;
use tokio::sync::broadcast;

/// The executor database in the data folder `init` and `run` share.
pub fn database_path(data_path: Option<&str>) -> PathBuf {
    let folder = match data_path {
        Some(path) => PathBuf::from(path),
        None => crate::startup::executor_data_path(),
    };
    folder.join("ad4m_db.sqlite")
}

/// Records `did` as the operator while the data folder's record is empty.
pub fn record_operator(db: &Path, did: &str) -> Result<()> {
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0);
    let record = rust_executor::identity::operator::record_operator_at_init(db, did, now)
        .map_err(|e| anyhow!("{e}"))?;
    println!("This executor's operator is {}.", record.scid);
    Ok(())
}

/// `ad4m-executor init [--operator <did>] [--reset]`: `init` runs the executor's init
/// (`data_path`, `seed`). With `--reset` the data folder is emptied first
/// (`reset_data_folder`, which refuses while an executor runs on it, on a
/// dangerous or non-UTF-8 canonical target, or while it holds no evidence of
/// being the executor's own — and `init --reset` refuses a `session_file`
/// that names no file or resolves inside the folder: the login cleanup after
/// the wipe removes the session it names, and the `executor.lock` the reset
/// then holds must stay, so a spelling the volume folds onto it is refused
/// with it):
/// the operator record dies with it, so nothing is checked or refused before
/// `init`, and the operator is recorded on the fresh database. Everything the
/// wipe could destroy is validated or read first: the operator must be a
/// recordable identity and the seed must read — both fail with the old state
/// untouched — and a supplied seed is staged at the wiped folder's
/// `mainnet_seed.seed`, so `init` consumes the captured bytes even when the
/// seed's own path did not survive (an in-folder alias to a file outside).
/// Everything past the wipe — the staged seed, `init`, the operator's
/// database — names the folder by the canonical target `reset_data_folder`
/// returns: the `--data-path` spelling may resolve through an entry the wipe
/// removed (a `..` through a child inside it).
/// Once the wipe completes, `on_reset` runs on the held lock and the session
/// file (the `ad4m` CLI's login state is dropped) whether or not the `init`
/// after it succeeds. The session's parent is resolved before the wipe
/// (`unyt::session_path_before_wipe`): a directory the spelling went through
/// may not survive it — a symlinked `session-dir` inside the folder pointing
/// outside — and the file the session really names is still removed then. A
/// `session_file` that names no file — a trailing separator or a `.`/`..`
/// final component — is refused rather than normalized.
/// The folder's lock stays held through all of it — `reset_data_folder`'s
/// guard — so no `run` can come up on a half-initialized folder.
/// Without `--reset`, on a data folder `init` made before (it holds the seed),
/// `--operator` records (or refuses) the operator
/// first, and without `--network-bootstrap-seed` it stops there: the folder keeps its seed
/// and everything else, and a refused operator changes nothing. A folder with the database but
/// no seed has the operator checked (or recorded) before `init` writes the seed. On a new folder
/// `init` makes it, then the operator is recorded. A folder whose seed is another network's is
/// refused before the operator is checked or recorded, and so is a supplied seed of another network.
pub fn init_with_operator(
    data_path: Option<String>,
    seed: Option<String>,
    operator: Option<&str>,
    reset: bool,
    session_file: &Path,
    init: impl FnOnce(Option<String>, Option<String>) -> Result<()>,
    on_reset: impl FnOnce(&rust_executor::exit::DataFolderLock, &Path) -> Result<()>,
) -> Result<()> {
    let mut db = database_path(data_path.as_deref());
    let mut dir = db.parent().unwrap_or_else(|| Path::new("")).to_path_buf();
    let mut data_path = data_path;
    let mut seed = seed;
    // Held from the wipe through `init` and the operator record.
    let _guard: Option<rust_executor::exit::DataFolderLock> = if reset {
        // A `--operator` that is no identity or a seed that cannot be read fails
        // here, with the old state untouched — the wipe runs only on inputs that
        // can be used.
        if let Some(operator) = operator {
            rust_executor::identity::operator::validate_operator_did(operator)
                .map_err(|e| anyhow!("{e}"))?;
        }
        let seed_data = seed
            .as_deref()
            .map(|path| {
                std::fs::read_to_string(path)
                    .with_context(|| format!("cannot read the bootstrap seed {path}"))
            })
            .transpose()?;
        // A seed `init` would refuse (another network's, or unparsable) is refused before the
        // wipe: the folder is not deleted for an `init` that then cannot run.
        if let Some(seed_data) = &seed_data {
            rust_executor::init::check_seed_text(seed_data).map_err(|e| anyhow!("{e}"))?;
        }
        // `on_reset` removes the session file `AD4M_HOSTING_SESSION` names
        // and the proof caches beside it. Pointed inside the folder being
        // reset — at its `executor.lock`, which the wipe keeps and this reset
        // then holds — that removal would free the folder for a `run` while
        // it is half-initialized. Resolve both sides before wiping: a
        // spelling a case-insensitive volume folds onto a file inside lands
        // on the same refusal.
        let canonical_target = rust_executor::init::canonical_reset_target(&dir)?;
        if crate::unyt::session_in_reset_target(session_file, &canonical_target)? {
            bail!(
                "Refusing to reset {}: AD4M_HOSTING_SESSION resolves to {} \
                 inside the data folder — the login cleanup after the wipe \
                 removes what it names, the folder's held lock included. \
                 Point it at a session file outside the data folder.",
                dir.display(),
                session_file.display()
            );
        }
        // The session's parent resolved before the wipe: a directory the
        // spelling goes through may not survive it — a symlinked
        // `session-dir` inside the folder pointing outside is removed with
        // the rest — and the original spelling then resolves to nothing while
        // the session it really names lives on. `on_reset` gets the stable
        // path so the session and its proof caches are still removed.
        let session_file = crate::unyt::session_path_before_wipe(session_file)?;
        let (guard, canonical) = rust_executor::init::reset_data_folder(&dir)?;
        // Past the wipe the canonical target it ran on is the only spelling
        // used: the original one may now resolve through an entry the wipe
        // removed (a `..` through a child inside the folder).
        dir = canonical;
        // UTF-8 is a `reset_data_folder` precondition: this cannot lose.
        data_path = Some(
            dir.to_str()
                .expect("the canonical reset target is valid UTF-8")
                .to_owned(),
        );
        db = database_path(data_path.as_deref());
        // The agent is deleted: the CLI's cached token and saved Unyt session go
        // too — whether or not the `init` after this succeeds.
        on_reset(&guard, &session_file)?;
        if let Some(seed_data) = seed_data {
            // `init` consumes the captured bytes, staged at its own target: a
            // seed given inside the wiped folder — a symlink to a file outside
            // included — has no surviving path for `init` to re-read.
            let staged = dir.join("mainnet_seed.seed");
            std::fs::write(&staged, seed_data)?;
            seed = Some(
                staged
                    .to_str()
                    .expect("the canonical reset target is valid UTF-8")
                    .to_owned(),
            );
        }
        Some(guard)
    } else {
        None
    };
    // Initialized: `init` wrote the seed. Under `--reset` the folder is fresh —
    // a `mainnet_seed.seed` there is the init input staged above.
    let existing = _guard.is_none() && dir.join("mainnet_seed.seed").exists();
    // A database without the seed may hold an operator record already: check it before `init`
    // writes the seed, so a refused operator changes nothing there either.
    let check_first = existing || db.exists();
    if let (Some(operator), true) = (operator, check_first) {
        // Another network's folder or seed is refused before the database is opened or recorded
        // into: `init` would refuse the seed only after the operator is recorded.
        if let Some(folder) = db.parent() {
            rust_executor::init::check_network(folder, seed.as_deref())
                .map_err(|e| anyhow!("{e}"))?;
        }
        record_operator(&db, operator)?;
        if existing && seed.is_none() {
            return Ok(());
        }
    }
    init(data_path, seed)?;
    if let (Some(operator), false) = (operator, check_first) {
        record_operator(&db, operator)?;
    }
    Ok(())
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Claimed {
    did: String,
    offer_id: String,
    match_code: String,
    kind: String,
    expires: u64,
    /// The claim would make its identity the operator: it binds only after
    /// `identity.acceptJoin`.
    #[serde(default)]
    needs_accept: bool,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Join {
    state: String,
    did: Option<String>,
    key_id: Option<String>,
    seq: Option<u64>,
}

/// How long after the offer's expiry the holder may still confirm
/// (`ad4m_identity_core::link::CONFIRM_GRACE_S`).
const CONFIRM_GRACE_S: u64 = 300;

/// How far past its issue an offer expires at most (`ad4m_identity_core::link::OFFER_TTL_S`).
const OFFER_TTL_S: u64 = 300;

/// Claims `offer` on the executor at `executor_url` (the operator's credential `token`), prints
/// the match code, and unless `no_wait` waits until the holder confirms or the offer ends.
///
/// A plaintext executor that is not on loopback is refused unless
/// `allow_insecure_remote` is set. [`ad4m_client::connect::refuse_insecure_remote`]
/// runs first, before the credential is placed in the socket URL.
pub async fn claim(
    executor_url: &str,
    token: &str,
    offer: &str,
    hint: Option<String>,
    no_wait: bool,
    allow_insecure_remote: bool,
) -> Result<()> {
    let executor_url = ad4m_client::connect::normalize_base_url(executor_url);
    ad4m_client::connect::refuse_insecure_remote(&executor_url, allow_insecure_remote)?;
    // The offer was issued before now, so its confirm window closes at most this far ahead:
    // neither the handshake nor the claim may outlast it.
    let window = tokio::time::Instant::now() + Duration::from_secs(OFFER_TTL_S + CONFIRM_GRACE_S);
    let closed = || anyhow!("the executor did not answer before the offer's confirm window closed");
    let client = tokio::time::timeout_at(window, WsRpcClient::connect(&executor_url, token))
        .await
        .map_err(|_| closed())?
        .with_context(|| format!("cannot reach the executor at {executor_url}"))?;
    let mut params = json!({ "offer": offer });
    if let Some(hint) = hint {
        params["hint"] = json!(hint);
    }
    let claimed: Claimed =
        tokio::time::timeout_at(window, client.call("identity.claimOffer", params))
            .await
            .map_err(|_| closed())??;
    println!("Claimed a {} offer of {}.", claimed.kind, claimed.did);
    println!("Match code: {}", claimed.match_code);
    println!("Confirm on the device that opened the offer that it shows the same code.");
    if claimed.needs_accept {
        // The person running this command pasted the offer: that is the accept the executor
        // waits for before the identity becomes its operator.
        tokio::time::timeout_at(
            window,
            client.call::<serde_json::Value>(
                "identity.acceptJoin",
                json!({ "offerId": claimed.offer_id }),
            ),
        )
        .await
        .map_err(|_| closed())??;
        println!(
            "Accepted: once confirmed, {} is this executor's operator.",
            claimed.did
        );
    }
    if no_wait {
        println!(
            "Offer {}: confirm on the app's device; identity.joinStatus reports when this executor has joined.",
            claimed.offer_id
        );
        return Ok(());
    }
    let joined = follow_claim(
        &client,
        &claimed.did,
        &claimed.offer_id,
        confirm_deadline(claimed.expires),
    )
    .await?;
    println!("{joined}");
    Ok(())
}

/// The end of the confirm window of an offer that expires at `expires`: the store takes the
/// `add` until `expires + CONFIRM_GRACE_S` (saturating: an `expires` near `u64::MAX` does not
/// wrap it).
fn confirm_deadline(expires: u64) -> u64 {
    expires.saturating_add(CONFIRM_GRACE_S)
}

/// Follows this executor's claim of `offer_id` (of `did`) through `identity.joinStatus` until
/// the holder confirms, the offer ends, or `deadline` passes.
async fn follow_claim(
    client: &WsRpcClient,
    did: &str,
    offer_id: &str,
    deadline: u64,
) -> Result<String> {
    let offer_id = offer_id.to_string();
    follow_join(
        did,
        deadline,
        || {
            client.call::<Join>(
                "identity.joinStatus",
                json!({ "offerId": offer_id.clone() }),
            )
        },
        unix_now,
        Duration::from_secs(2),
    )
    .await
}

fn unix_now() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

/// Follows the claim of an offer of `did` through `join_status` every `poll` until the holder
/// confirms it (the "Joined …" line), the offer ends, or its confirm window (`deadline` by
/// `now`, see [`confirm_deadline`]) closes. Each call and each wait between calls is cut off
/// at the window's end, so an executor that never answers cannot hold the command past it. A
/// spent offer whose log does not list this executor's key (`keyId: null`) is an error: the
/// executor did not join.
async fn follow_join<F, Fut>(
    did: &str,
    deadline: u64,
    mut join_status: F,
    now: impl Fn() -> u64,
    poll: Duration,
) -> Result<String>
where
    F: FnMut() -> Fut,
    Fut: std::future::Future<Output = Result<Join>>,
{
    let closed = || anyhow!("the holder did not confirm before the offer's confirm window closed");
    loop {
        let left = deadline.saturating_sub(now());
        if left == 0 {
            return Err(closed());
        }
        let join = tokio::time::timeout(Duration::from_secs(left), join_status())
            .await
            .map_err(|_| closed())??;
        match join.state.as_str() {
            // `awaiting-accept`: the executor holds a first-run claim until the person at its
            // computer accepts it (`identity.acceptJoin`); the caller accepts or cancels.
            "claimed" | "awaiting-accept" => {}
            "spent" => {
                let did = join.did.unwrap_or_else(|| did.to_string());
                let Some(key_id) = join.key_id else {
                    bail!(
                        "the offer was spent, but the log of {did} does not list this executor's key"
                    );
                };
                return Ok(format!(
                    "Joined {did} as {key_id} (event {}).",
                    join.seq.map_or_else(|| "?".to_string(), |s| s.to_string())
                ));
            }
            other => bail!("the offer ended unconfirmed: it is {other}"),
        }
        // Never past the window: the next turn then ends the claim on time.
        let left = Duration::from_secs(deadline.saturating_sub(now()));
        tokio::time::sleep(poll.min(left)).await;
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct PreparedDevice {
    device: String,
    expires: u64,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct LinkTicket {
    /// The device string whose pre-join inbox held the ticket.
    device: String,
    did: String,
    offer_id: String,
    match_code: String,
    #[serde(default)]
    needs_accept: bool,
}

/// The `link-ticket` event of the device string `device`; `None` for any other event, among
/// them the ticket of another preparation (a second `link-code` at the same time).
fn ticket_of(event: serde_json::Value, device: &str) -> Option<Result<LinkTicket>> {
    if event["type"] != "link-ticket" {
        return None;
    }
    match serde_json::from_value::<LinkTicket>(event) {
        Ok(ticket) if ticket.device != device => None,
        Ok(ticket) => Some(Ok(ticket)),
        Err(e) => Some(Err(e.into())),
    }
}

/// Reads the tickets of the device string `device` until `take` keeps one, which it answers
/// with `Some`. `None` is a ticket the person rejected: whoever else saw the string may have
/// sent it, so the read continues for the person's own. Past `until` the read still gives the
/// tickets already received, then ends.
async fn follow_tickets<F, Fut>(
    events: &mut broadcast::Receiver<serde_json::Value>,
    device: &str,
    until: tokio::time::Instant,
    mut take: F,
) -> Result<LinkTicket>
where
    F: FnMut(LinkTicket) -> Fut,
    Fut: std::future::Future<Output = Result<Option<LinkTicket>>>,
{
    let mut rejected = None;
    while let Ok(event) = tokio::time::timeout_at(until, events.recv()).await {
        match event {
            Ok(event) => {
                if let Some(ticket) = ticket_of(event, device) {
                    let ticket = ticket?;
                    let did = ticket.did.clone();
                    match take(ticket).await? {
                        Some(ticket) => return Ok(ticket),
                        None => rejected = Some(did),
                    }
                }
            }
            Err(broadcast::error::RecvError::Lagged(_)) => {}
            Err(e) => bail!("the executor closed the connection: {e}"),
        }
    }
    match rejected {
        Some(did) => bail!("cancelled: this executor does not join {did}"),
        None => bail!(
            "no app's offer was claimed before the device string expired (the executor's log \
             says why it refused one)"
        ),
    }
}

/// Whether the person's answer to the accept question is yes.
fn accepts(answer: &str) -> bool {
    matches!(answer.trim().to_ascii_lowercase().as_str(), "y" | "yes")
}

/// Asks the person at this terminal whether this computer joins `did`; a closed stdin is no.
async fn ask_accept(did: &str) -> Result<bool> {
    println!("Join {did} and make it this executor's operator? Only if the app shows the same code. [y/N]");
    let answer = tokio::task::spawn_blocking(|| {
        let mut line = String::new();
        std::io::stdin().read_line(&mut line).map(|_| line)
    })
    .await
    .map_err(|e| anyhow!("the question was not answered: {e}"))??;
    Ok(accepts(&answer))
}

/// `text` as a QR code of Unicode half blocks, with its quiet zone.
pub fn qr_code(text: &str) -> Result<String> {
    let code = qrcode::QrCode::new(text.as_bytes())
        .map_err(|e| anyhow!("the device string does not fit a QR code: {e}"))?;
    Ok(code
        .render::<qrcode::render::unicode::Dense1x2>()
        .quiet_zone(true)
        .build())
}

/// `ad4m-executor link-code`: asks the executor at `executor_url` (a loopback address) for a
/// fresh device string, prints it with its QR code, and once the executor claimed the offer
/// of the holder that scanned it (`link-ticket`), prints the identity and the match code and
/// follows the claim until the holder confirms. After a ticket the person rejects it waits for
/// the next one until the string expires.
pub async fn link_code(executor_url: &str, token: &str) -> Result<()> {
    if !is_loopback_url(executor_url) {
        bail!(
            "link-code runs only on the executor's own machine: {executor_url} is not a \
             loopback address (use ws://127.0.0.1:<port>/api/v1/ws)"
        );
    }
    let client = WsRpcClient::connect(executor_url, token)
        .await
        .with_context(|| format!("cannot reach the executor at {executor_url}"))?;
    let mut events = client.watch_events(json!({ "link-ticket": null })).await?;
    let prepared: PreparedDevice = client.call("identity.prepareDevice", json!({})).await?;
    println!("Scan this code with an app that holds your master key, or paste the string:");
    println!("{}", qr_code(&prepared.device)?);
    println!("{}", prepared.device);
    println!(
        "It is valid for {} minutes; run `ad4m-executor link-code` again for a new one.",
        prepared.expires.saturating_sub(unix_now()).div_ceil(60)
    );
    let until = tokio::time::Instant::now()
        + Duration::from_secs(prepared.expires.saturating_sub(unix_now()));
    let ticket = follow_tickets(&mut events, &prepared.device, until, |ticket| async {
        println!("Claimed the offer of {}.", ticket.did);
        println!("Match code: {}", ticket.match_code);
        println!("Confirm on the app that it shows the same code.");
        if ticket.needs_accept {
            // Whoever saw the device string may have sent this ticket: the executor joins
            // only once the person here accepts it.
            let offer = json!({ "offerId": ticket.offer_id });
            if !ask_accept(&ticket.did).await? {
                client
                    .call::<serde_json::Value>("identity.cancelJoin", offer)
                    .await?;
                println!("Cancelled. Waiting for another app until the device string expires.");
                return Ok(None);
            }
            client
                .call::<serde_json::Value>("identity.acceptJoin", offer)
                .await?;
        }
        Ok(Some(ticket))
    })
    .await?;
    // The event names no expiry: the offer lives at most `OFFER_TTL_S` from its claim.
    let joined = follow_claim(
        &client,
        &ticket.did,
        &ticket.offer_id,
        confirm_deadline(unix_now().saturating_add(OFFER_TTL_S)),
    )
    .await?;
    println!("{joined}");
    Ok(())
}

/// The admin credential a subcommand presents: the file `AD4M_ADMIN_CREDENTIAL_FILE` names
/// (mode 0600 or 0400), else `flag` (`--admin-credential` or `AD4M_ADMIN_CREDENTIAL`), else
/// none (an executor started with `--insecure-no-admin-credential`).
pub fn admin_credential(
    flag: Option<String>,
    env: impl Fn(&str) -> Option<String>,
) -> Result<String> {
    if let Some(path) = env("AD4M_ADMIN_CREDENTIAL_FILE").filter(|p| !p.trim().is_empty()) {
        return rust_executor::config_file::read_secret_file(Path::new(&path))
            .map_err(|e| anyhow!("{e}"));
    }
    Ok(flag
        .or_else(|| env("AD4M_ADMIN_CREDENTIAL"))
        .unwrap_or_default())
}

/// Whether `url` names a loopback host: `identity.rekey` answers only there.
fn is_loopback_url(url: &str) -> bool {
    let Ok(url) = url::Url::parse(url) else {
        return false;
    };
    match url.host() {
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        Some(url::Host::Domain(name)) => name == "localhost",
        None => false,
    }
}

#[derive(Deserialize)]
struct DeviceKeys {
    sign: String,
    enc: String,
}

/// `ad4m-executor rekey`: gives the executor at `executor_url` (a loopback address) a new main
/// wallet key, so a revoked server can link again, and prints its new device keys.
pub async fn rekey(executor_url: &str, token: &str) -> Result<()> {
    if !is_loopback_url(executor_url) {
        bail!(
            "rekey runs only on the executor's own machine: {executor_url} is not a loopback \
             address (use http://127.0.0.1:<port>)"
        );
    }
    let client = WsRpcClient::connect(executor_url, token)
        .await
        .with_context(|| format!("cannot reach the executor at {executor_url}"))?;
    let keys: DeviceKeys = client.call("identity.rekey", json!({})).await?;
    println!("This executor's device key is now {}.", keys.sign);
    println!("Its encryption key is {}.", keys.enc);
    println!("The old key is kept for history. Link this executor again: show its device string or claim an offer.");
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The device string's QR code is Unicode half blocks with a quiet zone, one text line
    /// per two module rows.
    #[test]
    fn a_device_string_prints_as_a_qr_code() {
        let text = qr_code("coasys:device:1:abc").unwrap();
        assert!(text.contains('█') || text.contains('▀') || text.contains('▄'));
        let lines: Vec<&str> = text.lines().collect();
        assert!(lines.len() > 10);
        assert!(lines
            .iter()
            .all(|l| l.chars().count() == lines[0].chars().count()));
    }

    /// A command acts only on the ticket of its own device string: another preparation's ticket
    /// and other events are skipped.
    #[test]
    fn a_ticket_of_another_device_string_is_skipped() {
        let ticket = |device: &str| {
            json!({
                "type": "link-ticket", "device": device, "did": "did:scid:coasys:1:x",
                "offerId": "o", "matchCode": "123456", "needsAccept": false
            })
        };
        assert!(ticket_of(ticket("second"), "first").is_none());
        assert!(ticket_of(json!({ "type": "agent-status" }), "first").is_none());
        let own = ticket_of(ticket("first"), "first").unwrap().unwrap();
        assert_eq!((own.device.as_str(), own.offer_id.as_str()), ("first", "o"));
        // A ticket with no device (an older executor) is an error, not a silent wait.
        let mut old = ticket("first");
        old.as_object_mut().unwrap().remove("device");
        assert!(ticket_of(old, "first").unwrap().is_err());
    }

    /// A rejected ticket does not end the command: the next one of the string may be the
    /// person's own, also when it arrived before the string expired and is read after.
    #[tokio::test]
    async fn a_rejected_ticket_is_followed_by_the_next_one() {
        let (send, mut events) = broadcast::channel(8);
        let ticket = |offer: &str| {
            json!({
                "type": "link-ticket", "device": "mine", "did": A,
                "offerId": offer, "matchCode": "123456", "needsAccept": true
            })
        };
        send.send(ticket("stranger")).unwrap();
        send.send(ticket("own")).unwrap();
        let keep_own =
            |ticket: LinkTicket| async move { Ok((ticket.offer_id == "own").then_some(ticket)) };
        // Already past: the queued tickets are still read.
        let until = tokio::time::Instant::now();
        let kept = follow_tickets(&mut events, "mine", until, keep_own)
            .await
            .unwrap();
        assert_eq!(kept.offer_id, "own");

        // With only a rejected one, the command ends with the string and says what it cancelled.
        send.send(ticket("stranger")).unwrap();
        let ended = follow_tickets(&mut events, "mine", until, keep_own).await;
        let error = ended.err().unwrap().to_string();
        assert_eq!(error, format!("cancelled: this executor does not join {A}"));
        let none = follow_tickets(&mut events, "mine", until, keep_own).await;
        assert!(none.err().unwrap().to_string().contains("expired"));
    }

    #[test]
    fn rekey_reaches_only_a_loopback_executor() {
        assert!(is_loopback_url("http://127.0.0.1:12000"));
        assert!(is_loopback_url("ws://127.0.0.1:12000/api/v1/ws"));
        assert!(is_loopback_url("ws://[::1]:12000/api/v1/ws"));
        assert!(is_loopback_url("ws://localhost:12000/api/v1/ws"));
        assert!(!is_loopback_url("ws://10.0.0.5:12000/api/v1/ws"));
        assert!(!is_loopback_url("wss://executor.example/api/v1/ws"));
        assert!(!is_loopback_url("not a url"));
    }

    #[cfg(unix)]
    #[test]
    fn the_admin_credential_comes_from_its_file_first() {
        use std::os::unix::fs::PermissionsExt;
        let dir = std::env::temp_dir().join(format!("ad4m-cli-credential-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("credential");
        std::fs::write(&file, "from-file\n").unwrap();
        std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o600)).unwrap();
        let path = file.to_string_lossy().into_owned();
        let env = |name: &str| match name {
            "AD4M_ADMIN_CREDENTIAL_FILE" => Some(path.clone()),
            "AD4M_ADMIN_CREDENTIAL" => Some("from-env".to_string()),
            _ => None,
        };
        assert_eq!(
            admin_credential(Some("from-flag".into()), env).unwrap(),
            "from-file"
        );
        let no_file =
            |name: &str| (name == "AD4M_ADMIN_CREDENTIAL").then(|| "from-env".to_string());
        assert_eq!(
            admin_credential(Some("from-flag".into()), no_file).unwrap(),
            "from-flag"
        );
        assert_eq!(admin_credential(None, no_file).unwrap(), "from-env");
        std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o644)).unwrap();
        assert!(
            admin_credential(None, env).is_err(),
            "a group-readable file is refused"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    const A: &str = "did:scid:coasys:1:QmYwAPJzv5CZsnA625s3Xf2nemtYgPpHdWEz79ojWnPbdG";
    const B: &str = "did:scid:coasys:1:QmT78zSuBmuS4z925WZfrqQ1qHaJ56DQaTfyMUF7F8ff5o";

    #[test]
    fn init_records_the_operator_once_and_refuses_another() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-operator-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let db = database_path(dir.to_str());
        record_operator(&db, A).unwrap();
        record_operator(&db, A).unwrap();
        let err = record_operator(&db, B).unwrap_err().to_string();
        assert!(
            err.contains(&format!("This executor's operator is {A}")),
            "{err}"
        );
        assert!(record_operator(&db, "did:key:z6Mk").is_err());
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn join(state: &str, key_id: Option<&str>) -> Join {
        Join {
            state: state.into(),
            did: Some(A.into()),
            key_id: key_id.map(str::to_string),
            seq: Some(1),
        }
    }

    /// A spent offer joins only with the key's id; `keyId: null` is an error.
    #[tokio::test]
    async fn a_spent_offer_without_this_executors_key_is_an_error() {
        let now = || 100;
        let answers =
            std::cell::RefCell::new(vec![join("spent", Some("d2")), join("claimed", None)]);
        let next = || {
            let answer = answers.borrow_mut().pop().unwrap();
            async move { Ok(answer) }
        };
        let joined = follow_join(A, confirm_deadline(200), next, now, Duration::ZERO)
            .await
            .unwrap();
        assert_eq!(joined, format!("Joined {A} as d2 (event 1)."));

        let refused = follow_join(
            A,
            confirm_deadline(200),
            || async { Ok(join("spent", None)) },
            now,
            Duration::ZERO,
        )
        .await;
        assert!(refused.is_err(), "{refused:?}");
        let ended = follow_join(
            A,
            confirm_deadline(200),
            || async { Ok(join("expired", None)) },
            now,
            Duration::ZERO,
        )
        .await;
        assert!(ended.unwrap_err().to_string().contains("expired"));
    }

    /// A held first-run claim (`awaiting-accept`) is followed like a claimed one until it is
    /// spent; a cancelled one ends the follow.
    #[tokio::test]
    async fn an_awaiting_accept_claim_is_followed_until_it_is_spent() {
        let now = || 100;
        let answers = std::cell::RefCell::new(vec![
            join("spent", Some("d3")),
            join("awaiting-accept", None),
            join("claimed", None),
        ]);
        let next = || {
            let answer = answers.borrow_mut().pop().unwrap();
            async move { Ok(answer) }
        };
        let joined = follow_join(A, confirm_deadline(200), next, now, Duration::ZERO)
            .await
            .unwrap();
        assert_eq!(joined, format!("Joined {A} as d3 (event 1)."));
        let ended = follow_join(
            A,
            confirm_deadline(200),
            || async { Ok(join("cancelled", None)) },
            now,
            Duration::ZERO,
        )
        .await;
        assert!(ended.unwrap_err().to_string().contains("cancelled"));
    }

    #[test]
    fn only_yes_accepts() {
        for yes in ["y\n", "Y", " yes ", "YES\r\n"] {
            assert!(accepts(yes), "{yes:?}");
        }
        for no in ["", "\n", "n", "no", "yep", "ok"] {
            assert!(!accepts(no), "{no:?}");
        }
    }

    /// An executor that never answers `identity.joinStatus` cannot hold `claim` past the
    /// confirm window, and an `expires` near `u64::MAX` does not wrap the window.
    #[tokio::test]
    async fn claim_follows_the_join_no_longer_than_the_confirm_window() {
        let start = std::time::Instant::now();
        let t0 = unix_now();
        let silent = follow_join(
            A,
            confirm_deadline(t0 + 1 - CONFIRM_GRACE_S),
            std::future::pending::<Result<Join>>,
            unix_now,
            Duration::ZERO,
        )
        .await;
        assert!(silent.is_err());
        assert!(
            start.elapsed() < Duration::from_secs(5),
            "{:?}",
            start.elapsed()
        );

        let far = follow_join(
            A,
            confirm_deadline(u64::MAX),
            || async { Ok(join("spent", Some("d2"))) },
            // Past the confirm grace: a deadline that wrapped (a release build does not check
            // overflow) would lie behind this and end the claim.
            || CONFIRM_GRACE_S + 1,
            Duration::ZERO,
        )
        .await;
        assert!(far.is_ok(), "{far:?}");
    }

    /// A wait between polls ends with the window: a claim the holder never confirms ends when
    /// the window closes, not a poll interval later.
    #[tokio::test(start_paused = true)]
    async fn the_poll_wait_ends_with_the_confirm_window() {
        let start = tokio::time::Instant::now();
        let now = || 1_000 + start.elapsed().as_secs();
        let unconfirmed = follow_join(
            A,
            confirm_deadline(1_000 + 1 - CONFIRM_GRACE_S),
            || async { Ok(join("claimed", None)) },
            now,
            Duration::from_secs(60),
        )
        .await;
        assert!(unconfirmed.is_err());
        assert_eq!(start.elapsed(), Duration::from_secs(1));
    }

    /// An executor that takes the connection and never completes the handshake cannot hold
    /// `claim` past the longest confirm window an offer can have.
    #[tokio::test(start_paused = true)]
    async fn a_silent_executor_cannot_hold_the_claim_past_the_window() {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        tokio::spawn(async move {
            let (_socket, _) = listener.accept().await.unwrap();
            std::future::pending::<()>().await;
        });
        let start = tokio::time::Instant::now();
        let refused = claim(
            &format!("http://127.0.0.1:{port}"),
            "token",
            "offer",
            None,
            true,
            false,
        )
        .await
        .expect_err("the executor never answers");
        assert!(refused.to_string().contains("confirm window"), "{refused}");
        assert_eq!(
            start.elapsed(),
            Duration::from_secs(OFFER_TTL_S + CONFIRM_GRACE_S)
        );
    }

    /// A seed file of the network named `network`.
    fn seed_of(network: &str) -> String {
        let mut seed = serde_json::to_value(rust_executor::runtime_service::BootstrapSeed {
            trusted_agents: vec![],
            known_link_languages: vec![],
            direct_message_language: String::new(),
            agent_language: String::new(),
            perspective_language: String::new(),
            neighbourhood_language: String::new(),
            language_language_bundle: String::new(),
            identity_store: None,
            network: Default::default(),
        })
        .unwrap();
        seed["network"] = network.into();
        seed.to_string()
    }

    fn own_network() -> &'static str {
        rust_executor::runtime_service::built_for().as_str()
    }

    fn other_network() -> &'static str {
        match own_network() {
            "staging" => "production",
            _ => "staging",
        }
    }

    /// `--operator` on a folder of another network is refused with its database untouched, on
    /// the branch that runs no `init` and the one that does.
    #[test]
    fn init_with_an_operator_refuses_a_folder_of_another_network() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-foreign-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("mainnet_seed.seed"), seed_of(other_network())).unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        let init = |_: Option<String>, _: Option<String>| panic!("init must not run");

        let session = dir.with_file_name("session.json");
        let ok = |_: &rust_executor::exit::DataFolderLock, _: &Path| Ok(());
        let refused = init_with_operator(path.clone(), None, Some(A), false, &session, init, ok);
        assert!(refused.unwrap_err().to_string().contains("data folder"));
        let refused = init_with_operator(
            path.clone(),
            Some("seed".into()),
            Some(A),
            false,
            &session,
            init,
            ok,
        );
        assert!(refused.is_err());
        assert!(
            !database_path(path.as_deref()).exists(),
            "no operator was recorded"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// On an existing data folder `--operator` records or refuses before init runs, and init
    /// (which rewrites the seed) runs only with a new seed; on a new folder init runs first.
    #[test]
    fn init_with_an_operator_on_an_existing_folder_keeps_its_seed() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-init-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("mainnet_seed.seed"), seed_of(own_network())).unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        let ran = std::cell::Cell::new(0);
        let init = |_: Option<String>, _: Option<String>| {
            ran.set(ran.get() + 1);
            Ok(())
        };

        let supplied = dir.join("supplied.json");
        std::fs::write(&supplied, seed_of(own_network())).unwrap();
        let supplied = Some(supplied.to_str().unwrap().to_string());
        let foreign = dir.join("foreign.json");
        std::fs::write(&foreign, seed_of(other_network())).unwrap();
        let foreign = Some(foreign.to_str().unwrap().to_string());

        // A supplied seed of another network is refused before the operator is recorded, so the
        // operator can still be recorded afterwards.
        let session = dir.with_file_name("session.json");
        let ok = |_: &rust_executor::exit::DataFolderLock, _: &Path| Ok(());
        let refused = init_with_operator(path.clone(), foreign, Some(B), false, &session, init, ok);
        assert!(refused.is_err());
        assert!(
            !database_path(path.as_deref()).exists(),
            "no operator was recorded"
        );
        init_with_operator(path.clone(), None, Some(A), false, &session, init, ok).unwrap();
        assert_eq!(ran.get(), 0, "an existing folder keeps its seed");
        let refused = init_with_operator(path.clone(), None, Some(B), false, &session, init, ok);
        assert!(refused.is_err());
        let refused = init_with_operator(
            path.clone(),
            supplied.clone(),
            Some(B),
            false,
            &session,
            init,
            ok,
        );
        assert!(refused.is_err());
        assert_eq!(ran.get(), 0, "a refused operator runs no init");
        init_with_operator(
            path.clone(),
            supplied.clone(),
            Some(A),
            false,
            &session,
            init,
            ok,
        )
        .unwrap();
        assert_eq!(ran.get(), 1, "a new seed is written");
        init_with_operator(path, None, None, false, &session, init, ok).unwrap();
        assert_eq!(ran.get(), 2, "init without --operator runs as before");

        // A new folder: init makes it, then the operator is recorded.
        let fresh = dir.join("new");
        let fresh_path = Some(fresh.to_str().unwrap().to_string());
        init_with_operator(
            fresh_path.clone(),
            None,
            Some(A),
            false,
            &session,
            |_, _| {
                std::fs::create_dir_all(&fresh)?;
                std::fs::write(fresh.join("mainnet_seed.seed"), seed_of(own_network()))?;
                Ok(())
            },
            ok,
        )
        .unwrap();
        assert!(record_operator(&database_path(fresh_path.as_deref()), B).is_err());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// `--reset` with a replacement seed of another network, or one that does not parse, is
    /// refused before the wipe: the files are as they were, and neither `on_reset` nor `init` ran.
    #[test]
    fn reset_with_a_refused_seed_leaves_the_folder_unchanged() {
        let dir =
            std::env::temp_dir().join(format!("ad4m-cli-reset-refused-{}", std::process::id()));
        let outside = std::env::temp_dir().join(format!(
            "ad4m-cli-reset-refused-seeds-{}",
            std::process::id()
        ));
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&outside);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::create_dir_all(&outside).unwrap();
        std::fs::write(dir.join("mainnet_seed.seed"), seed_of(own_network())).unwrap();
        std::fs::write(dir.join("agent.json"), "agent").unwrap();
        // A primary marker, so the folder passes the executor-state check and only the seed
        // check refuses the reset.
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        let session = outside.join("session.json");
        let init = |_: Option<String>, _: Option<String>| panic!("init must not run");
        let on_reset = |_: &rust_executor::exit::DataFolderLock, _: &Path| panic!("no reset");
        for (name, text, why) in [
            ("foreign.json", seed_of(other_network()), "network seed"),
            ("garbage.json", "not json".to_string(), "does not parse"),
        ] {
            let supplied = outside.join(name);
            std::fs::write(&supplied, text).unwrap();
            let refused = init_with_operator(
                path.clone(),
                Some(supplied.to_str().unwrap().to_string()),
                None,
                true,
                &session,
                init,
                on_reset,
            );
            let refusal = refused
                .expect_err(&format!("{name} is refused"))
                .to_string();
            assert!(refusal.contains(why), "{name}: {refusal}");
            assert_eq!(
                std::fs::read_to_string(dir.join("agent.json")).unwrap(),
                "agent"
            );
            assert_eq!(
                std::fs::read_to_string(dir.join("mainnet_seed.seed")).unwrap(),
                seed_of(own_network())
            );
        }
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&outside);
    }

    /// A folder whose database records an operator but whose seed is gone: another operator is
    /// refused before `init` writes a seed; the recorded one lets `init` make the seed.
    #[test]
    fn init_without_the_seed_checks_the_recorded_operator_first() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-noseed-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        record_operator(&database_path(path.as_deref()), A).unwrap();
        let seed = dir.join("mainnet_seed.seed");
        let init = |_: Option<String>, _: Option<String>| {
            std::fs::write(&seed, seed_of(own_network()))?;
            Ok(())
        };

        let session = dir.with_file_name("session.json");
        let ok = |_: &rust_executor::exit::DataFolderLock, _: &Path| Ok(());
        let refused = init_with_operator(path.clone(), None, Some(B), false, &session, init, ok);
        assert!(refused.is_err());
        assert!(!seed.exists(), "a refused operator writes no seed");
        init_with_operator(path, None, Some(A), false, &session, init, ok).unwrap();
        assert!(seed.exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// `init --reset` empties the data folder — agent file, database, perspectives,
    /// conductor data — before `init` repopulates it, so `run` starts with no agent.
    /// The recorded operator dies with the database: another `--operator` is recorded
    /// on the fresh database, not refused.
    #[test]
    fn init_with_reset_wipes_the_folder_and_the_operator_record() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        let ad4m_dir = dir.join("ad4m");
        std::fs::create_dir_all(ad4m_dir.join("h").join("c")).unwrap();
        std::fs::create_dir_all(dir.join("perspectives").join("a-uuid")).unwrap();
        std::fs::write(ad4m_dir.join("agent.json"), "{}").unwrap();
        std::fs::write(dir.join("mainnet_seed.seed"), "{}").unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        record_operator(&database_path(path.as_deref()), A).unwrap();
        let ran = std::cell::Cell::new(0);
        let seed = dir.join("mainnet_seed.seed");
        let init = |_: Option<String>, _: Option<String>| {
            ran.set(ran.get() + 1);
            std::fs::write(&seed, "{}")?;
            Ok(())
        };

        init_with_operator(
            path.clone(),
            None,
            Some(B),
            true,
            &dir.with_file_name("session.json"),
            init,
            |_, _| Ok(()),
        )
        .unwrap();

        assert_eq!(ran.get(), 1, "init runs on the wiped folder");
        assert!(
            !ad4m_dir.exists(),
            "the agent file and conductor data are gone"
        );
        assert!(
            !dir.join("perspectives").exists(),
            "the perspectives are gone"
        );
        assert!(seed.exists(), "init rewrote the seed");
        // B is the operator now; the old record for A is gone.
        record_operator(&database_path(path.as_deref()), B).unwrap();
        let refused = record_operator(&database_path(path.as_deref()), A)
            .unwrap_err()
            .to_string();
        assert!(
            refused.contains(&format!("This executor's operator is {B}")),
            "{refused}"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// `--reset` on a folder without any executor state is refused before `init` runs:
    /// a mistyped `--data-path` must not empty an unrelated folder.
    #[test]
    fn init_with_reset_on_an_unrelated_folder_runs_no_init() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-stray-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("notes.txt"), "not executor state").unwrap();
        let ran = std::cell::Cell::new(0);
        let init = |_: Option<String>, _: Option<String>| {
            ran.set(ran.get() + 1);
            Ok(())
        };

        let refused = init_with_operator(
            Some(dir.to_str().unwrap().to_string()),
            None,
            None,
            true,
            &dir.with_file_name("session.json"),
            init,
            |_, _| Ok(()),
        );
        assert!(refused.is_err());
        assert_eq!(ran.get(), 0, "no init runs past a refused reset");
        assert!(dir.join("notes.txt").exists(), "the folder was not emptied");
        assert!(
            !dir.join("executor.lock").exists(),
            "a refused folder keeps no trace"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// `init --reset` keeps the folder's lock from the wipe through `init` and the
    /// operator record: an executor trying to start in between is refused (79).
    /// Once the command returns, the lock is free again.
    #[test]
    fn init_with_reset_holds_the_lock_through_init_and_the_record() {
        use rust_executor::exit::{exit_code_of, DataFolderLock, ExitReason};
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-lock-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        let holder = dir.clone();
        let init = move |_: Option<String>, _: Option<String>| {
            // The guard is still held while `init` runs: a competing executor
            // start on the wiped folder is refused.
            let err = DataFolderLock::take(&holder)
                .err()
                .expect("a competing take must be refused while the reset runs");
            assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
            std::fs::write(holder.join("mainnet_seed.seed"), "{}")?;
            Ok(())
        };
        init_with_operator(
            path.clone(),
            None,
            Some(A),
            true,
            &dir.with_file_name("session.json"),
            init,
            |_, _| Ok(()),
        )
        .unwrap();
        // A competing take during the operator record would meet the same refusal;
        // here the command has ended and the lock is free again.
        assert!(
            DataFolderLock::take(&dir).is_ok(),
            "the lock is free once init --reset returns"
        );
        // And the operator was recorded while the guard was held.
        assert!(record_operator(&database_path(path.as_deref()), B).is_err());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A `--network-bootstrap-seed` inside the data folder is read before the
    /// wipe and staged at `mainnet_seed.seed` after it, so `init` consumes the
    /// captured bytes: the wiped-away path is not re-read.
    #[test]
    fn init_with_reset_consumes_a_seed_inside_the_folder() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-seed-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir.join("my-seed.json"), seed_of(own_network())).unwrap();
        let seed_path = dir.join("my-seed.json").to_str().unwrap().to_string();
        let path = Some(dir.to_str().unwrap().to_string());
        let holder = dir.clone();
        let init = move |_: Option<String>, seed: Option<String>| {
            assert_eq!(
                std::fs::read_to_string(seed.unwrap()).unwrap(),
                seed_of(own_network())
            );
            std::fs::write(holder.join("mainnet_seed.seed"), seed_of(own_network()))?;
            Ok(())
        };
        init_with_operator(
            path,
            Some(seed_path),
            None,
            true,
            &dir.with_file_name("session.json"),
            init,
            |_, _| Ok(()),
        )
        .unwrap();
        assert_eq!(
            std::fs::read_to_string(dir.join("mainnet_seed.seed")).unwrap(),
            seed_of(own_network())
        );
        assert!(
            !dir.join("my-seed.json").exists(),
            "the wiped seed file is not put back"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A `--network-bootstrap-seed` inside the data folder that is a symlink to
    /// a file outside it: the bytes are captured before the wipe removes the
    /// alias, so `init` still gets them — and the outside target survives.
    #[cfg(unix)]
    #[test]
    fn init_with_reset_consumes_a_seed_aliased_to_a_file_outside() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-alias-{}", std::process::id()));
        let outside =
            std::env::temp_dir().join(format!("ad4m-cli-reset-alias-out-{}", std::process::id()));
        for d in [&dir, &outside] {
            let _ = std::fs::remove_dir_all(d);
            std::fs::create_dir_all(d).unwrap();
        }
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(outside.join("seed.json"), seed_of(own_network())).unwrap();
        std::os::unix::fs::symlink(outside.join("seed.json"), dir.join("alias.seed")).unwrap();
        let alias = dir.join("alias.seed").to_str().unwrap().to_string();
        let holder = dir.clone();
        let init = move |_: Option<String>, seed: Option<String>| {
            // `init` is fed the captured bytes, staged at its target: the alias
            // path did not survive the wipe.
            assert_eq!(
                std::fs::read_to_string(seed.unwrap()).unwrap(),
                seed_of(own_network())
            );
            std::fs::write(holder.join("mainnet_seed.seed"), seed_of(own_network()))?;
            Ok(())
        };
        init_with_operator(
            Some(dir.to_str().unwrap().to_string()),
            Some(alias),
            None,
            true,
            &outside.join("session.json"),
            init,
            |_, _| Ok(()),
        )
        .unwrap();
        assert_eq!(
            std::fs::read_to_string(dir.join("mainnet_seed.seed")).unwrap(),
            seed_of(own_network())
        );
        assert!(
            !dir.join("alias.seed").exists(),
            "the alias died with the wipe"
        );
        assert_eq!(
            std::fs::read_to_string(outside.join("seed.json")).unwrap(),
            seed_of(own_network()),
            "the outside target survives"
        );
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&outside);
    }

    /// A `--data-path` spelled through a child of the target (`<dir>/child/..`)
    /// is canonical for the wipe — after it, `child` is gone and the spelling
    /// no longer resolves. The staged seed, `init` and the operator record run
    /// on the canonical target the reset returned, never the original spelling.
    #[test]
    fn init_with_reset_uses_the_canonical_target_past_the_wipe() {
        let dir =
            std::env::temp_dir().join(format!("ad4m-cli-reset-target-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("child")).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir.join("seed.json"), seed_of(own_network())).unwrap();
        let spelling = dir.join("child").join("..").to_str().unwrap().to_string();
        let canonical = dir.canonicalize().unwrap();
        let seed_path = dir.join("seed.json").to_str().unwrap().to_string();
        let holder = canonical.clone();
        let init = move |data_path: Option<String>, seed: Option<String>| {
            // `init` is pointed at the canonical target: resolving the
            // `child/..` spelling now would recreate what the wipe removed.
            assert_eq!(data_path.as_deref(), holder.to_str());
            assert_eq!(
                std::fs::read_to_string(seed.unwrap()).unwrap(),
                seed_of(own_network())
            );
            std::fs::write(holder.join("mainnet_seed.seed"), seed_of(own_network()))?;
            Ok(())
        };
        init_with_operator(
            Some(spelling),
            Some(seed_path),
            Some(A),
            true,
            &dir.with_file_name("session.json"),
            init,
            |_, _| {
                assert!(!dir.join("child").exists(), "the wipe completed");
                Ok(())
            },
        )
        .unwrap();

        assert!(!dir.join("child").exists(), "the wiped child stays gone");
        assert_eq!(
            std::fs::read_to_string(dir.join("mainnet_seed.seed")).unwrap(),
            seed_of(own_network())
        );
        // The operator was recorded on the canonical database.
        let refused = record_operator(&database_path(canonical.to_str()), B)
            .unwrap_err()
            .to_string();
        assert!(
            refused.contains(&format!("This executor's operator is {A}")),
            "{refused}"
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// Inputs the wipe would destroy or that cannot be used are refused before
    /// it runs: an `--operator` that is no identity and an unreadable
    /// `--network-bootstrap-seed` leave the old state untouched — and the login
    /// state stays.
    #[test]
    fn init_with_reset_refuses_bad_inputs_before_wiping() {
        let dir =
            std::env::temp_dir().join(format!("ad4m-cli-reset-inputs-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir.join("mainnet_seed.seed"), "{}").unwrap();
        let path = Some(dir.to_str().unwrap().to_string());
        let ran = std::cell::Cell::new(0);
        let init = |_: Option<String>, _: Option<String>| {
            ran.set(ran.get() + 1);
            Ok(())
        };
        let session = dir.with_file_name("session.json");
        let reset_calls = std::cell::Cell::new(0);
        let on_reset = |_: &rust_executor::exit::DataFolderLock, _: &Path| {
            reset_calls.set(reset_calls.get() + 1);
            Ok(())
        };

        // An operator that is no did:scid identity.
        let err = init_with_operator(
            path.clone(),
            None,
            Some("did:key:z6Mk-not-an-identity"),
            true,
            &session,
            init,
            on_reset,
        )
        .unwrap_err()
        .to_string();
        assert!(err.contains("is not a did:scid:coasys:1 identity"), "{err}");
        // A seed that cannot be read.
        let missing = dir.join("missing-seed.json").to_str().unwrap().to_string();
        let err = init_with_operator(
            path.clone(),
            Some(missing.clone()),
            None,
            true,
            &session,
            init,
            on_reset,
        )
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("cannot read the bootstrap seed") && err.contains(&missing),
            "{err}"
        );

        assert_eq!(ran.get(), 0, "no init ran");
        assert_eq!(reset_calls.get(), 0, "the login state was not touched");
        assert!(
            dir.join("ad4m_db.sqlite").exists(),
            "the old state survives"
        );
        assert!(dir.join("mainnet_seed.seed").exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// Once the wipe completed, the login state is dropped even when `init`
    /// fails — the agent is already deleted — while the `init` error is the
    /// one reported. A `clear` failure of its own stops `init` from running.
    #[test]
    fn init_with_reset_runs_the_login_cleanup_after_the_wipe() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-clean-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        let path = Some(dir.to_str().unwrap().to_string());

        // init fails after the wipe: the cleanup still ran, and its call count
        // shows once; the reported error is init's own.
        let session = dir.with_file_name("session.json");
        let cleaned = std::cell::Cell::new(0);
        let err = init_with_operator(
            path.clone(),
            None,
            None,
            true,
            &session,
            |_, _| Err(anyhow!("init blew up")),
            |_, _| {
                cleaned.set(cleaned.get() + 1);
                assert!(!dir.join("ad4m_db.sqlite").exists(), "the wipe completed");
                Ok(())
            },
        )
        .unwrap_err()
        .to_string();
        assert_eq!(cleaned.get(), 1);
        assert!(err.contains("init blew up"), "{err}");

        // With a seed: the wipe completed, the bytes were staged, `init` failed
        // — the cleanup has still run.
        let dir2 =
            std::env::temp_dir().join(format!("ad4m-cli-reset-clean2-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir2);
        std::fs::create_dir_all(&dir2).unwrap();
        std::fs::write(dir2.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir2.join("seed.json"), seed_of(own_network())).unwrap();
        let cleaned = std::cell::Cell::new(0);
        let err = init_with_operator(
            Some(dir2.to_str().unwrap().to_string()),
            Some(dir2.join("seed.json").to_str().unwrap().to_string()),
            None,
            true,
            &session,
            |_, _| Err(anyhow!("init blew up")),
            |_, _| {
                cleaned.set(cleaned.get() + 1);
                Ok(())
            },
        )
        .unwrap_err()
        .to_string();
        assert_eq!(cleaned.get(), 1);
        assert!(err.contains("init blew up"), "{err}");

        // A failing cleanup stops init — the folder is already wiped.
        let ran = std::cell::Cell::new(0);
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        let err = init_with_operator(
            path,
            None,
            None,
            true,
            &session,
            |_, _| {
                ran.set(ran.get() + 1);
                Ok(())
            },
            |_, _| Err(anyhow!("cleanup blew up")),
        )
        .unwrap_err()
        .to_string();
        assert_eq!(ran.get(), 0);
        assert!(err.contains("cleanup blew up"), "{err}");
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&dir2);
    }

    /// `init --reset` refuses a session path resolving inside the folder
    /// before the wipe: the login cleanup removes the session file it names,
    /// and the wipe keeps and locks this folder's `executor.lock` — deleting
    /// it would free the folder for a `run` while the reset still holds it.
    /// Resolution goes through the filesystem: a spelling through a child
    /// (`<dir>/child/../executor.lock`) lands on the same refusal, as an equal
    /// case spelling would on a case-insensitive volume.
    #[test]
    fn init_with_reset_refuses_a_session_inside_the_folder() {
        let dir =
            std::env::temp_dir().join(format!("ad4m-cli-reset-lockenv-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(dir.join("child")).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir.join("executor.lock"), "").unwrap();
        for session in [
            dir.join("executor.lock"),
            dir.join("child").join("..").join("executor.lock"),
            dir.join("sub").join("session.json"),
        ] {
            let err = init_with_operator(
                Some(dir.to_str().unwrap().to_string()),
                None,
                None,
                true,
                &session,
                |_, _| Ok(()),
                |_, _| Ok(()),
            )
            .unwrap_err()
            .to_string();
            assert!(err.contains("AD4M_HOSTING_SESSION"), "{session:?}: {err}");
            assert!(
                dir.join("ad4m_db.sqlite").exists(),
                "{session:?}: nothing was wiped"
            );
            assert!(dir.join("executor.lock").exists(), "{session:?}");
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// `init --reset` refuses a session path that is no file spelling —
    /// a trailing separator, a final `.` or `..`, or no final component at
    /// all — before the wipe: `file_name` would fold each onto a name the
    /// operator never gave. The sessions point outside the folder so the
    /// inside-the-folder refusal does not answer first.
    #[test]
    fn init_with_reset_refuses_a_session_that_names_no_file() {
        let dir =
            std::env::temp_dir().join(format!("ad4m-cli-reset-noname-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        let outside = dir.with_file_name("outside");
        std::fs::create_dir_all(&outside).unwrap();
        for session in [
            // A trailing separator: `file_name` reads the directory's name.
            PathBuf::from(format!("{}/", outside.display())),
            PathBuf::from(format!("{}/missing/", outside.display())),
            // A final `.` or `..`: `file_name` folds it away.
            outside.join("."),
            outside.join(".."),
            PathBuf::from("."),
            // No final component at all.
            PathBuf::from(std::path::MAIN_SEPARATOR.to_string()),
            PathBuf::new(),
        ] {
            let err = init_with_operator(
                Some(dir.to_str().unwrap().to_string()),
                None,
                None,
                true,
                &session,
                |_, _| panic!("init must not run"),
                |_, _| panic!("the login state must not be touched"),
            )
            .unwrap_err()
            .to_string();
            assert!(err.contains("AD4M_HOSTING_SESSION"), "{session:?}: {err}");
            assert!(
                dir.join("ad4m_db.sqlite").exists(),
                "{session:?}: nothing was wiped"
            );
            assert!(
                !dir.join("executor.lock").exists(),
                "{session:?}: refused before the lock was taken"
            );
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// A session file that is another name for the lock the reset holds — a
    /// hard link outside the folder (a case-folded spelling resolves the same
    /// way on a case-insensitive volume) — passes the inside-the-folder
    /// refusal: its own path is outside. The cleanup still never unlinks it:
    /// it is skipped by file identity.
    #[test]
    fn init_with_reset_keeps_a_session_that_is_the_held_lock() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-held-{}", std::process::id()));
        let outside =
            std::env::temp_dir().join(format!("ad4m-cli-reset-held-out-{}", std::process::id()));
        for d in [&dir, &outside] {
            let _ = std::fs::remove_dir_all(d);
            std::fs::create_dir_all(d).unwrap();
        }
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::fs::write(dir.join("executor.lock"), "").unwrap();
        let session = outside.join("session.json");
        std::fs::hard_link(dir.join("executor.lock"), &session).unwrap();
        init_with_operator(
            Some(dir.to_str().unwrap().to_string()),
            None,
            None,
            true,
            &session,
            |_, _| Ok(()),
            |held, session| crate::unyt::remove_saved_session(session, held),
        )
        .unwrap();
        assert!(
            dir.join("executor.lock").exists(),
            "the held lock survived the cleanup"
        );
        assert!(session.exists(), "its other name is kept too");
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&outside);
    }

    /// `AD4M_HOSTING_SESSION` may name a file behind a symlinked directory
    /// inside the data folder (`DATA/session-dir` -> an external config
    /// directory). The wipe deletes the link with the rest, and the cleanup
    /// still removes the session and its proof caches where they really
    /// live: the session's parent is resolved before the wipe.
    #[cfg(unix)]
    #[test]
    fn init_with_reset_removes_a_session_behind_a_symlinked_dir() {
        let dir = std::env::temp_dir().join(format!("ad4m-cli-reset-slink-{}", std::process::id()));
        let external =
            std::env::temp_dir().join(format!("ad4m-cli-reset-slink-out-{}", std::process::id()));
        for d in [&dir, &external] {
            let _ = std::fs::remove_dir_all(d);
            std::fs::create_dir_all(d).unwrap();
        }
        std::fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        std::os::unix::fs::symlink(&external, dir.join("session-dir")).unwrap();
        let session = dir.join("session-dir").join("hosting-session.json");
        std::fs::write(external.join("hosting-session.json"), "{}").unwrap();
        let proof = external.join(format!(
            "hosting-session.json.proof-{}.json",
            "a".repeat(64)
        ));
        std::fs::write(&proof, "{}").unwrap();
        std::fs::write(external.join("unrelated.txt"), "keep me").unwrap();

        init_with_operator(
            Some(dir.to_str().unwrap().to_string()),
            None,
            None,
            true,
            &session,
            |_, _| Ok(()),
            |held, session| crate::unyt::remove_saved_session(session, held),
        )
        .unwrap();
        assert!(!dir.join("session-dir").exists(), "the link was wiped");
        assert!(
            !external.join("hosting-session.json").exists(),
            "the session behind the deleted link is removed"
        );
        assert!(!proof.exists(), "its proof caches too");
        assert!(
            external.join("unrelated.txt").exists(),
            "unrelated files stay"
        );
        assert!(dir.join("executor.lock").exists(), "the held lock survives");
        let _ = std::fs::remove_dir_all(&dir);
        let _ = std::fs::remove_dir_all(&external);
    }

    const SECRET: &str = "admin-secret-should-not-travel";

    /// The error `claim` returns for `url`. The admin credential is never in it.
    /// A call that blocks on a socket fails the test after 3s.
    async fn claim_message(url: &str, allow_insecure_remote: bool) -> String {
        let result = tokio::time::timeout(
            Duration::from_secs(3),
            claim(url, SECRET, "offer", None, true, allow_insecure_remote),
        )
        .await
        .unwrap_or_else(|_| panic!("claim blocked on a socket for {url}"));
        let err = result.unwrap_err();
        let msg = format!("{err:#}");
        assert!(
            !msg.contains(SECRET),
            "the admin credential leaked into the error for {url}: {msg}"
        );
        msg
    }

    /// A remote `http://` (and `ws://`) executor is refused before `claim` puts
    /// the admin credential on a socket, and the credential is absent from the error.
    #[tokio::test]
    async fn claim_refuses_remote_http_and_omits_the_credential() {
        for url in ["http://203.0.113.55:9", "ws://203.0.113.55:9"] {
            let msg = claim_message(url, false).await;
            assert!(
                msg.contains("plaintext"),
                "expected a plaintext refusal for {url}, got {msg}"
            );
            assert!(
                msg.contains("allow_insecure_remote"),
                "the refusal for {url} does not name the flag: {msg}"
            );
        }
    }

    /// `--allow-insecure-remote` lets `claim` dial a plaintext executor off loopback.
    #[tokio::test]
    async fn claim_allows_remote_http_when_the_flag_is_set() {
        // `0.0.0.0` is not loopback. Nothing accepts the port, so the dial
        // fails at once and the error is a reachability error.
        let msg = claim_message("http://0.0.0.0:1", true).await;
        assert!(
            !msg.contains("plaintext"),
            "the flag did not permit plaintext: {msg}"
        );
        assert!(msg.contains("cannot reach"), "the flag did not dial: {msg}");
    }

    /// Loopback `http://` is allowed: 127.0.0.0/8, `::1`, and `localhost`.
    /// A listener on 127.0.0.1 sees the credential, which stays out of the error.
    #[tokio::test]
    async fn claim_allows_loopback_http() {
        use std::sync::atomic::{AtomicBool, Ordering};
        use tokio::io::AsyncReadExt;

        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let seen = std::sync::Arc::new(AtomicBool::new(false));
        let seen_task = std::sync::Arc::clone(&seen);
        tokio::spawn(async move {
            let Ok(Ok((mut sock, _))) =
                tokio::time::timeout(Duration::from_secs(2), listener.accept()).await
            else {
                return;
            };
            let mut got = Vec::new();
            let deadline = tokio::time::Instant::now() + Duration::from_secs(1);
            while tokio::time::Instant::now() < deadline {
                let mut buf = [0u8; 1024];
                match tokio::time::timeout(Duration::from_millis(200), sock.read(&mut buf)).await {
                    Ok(Ok(0)) | Ok(Err(_)) | Err(_) => break,
                    Ok(Ok(n)) => {
                        got.extend_from_slice(&buf[..n]);
                        if got.windows(SECRET.len()).any(|w| w == SECRET.as_bytes()) {
                            seen_task.store(true, Ordering::SeqCst);
                            break;
                        }
                    }
                }
            }
        });

        let msg = claim_message(&format!("http://127.0.0.1:{port}"), false).await;
        assert!(!msg.contains("plaintext"), "loopback was refused: {msg}");
        assert!(
            seen.load(Ordering::SeqCst),
            "loopback did not dial the admin credential: {msg}"
        );

        for url in [
            "http://127.0.0.1:1",
            "http://127.8.0.1:1",
            "http://localhost:1",
            "http://[::1]:1",
        ] {
            let msg = claim_message(url, false).await;
            assert!(
                !msg.contains("plaintext"),
                "loopback {url} was refused: {msg}"
            );
        }
    }

    /// `https://` and `wss://` to a non-loopback host are allowed.
    #[tokio::test]
    async fn claim_allows_https() {
        for url in ["https://0.0.0.0:1", "wss://0.0.0.0:1"] {
            let msg = claim_message(url, false).await;
            assert!(
                !msg.contains("plaintext"),
                "TLS {url} was refused as plaintext: {msg}"
            );
            assert!(
                msg.contains("cannot reach"),
                "TLS {url} did not dial: {msg}"
            );
        }
    }
}
