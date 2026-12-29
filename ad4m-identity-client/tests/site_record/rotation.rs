//! A restore that rotates the master key and locks out devices
//! (`ad4m_identity_core::site_rotation`), and the key log file (`key_log_file`), against the store
//! and beside the client library.

use ad4m_identity_client::flows::master::{refresh_master, Refreshed};
use ad4m_identity_client::flows::rotate::rotate as client_rotate;
use ad4m_identity_client::Vault;
use ad4m_identity_core::key_log_file::{self, Page};
use ad4m_identity_core::record::{attest_recovery_key, seal_record};
use ad4m_identity_core::site_rotation::{
    devices, send_master, settle, Choice, Pending, Settled, WordsRotation,
};
use ad4m_identity_core::{encode_x25519_multikey, scid_of};

use super::*;

/// Who the key index says has `key`: the `did` the page gives to `build`.
async fn owner(router: &Router, key: &str) -> Option<String> {
    let (status, body) = http(router, "GET", &format!("/v1/keys/{key}"), "", None).await;
    match status {
        404 => None,
        200 => Some(body["did"].as_str().unwrap().to_string()),
        _ => panic!("{status} {body}"),
    }
}

async fn post(router: &Router, scid: &str, events: &[Event]) -> (u16, Value) {
    let body = json!({ "events": events }).to_string();
    let path = format!("/v1/logs/{scid}/events");
    http(router, "POST", &path, &body, None).await
}

fn ids(list: &[&str]) -> Vec<String> {
    list.iter().map(|id| id.to_string()).collect()
}

fn choice(keep: &[&str], revoke: &[&str]) -> Choice {
    Choice {
        keep: ids(keep),
        revoke: ids(revoke),
        since: None,
    }
}

/// Steps 3 and 4 of the page on the log as it is now, not sent.
async fn build(
    router: &Router,
    scid: &str,
    entropy: u8,
    choice: &Choice,
) -> Result<(MasterKey, Pending), Failure> {
    build_after(router, scid, entropy, choice, None).await
}

/// [`build`] after the store refused `refused`.
async fn build_after(
    router: &Router,
    scid: &str,
    entropy: u8,
    choice: &Choice,
    refused: Option<&Pending>,
) -> Result<(MasterKey, Pending), Failure> {
    let words = WordsRotation::new(&[entropy; 16]).unwrap();
    let events = log(router, scid).await;
    let owner = owner(router, &words.next_key(&events)?).await;
    let now = SystemClock.now();
    words.build(
        &marks(scid),
        &events,
        owner.as_deref(),
        choice,
        refused,
        now,
    )
}

async fn settled(router: &Router, scid: &str, built: &(MasterKey, Pending)) -> Settled {
    let events = log(router, scid).await;
    settle(&marks(scid), &built.0, &built.1, &events).unwrap()
}

/// A page on a new phone after a rotation: its own key, and the record opened by the words.
async fn new_phone(router: &Router, scid: &str, master: MasterKey, seed: u8, entropy: u8) -> Phone {
    let mut page = Phone {
        browser: Browser::new(router, scid, seed, "New phone", None),
        master,
    };
    page.add_own_key().await;
    page.browser.record =
        SiteRecord::with_words(marks(scid), &store_did(), &[entropy; 16]).unwrap();
    page
}

/// The whole restore. The host and the computer that stay go on; the lost phone is out, with its
/// old master key and with its device key.
#[tokio::test]
async fn a_restore_locks_out_the_lost_phone_and_nothing_else() {
    let (router, _dir) = store();
    let mut lost = Phone::created(&router, 101).await;
    let scid = lost.browser.scid.clone();
    let (host_id, host) = lost.join_host(102).await;
    let mut computer = Browser::new(&router, &scid, 103, "Firefox", None);
    let computer_id = lost.link(&computer).await;
    lost.save(&[
        host_change(&host_id, "Host", "https://host.example"),
        browser_change(&computer_id, "Firefox"),
    ])
    .await;
    let old_log = lost.events().await;
    // The lost phone has a write in its hands, and an open offer.
    let late_write = lost.build(&[]).await.unwrap();
    let now = SystemClock.now();
    let late_offer =
        holder::open_offer(&lost.master, &old_log, STORE_URL, now, &mut OsRng).unwrap();

    let words = WordsRotation::new(&[101; 16]).unwrap();
    let did = owner(&router, &words.first_key().unwrap()).await.unwrap();
    assert_eq!(scid_of(&did), Some(scid.as_str()));
    let record = words_open(&router, &scid, 101, 0).await;
    let shown = devices(&old_log, Some(&record)).unwrap();
    let names: Vec<_> = shown.iter().map(|d| (d.name.as_deref(), d.life)).collect();
    assert_eq!(
        names,
        [
            (Some("Phone browser"), "sign-in"),
            (Some("Host"), "device"),
            (Some("Firefox"), "sign-in"),
        ]
    );

    let picked = choice(&[&host_id, &computer_id], &["d1"]);
    let built = build(&router, &scid, 101, &picked).await.unwrap();
    assert_eq!((built.0.index, built.1.events.len()), (1, 2));
    let (status, answer) = post(&router, &scid, &built.1.events).await;
    assert_eq!(status, 200, "{answer}");
    assert_eq!(settled(&router, &scid, &built).await, Settled::Done);

    let mut page = new_phone(&router, &scid, built.0, 104, 101).await;
    let own = page.browser.key_id().await;
    page.save(&[browser_change(&own, "New phone")]).await;
    let listed = page.list().await.unwrap().unwrap();
    assert!(listed.recoverable && !listed.stale);
    assert_eq!(listed.writer, "m1");
    assert!(!listed.record.devices.contains_key("d1"));

    // What stays, works: the computer lists the host, the host's app reads and writes.
    let seen = computer.list_as_device().await.unwrap().unwrap();
    assert_eq!(seen.hosts[0].url, "https://host.example");
    let vault = MemoryVault::new();
    client_record::write(&host, &vault, &did, &[], &OsRandom)
        .await
        .unwrap();
    assert_eq!(host.status().await.unwrap().did, Some(did.clone()));

    // The lost phone, with the log of today, signs nothing.
    let events = log(&router, &scid).await;
    let own_key = OwnKeyLink::open(
        &lost.master,
        &events,
        &Signer::key(&SigningKey::from_bytes(&[105; 32])),
        &EncKey::from_secret([105; 32]).multikey(),
        now,
        &mut OsRng,
    );
    assert_eq!(own_key.err().unwrap().reason, "NotMaster");
    let revoke = sign_revoke(&lost.master, &events, &ids(&[&host_id]));
    assert_eq!(revoke.unwrap_err().reason, "NotMaster");
    // With the log of yesterday it can sign, and the store takes none of it: an add, a revoke, an
    // offer, a read and a write of the record.
    let stale = fold(&old_log);
    let old_master = SigningKey::from_bytes(&lost.master.secret);
    let event = build::revoke(&stale, &old_master, &ids(&[&host_id]), None).unwrap();
    assert_eq!(post(&router, &scid, &[event]).await.0, 409);
    let offer = serde_json::to_string(&late_offer.signed_offer).unwrap();
    let offers = format!("/v1/offers/{scid}");
    let (status, answer) = http(&router, "POST", &offers, &offer, None).await;
    assert!(status >= 400, "{status} {answer}");
    let header = Some(late_write.header.clone());
    let (status, answer) = http(&router, "PUT", &late_write.path, &late_write.body, header).await;
    assert!(status >= 400, "{status} {answer}");
    let header = holder::sign_store_request(
        &lost.master,
        &old_log,
        &store_did(),
        "GET",
        &lost.browser.record.path(),
        b"",
        now,
        &mut OsRng,
    )
    .unwrap();
    let path = lost.browser.record.path();
    let (status, answer) = http(&router, "GET", &path, "", Some(header)).await;
    assert!(status == 401 || status == 403, "{status} {answer}");
    assert_eq!(lost.browser.get_as_device().await.0, 403);
    // A web login: an executor asks the log for the signing key (`key_login.rs`).
    let chain = fold(&events);
    let head = chain.head().seq;
    let state = chain.state();
    assert!(!state.key_valid_at("m0", head) && !state.key_valid_at("d1", head));
    assert!(state.key_valid_at("m1", head) && state.key_valid_at(&computer_id, head));
}

/// The thief acts first: a key added after the person chose is not let through, a log frozen by
/// a rival event takes the rotation, and other words change nothing.
#[tokio::test]
async fn a_thief_that_acts_first_is_locked_out_too() {
    let (router, _dir) = store();
    let mut thief = Phone::created(&router, 111).await;
    let scid = thief.browser.scid.clone();
    let picked = choice(&[], &["d1"]);
    let early = build(&router, &scid, 111, &picked).await.unwrap();
    let (thiefs, _) = thief.join_host(112).await;

    let (status, _) = post(&router, &scid, &early.1.events).await;
    assert_eq!(status, 409);
    let again = Settled::Again {
        current: false,
        left: ids(&["d1"]),
    };
    assert_eq!(settled(&router, &scid, &early).await, again);
    let refused = build(&router, &scid, 111, &picked).await.unwrap_err();
    assert_eq!(refused.reason, "NewDevices");
    assert!(refused.detail.contains(&thiefs), "{refused}");

    let events = thief.events().await;
    let before = fold(&events[..events.len() - 1]);
    let old = SigningKey::from_bytes(&thief.master.secret);
    let rival = build::revoke(&before, &old, &ids(&["d1"]), None).unwrap();
    let (_, frozen) = post(&router, &scid, &[rival]).await;
    assert_eq!(frozen["error"], "forked");

    let picked = choice(&[], &["d1", &thiefs]);
    for other in [&choice(&["d1"], &["d1", &thiefs]), &choice(&[], &["d9"])] {
        assert!(build(&router, &scid, 111, other).await.is_err());
    }
    let strangers = build(&router, &scid, 113, &picked).await.unwrap_err();
    assert_eq!(strangers.reason, "NotTheseWords");
    let late = Choice {
        since: Some((SystemClock.now() + 60) * 1000),
        ..picked.clone()
    };
    let late = build(&router, &scid, 111, &late).await.unwrap_err();
    assert_eq!(late.reason, "Since");

    // Refused once, the first new master key has a fork at the store: one more goes past it.
    let built = build_after(&router, &scid, 111, &picked, Some(&early.1))
        .await
        .unwrap();
    assert_eq!((built.0.index, built.1.events.len()), (2, 3));
    let (status, answer) = post(&router, &scid, &built.1.events).await;
    assert_eq!(status, 200, "{answer}");
    assert_eq!(settled(&router, &scid, &built).await, Settled::Done);
    let events = log(&router, &scid).await;
    assert!(devices(&events, None).unwrap().is_empty());
    let mut page = new_phone(&router, &scid, built.0, 114, 111).await;
    page.save(&[]).await;
    assert!(page.list().await.unwrap().unwrap().recoverable);
}

/// The page closes at each place: before the publish, after it with no answer, and before the
/// record write. What it kept is the sealed key and the `Pending`, never the words.
#[tokio::test]
async fn a_page_that_closed_goes_on_without_the_words() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 121).await;
    let scid = phone.browser.scid.clone();
    let (host_id, _) = phone.join_host(122).await;
    phone.save(&[]).await;
    let marks_before = phone.browser.record.marks().clone();
    let short = phone.events().await[..1].to_vec();

    // "Change my key", with no lost phone: the page's own key stays.
    let since = SystemClock.now() * 1000;
    let picked = Choice {
        since: Some(since),
        ..choice(&["d1"], &[&host_id])
    };
    let (master, pending) = build(&router, &scid, 121, &picked).await.unwrap();
    let kept = serde_json::to_string(&pending).unwrap();
    assert!(!kept.contains(&bs58::encode(&master.secret[..]).into_string()));
    let built: (_, Pending) = (master, serde_json::from_str(&kept).unwrap());

    let Settled::Send { events } = settled(&router, &scid, &built).await else {
        panic!("nothing was sent yet");
    };
    assert_eq!(events, built.1.events);
    // A log that ends before what the page used, and one that ends before the rotation's place.
    for marks in [&marks_before, &marks(&scid)] {
        let old = settle(marks, &built.0, &built.1, &short).unwrap_err();
        assert_eq!(old.reason, "OlderLog");
    }
    // Only the rotation landed (a store may take less than it got): the revoke is signed again.
    assert_eq!(post(&router, &scid, &events[..1]).await.0, 200);
    let Settled::Send { events } = settled(&router, &scid, &built).await else {
        panic!("the revoke is left");
    };
    assert_eq!(events, built.1.events[1..]);
    assert_eq!(post(&router, &scid, &events).await.0, 200);
    // Sent once more after a lost answer: refused, and done all the same.
    assert_eq!(post(&router, &scid, &built.1.events).await.0, 409);
    assert_eq!(settled(&router, &scid, &built).await, Settled::Done);
    let chain = fold(&phone.events().await);
    assert_eq!(chain.state().keys[&host_id].revoked_since, Some(since));

    // The next visit: the old master key is refused, the new one finishes the record.
    let (events, now) = (phone.events().await, SystemClock.now());
    let record = &mut phone.browser.record;
    let old = record.write(&phone.master, &events, None, &[], now, &mut OsRng);
    assert_eq!(old.err().unwrap().reason, "NotMaster");
    phone.master = built.0;
    assert!(phone.list().await.unwrap().unwrap().stale);
    phone.save(&[]).await;
    let listed = phone.list().await.unwrap().unwrap();
    assert!(!listed.stale && listed.recoverable);
}

/// Another app with the same words rotates meanwhile, before and at the same place in the log.
#[tokio::test]
async fn another_rotation_meanwhile_is_built_on() {
    let (router, _dir) = store();
    let vault = MemoryVault::new();
    let scid = app_creates(&router, 131, &vault, 132).await;
    let did = did_of(&scid);
    let desktop = app(&router, 131, Some(&scid));
    let before = log(&router, &scid).await;
    let mine = build(&router, &scid, 132, &choice(&["d1"], &[]))
        .await
        .unwrap();
    let words = words::from_entropy(&[132; 16]);
    client_rotate(&desktop, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    // The same event as the page's: the words and the choice are the same.
    assert_eq!(settled(&router, &scid, &mine).await, Settled::Done);

    // A store that serves the log from before: the key index tells.
    let page = WordsRotation::new(&[132; 16]).unwrap();
    let next = owner(&router, &page.next_key(&before).unwrap()).await;
    let now = SystemClock.now();
    let keep = choice(&["d1"], &[]);
    let behind = page.build(&marks(&scid), &before, next.as_deref(), &keep, None, now);
    assert_eq!(behind.unwrap_err().reason, "LogBehind");

    // At the same place with another choice: the store calls the second one a fork.
    let other = build(&router, &scid, 132, &keep).await.unwrap();
    let mine = build(&router, &scid, 132, &choice(&[], &["d1"]))
        .await
        .unwrap();
    assert_eq!(post(&router, &scid, &other.1.events).await.0, 200);
    let (status, answer) = post(&router, &scid, &mine.1.events).await;
    assert_eq!((status, &answer["error"]), (409, &json!("forked")));
    let again = Settled::Again {
        current: true,
        left: ids(&["d1"]),
    };
    assert_eq!(settled(&router, &scid, &mine).await, again);
    // The log is past the key of the refused one already: one rotation is enough.
    let refused = mine.1;
    let mine = build_after(&router, &scid, 132, &choice(&[], &["d1"]), Some(&refused))
        .await
        .unwrap();
    assert_eq!((mine.0.index, mine.1.events.len()), (3, 2));
    assert_eq!(post(&router, &scid, &mine.1.events).await.0, 200);
    assert_eq!(settled(&router, &scid, &mine).await, Settled::Done);
    // The earlier one can never land now.
    let gone = Settled::Again {
        current: false,
        left: vec![],
    };
    assert_eq!(settled(&router, &scid, &other).await, gone);
}

/// The client library goes on after the page's rotation: the desktop app that proved it keeps the
/// master key takes the new one from its inbox, and rotates with the words itself.
#[tokio::test]
async fn an_app_that_kept_the_master_key_gets_the_new_one() {
    let (router, _dir) = store();
    let vault = MemoryVault::new();
    let scid = app_creates(&router, 141, &vault, 142).await;
    let did = did_of(&scid);
    let desktop = app(&router, 141, Some(&scid));
    let built = build(&router, &scid, 142, &choice(&["d1"], &[]))
        .await
        .unwrap();
    assert_eq!(post(&router, &scid, &built.1.events).await.0, 200);
    let mut page = new_phone(&router, &scid, built.0, 143, 142).await;
    // A host that only says that it keeps a master key gets none.
    let (host_id, host) = page.join_host(144).await;
    page.save(&[]).await;
    let boast = DeviceEntry {
        holds_master: HoldsMaster::Yes,
        master_index: Some(0),
        ..entry("Host", DeviceKind::Server)
    };
    let boast = Change::Device {
        key_id: host_id,
        entry: boast,
    };
    client_record::write(&host, &MemoryVault::new(), &did, &[boast], &OsRandom)
        .await
        .unwrap();

    let send = |page: &Phone, events: &[Value], record: &PrivateRecord| {
        let now = SystemClock.now();
        send_master(&page.master, events, record, &store_did(), now, &mut OsRng).unwrap()
    };
    let listed = page.list().await.unwrap().unwrap();
    let sent = send(&page, &page.events().await, &listed.record);
    assert_eq!(sent.len(), 1);
    assert_eq!(sent[0].key_id, "d1");
    let header = Some(sent[0].header.clone());
    let (status, answer) = http(&router, "PUT", &sent[0].path, &sent[0].body, header).await;
    assert_eq!(status, 201, "{answer}");

    let taken = refresh_master(&desktop, &vault, &did, &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert!(matches!(taken, Refreshed::Taken(_)), "{taken:?}");
    assert_eq!(vault.master_index(&scid).unwrap(), Some(1));
    let listed = page.list().await.unwrap().unwrap();
    let chain = fold(&page.events().await);
    let desk = &listed.record.devices["d1"];
    assert_eq!(held_master(&chain, "d1", desk), Some(1));
    assert!(send(&page, &page.events().await, &listed.record).is_empty());

    let words = words::from_entropy(&[142; 16]);
    let rotated = client_rotate(&desktop, &vault, &did, &words, &[], &SystemClock, &OsRandom)
        .await
        .unwrap();
    assert_eq!(rotated.index, 2);
    rotated.record.unwrap();
}

/// The lost phone put its own recovery key into the record, so the words do not open it. The
/// page never writes over it by itself; the person can start the record over.
#[tokio::test]
async fn a_record_the_thief_closed_can_be_started_over() {
    let (router, _dir) = store();
    let thief = Phone::created(&router, 151).await;
    let scid = thief.browser.scid.clone();
    let events = thief.events().await;
    let stored = thief.stored().await.unwrap();
    let chain = fold(&events);
    let old = SigningKey::from_bytes(&thief.master.secret);
    let mine = encode_x25519_multikey(&[9; 32]);
    let seen = Seen::of(&stored.record, &stored.receipt);
    let recovery = attest_recovery_key(&chain, mine, &seen, &old).unwrap();
    let record = PrivateRecord::default();
    let sealed = seal_record(&chain, 2, &record, Some(recovery), &old, &mut OsRng).unwrap();
    let body = serde_json::to_string(&sealed).unwrap();
    let path = thief.browser.record.path();
    let header = holder::sign_store_request(
        &thief.master,
        &events,
        &store_did(),
        "PUT",
        &path,
        body.as_bytes(),
        SystemClock.now(),
        &mut OsRng,
    )
    .unwrap();
    let (status, answer) = http(&router, "PUT", &path, &body, Some(header)).await;
    assert_eq!(status, 200, "{answer}");

    let built = build(&router, &scid, 151, &choice(&[], &["d1"]))
        .await
        .unwrap();
    assert_eq!(post(&router, &scid, &built.1.events).await.0, 200);
    let mut page = new_phone(&router, &scid, built.0, 152, 151).await;
    assert_eq!(page.list().await.unwrap_err().reason, "open");
    assert_eq!(page.build(&[]).await.err().unwrap().reason, "open");
    let (events, stored) = (page.events().await, page.stored().await);
    let now = SystemClock.now();
    let own = [browser_change("d2", "New phone")];
    let write = page
        .browser
        .record
        .start_over(
            &page.master,
            &events,
            stored.as_ref(),
            &own,
            now,
            &mut OsRng,
        )
        .unwrap();
    assert!(write.started_over);
    assert_eq!(page.put(&write).await.unwrap(), 3);
    let listed = page.list().await.unwrap().unwrap();
    assert!(listed.recoverable && !listed.stale);
    assert_eq!(listed.record.devices["d2"].name, "New phone");
    // One that opens is not started over, and a page without the words cannot do it at all.
    let (events, stored) = (page.events().await, page.stored().await);
    let start_over = |record: &mut SiteRecord| {
        record.start_over(&page.master, &events, stored.as_ref(), &[], now, &mut OsRng)
    };
    assert!(!start_over(&mut page.browser.record).unwrap().started_over);
    let enc = EncKey::from_secret([152; 32]);
    let mut by_key = SiteRecord::with_key(marks(&scid), &store_did(), enc, "x", None);
    let refused = start_over(&mut by_key).err().unwrap();
    assert_eq!(refused.reason, "RecoveryNeedsWords");
}

/// The file of a rotated log from the store's own answer, read back; and each way to break it.
#[tokio::test]
async fn a_saved_key_log_checks_and_a_changed_one_does_not() {
    let (router, _dir) = store();
    let mut phone = Phone::created(&router, 161).await;
    let scid = phone.browser.scid.clone();
    let (host_id, _) = phone.join_host(162).await;
    let computer = Browser::new(&router, &scid, 163, "Firefox", None);
    let computer_id = phone.link(&computer).await;
    let used = phone.browser.record.marks().head.clone();
    let get = |scid: String| {
        let router = router.clone();
        async move {
            let path = format!("/v1/logs/{scid}?from=0");
            http(&router, "GET", &path, "", None).await.1
        }
    };
    let page = |value: &Value| serde_json::from_value::<Page>(value.clone()).unwrap();
    let old_page = get(scid.clone()).await;
    let picked = choice(&["d1", &computer_id], &[&host_id]);
    let built = build(&router, &scid, 161, &picked).await.unwrap();
    assert_eq!(post(&router, &scid, &built.1.events).await.0, 200);

    // Two pages, the first of them read before the rotation.
    let mut rest = get(scid.clone()).await;
    for member in ["events", "appendedAt"] {
        let whole = rest[member].as_array().unwrap()[4..].to_vec();
        rest[member] = json!(whole);
    }
    let pages = vec![page(&old_page), page(&rest)];
    let text = key_log_file::write(&scid, pages, used.as_ref()).unwrap();
    let trusted = [store_did().strip_prefix("did:key:").unwrap().to_string()];
    let checked = key_log_file::verify(&text, Some(&scid), &trusted).unwrap();
    assert_eq!((checked.lines, checked.head.seq), (6, 5));
    assert_eq!((checked.did, checked.store), (did_of(&scid), store_did()));
    assert!(checked.store_trusted);
    assert_eq!(checked.master.unwrap().key_id, "m1");
    let keys: Vec<_> = checked.keys.iter().map(|k| (&*k.key_id, k.kind)).collect();
    assert_eq!(keys, [("d1", "sign-in"), (&*computer_id, "sign-in")]);
    assert!(
        !key_log_file::verify(&text, None, &[])
            .unwrap()
            .store_trusted
    );
    // The key log is what the store tells everyone: no secret is in it.
    for secret in [&phone.master.secret[..], &built.0.secret[..], &[161; 16]] {
        assert!(!text.contains(&bs58::encode(secret).into_string()));
    }

    let file: Value = serde_json::from_str(&text).unwrap();
    let foreign = Phone::created(&router, 164).await;
    let theirs = get(foreign.browser.scid.clone()).await;
    let broken = |change: &dyn Fn(&mut Value)| {
        let mut file = file.clone();
        change(&mut file);
        let refused = key_log_file::verify(&file.to_string(), Some(&scid), &trusted);
        refused.unwrap_err().name()
    };
    let events = |file: &mut Value, change: &dyn Fn(&mut Vec<Value>)| {
        change(file["events"].as_array_mut().unwrap());
    };
    assert_eq!(broken(&|f| f["events"][5]["revoke"] = json!(["d1"])), "Log");
    assert_eq!(
        broken(&|f| f["events"][3]["add"][0]["id"] = json!("d9")),
        "Log"
    );
    assert_eq!(
        broken(&|f| f["events"][5]["format"] = json!("coasys/2")),
        "Log"
    );
    assert_eq!(broken(&|f| events(f, &|e| e.swap(1, 2))), "Log");
    assert_eq!(broken(&|f| events(f, &|e| drop(e.remove(2)))), "Log");
    assert_eq!(broken(&|f| events(f, &|e| drop(e.remove(0)))), "Log");
    let their_event = theirs["events"][1].clone();
    assert_eq!(
        broken(&|f| events(f, &|e| e[1] = their_event.clone())),
        "Log"
    );
    assert_eq!(broken(&|f| events(f, &|e| drop(e.pop()))), "Truncated");
    // Cut together with its head: the old head is of the shorter log, so this one still checks.
    // It says less, and nothing in it can say that there is more.
    let cut = key_log_file::write(&scid, vec![page(&old_page)], None).unwrap();
    assert_eq!(key_log_file::verify(&cut, None, &trusted).unwrap().lines, 4);
    assert_eq!(broken(&|f| f["head"] = old_page["head"].clone()), "Head");
    assert_eq!(broken(&|f| f["head"] = theirs["head"].clone()), "Head");
    assert_eq!(broken(&|f| f["head"]["time"] = json!(1)), "HeadSignature");
    assert_eq!(broken(&|f| f["keyLogFile"] = json!(2)), "Version");
    assert_eq!(broken(&|f| f["keyLogFile"] = Value::Null), "NotAKeyLogFile");
    assert_eq!(broken(&|f| f["words"] = json!("x")), "Malformed");
    assert_eq!(broken(&|f| f["appendedAt"] = json!([1])), "Malformed");
    let twice = text.replacen("\"seq\":1", "\"seq\":1,\"seq\":1", 1);
    for text in ["", "no", &text[..text.len() / 2], &twice] {
        let refused = key_log_file::verify(text, None, &trusted).unwrap_err();
        assert_eq!(refused.name(), "Malformed");
    }
    // The page asks for its own identity, and for a log no older than the one it used.
    let write = |scid: &str, value: &Value, used: Option<&ad4m_identity_core::Head>| {
        key_log_file::write(scid, vec![page(value)], used)
            .unwrap_err()
            .name()
    };
    assert_eq!(write(&scid, &theirs, None), "OtherIdentity");
    let head = fold(&phone.events().await).head();
    assert_eq!(write(&scid, &old_page, Some(&head)), "OlderLog");
    let mut fork = used.unwrap();
    fork.hash = head.hash;
    assert_eq!(write(&scid, &old_page, Some(&fork)), "ForkedLog");
    assert_eq!(write(&scid, &rest, None), "Log");
}
