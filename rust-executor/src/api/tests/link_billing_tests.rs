//! A link write by a managed user is billed once: the credits it takes from the balance are
//! the credits its `compute_log` rows name, whatever RPC wrote it. Free hosting is off for
//! these tests, as on a hosted node.

use serde_json::{json, Value};

use super::multi_user::{Executor, RegisteredPerspective, User};
use crate::billing::get_link_write_rate;
use crate::db_backend::db_backend;

/// The free-hosting flag is global: one billing test at a time holds it off.
static PAID_HOSTING: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// Free hosting off while it lives; the flag comes back on drop.
struct PaidHosting {
    was_free: bool,
    _held: tokio::sync::MutexGuard<'static, ()>,
}

impl PaidHosting {
    async fn on() -> Self {
        let held = PAID_HOSTING.lock().await;
        let db = db_backend();
        let was_free = db.get_free_hosting_enabled().unwrap();
        db.set_free_hosting_enabled(false).unwrap();
        PaidHosting {
            was_free,
            _held: held,
        }
    }
}

impl Drop for PaidHosting {
    fn drop(&mut self) {
        let _ = db_backend().set_free_hosting_enabled(self.was_free);
    }
}

const FUNDS: f64 = 100.0;

/// A user with `FUNDS` credits and a perspective of their own.
fn funded_user(executor: &Executor) -> (User, RegisteredPerspective) {
    let user = executor.user("payer");
    db_backend().set_agent_credits(&user.did, FUNDS).unwrap();
    let perspective = RegisteredPerspective::private(Some(vec![user.did.clone()]));
    (user, perspective)
}

fn spent(user: &User) -> f64 {
    FUNDS - db_backend().get_agent_credits(&user.did).unwrap()
}

/// The `compute_log` rows of the user: (operation, cost).
fn logged(user: &User) -> Vec<(String, f64)> {
    db_backend()
        .get_compute_log(&user.did, None, 1000)
        .unwrap()
        .into_iter()
        .map(|row| (row.operation, row.cost))
        .collect()
}

/// The balance fell by `links` link rates and the log names exactly that, in `rows` rows.
fn assert_billed(user: &User, links: usize, rows: usize, what: &str) {
    let expected = links as f64 * get_link_write_rate();
    let log = logged(user);
    let logged_cost: f64 = log.iter().map(|(_, cost)| cost).sum();
    assert_eq!(log.len(), rows, "{what}: compute_log rows, got {log:?}");
    assert!(
        log.iter().all(|(op, _)| op == "link_write"),
        "{what}: {log:?}"
    );
    assert!(
        (logged_cost - expected).abs() < 1e-9,
        "{what}: the log names {logged_cost}, expected {expected}"
    );
    assert!(
        (spent(user) - expected).abs() < 1e-9,
        "{what}: the balance fell by {}, the log names {logged_cost}, expected {expected}",
        spent(user)
    );
}

fn link(n: usize) -> Value {
    json!({ "source": format!("bill://s{n}"), "predicate": "bill://p", "target": format!("bill://t{n}") })
}

#[tokio::test(flavor = "multi_thread")]
async fn add_link_takes_one_link_rate_and_logs_it() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);

    executor
        .call(
            "perspective.addLink",
            json!({ "uuid": p.uuid, "link": link(0) }),
            &user.session,
        )
        .await
        .unwrap();

    assert_billed(&user, 1, 1, "addLink");
}

#[tokio::test(flavor = "multi_thread")]
async fn add_links_takes_one_rate_per_link_and_logs_it() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);

    executor
        .call(
            "perspective.addLinks",
            json!({ "uuid": p.uuid, "links": [link(0), link(1), link(2)] }),
            &user.session,
        )
        .await
        .unwrap();

    assert_billed(&user, 3, 1, "addLinks");
}

#[tokio::test(flavor = "multi_thread")]
async fn link_mutations_bill_the_additions_once_and_the_removals_nothing() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);

    let added = executor
        .call(
            "perspective.linkMutations",
            json!({ "uuid": p.uuid, "mutations": { "additions": [link(0), link(1)], "removals": [] } }),
            &user.session,
        )
        .await
        .unwrap();
    assert_billed(&user, 2, 1, "linkMutations additions");

    let removal = added["additions"][0].clone();
    executor
        .call(
            "perspective.linkMutations",
            json!({ "uuid": p.uuid, "mutations": { "additions": [], "removals": [removal] } }),
            &user.session,
        )
        .await
        .unwrap();
    assert_billed(&user, 2, 1, "linkMutations removal adds no charge");
}

#[tokio::test(flavor = "multi_thread")]
async fn add_link_expression_takes_one_link_rate_and_logs_it() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);
    // A signed expression to write: the admin signs one on another perspective, free.
    let source = RegisteredPerspective::private(None);
    let signed = executor
        .call(
            "perspective.addLink",
            json!({ "uuid": source.uuid, "link": link(0), "status": "local" }),
            &executor.admin(),
        )
        .await
        .unwrap();

    executor
        .call(
            "perspective.addLinkExpression",
            json!({ "uuid": p.uuid, "link": signed, "status": "local" }),
            &user.session,
        )
        .await
        .unwrap();

    assert_billed(&user, 1, 1, "addLinkExpression");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_batch_of_added_links_is_billed_once_and_logged() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);

    let batch = executor
        .call(
            "perspective.createBatch",
            json!({ "uuid": p.uuid }),
            &user.session,
        )
        .await
        .unwrap();
    for n in 0..2 {
        executor
            .call(
                "perspective.addLink",
                json!({ "uuid": p.uuid, "link": link(n), "batchId": batch }),
                &user.session,
            )
            .await
            .unwrap();
    }
    executor
        .call(
            "perspective.commitBatch",
            json!({ "uuid": p.uuid, "batchId": batch }),
            &user.session,
        )
        .await
        .unwrap();

    assert_billed(&user, 2, 2, "addLink in a batch, then commit");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_mutate_is_billed_by_what_the_log_names() {
    let executor = Executor::start().await;
    let _paid = PaidHosting::on().await;
    let (user, p) = funded_user(&executor);
    executor
        .call(
            "perspective.registerShapes",
            json!({ "uuid": p.uuid, "shapes": [serde_json::from_str::<Value>(NOTE_SHACL).unwrap()] }),
            &user.session,
        )
        .await
        .unwrap();
    let before = spent(&user);
    let logged_before: f64 = logged(&user).iter().map(|(_, c)| c).sum();

    executor
        .call(
            "perspective.mutate",
            json!({ "uuid": p.uuid, "ops": [
                { "op": "create", "class": "Note", "values": { "title": "a" } }
            ] }),
            &user.session,
        )
        .await
        .unwrap();

    let charged = spent(&user) - before;
    let named: f64 = logged(&user).iter().map(|(_, c)| c).sum::<f64>() - logged_before;
    // The constructor's type link and the title setter's link.
    let expected = 2.0 * get_link_write_rate();
    assert!(
        (charged - expected).abs() < 1e-9,
        "a mutate that writes two links is billed {expected}, the balance fell by {charged}"
    );
    assert!(
        (charged - named).abs() < 1e-9,
        "the balance fell by {charged}, the log names {named}"
    );
}

const NOTE_SHACL: &str = r#"{
  "target_class": "ns://Note",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Note"}
  ],
  "properties": [
    {"path":"ns://note_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://note_title","target":"value"}]}
  ]
}"#;
