//! A perspective after an executor restart: its store is on disk, and
//! `initialize_from_db` opens it.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::{ensure_db_init, TASK_SDNA};
use crate::perspectives::{get_app_data_path, set_app_data_path, APP_DATA_PATH};
use serde_json::json;

/// A data path of its own, restored when dropped, and a perspective stored in it.
struct Persisted {
    _dir: tempfile::TempDir,
    previous_path: Option<String>,
    handle: PerspectiveHandle,
}

impl Persisted {
    fn new() -> Self {
        crate::test_utils::setup_wallet();
        ensure_db_init();
        crate::agent::AgentService::init_global_test_instance();
        let dir = tempfile::tempdir().unwrap();
        let previous_path = get_app_data_path();
        set_app_data_path(dir.path().to_str().unwrap().to_string());
        let handle = PerspectiveHandle::new_from_name("restarted".to_string());
        crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(&handle)).unwrap();
        Persisted {
            _dir: dir,
            previous_path,
            handle,
        }
    }

    /// The perspective as its first life has it, with the Task class and a
    /// Task at each of `tasks`.
    async fn with_tasks(&self, tasks: &[&str]) -> PerspectiveInstance {
        let mut p = PerspectiveInstance::new(self.handle.clone(), None);
        p.register_shape_json(TASK_SDNA, &AgentContext::main_agent())
            .await
            .expect("register Task");
        for base in tasks {
            create_task(&mut p, base).await;
        }
        p
    }

    /// Start the executor's perspectives again and ask for this one (a private one opens on
    /// the ask).
    async fn restart(&self) -> PerspectiveInstance {
        for task in crate::perspectives::initialize_from_db() {
            task.await.unwrap();
        }
        crate::perspectives::get_perspective(&self.handle.uuid).expect("the perspective opens")
    }
}

impl Drop for Persisted {
    fn drop(&mut self) {
        *APP_DATA_PATH.write().unwrap() = self.previous_path.take();
    }
}

async fn create_task(p: &mut PerspectiveInstance, base: &str) {
    let class = SubjectClassOption {
        class_name: Some("Task".to_string()),
        query: None,
    };
    let props = json!({"title": "t"});
    let ctx = AgentContext::main_agent();
    p.create_subject_raw(class, base.into(), Some(props), None, &ctx)
        .await
        .expect("create Task");
}

/// A shared link signed by a new key.
fn signed(source: &str, predicate: &str, target: &str) -> LinkExpression {
    let link = Link {
        source: source.to_string(),
        predicate: Some(predicate.to_string()),
        target: target.to_string(),
    };
    let mut expression = LinkExpression::from(TestSigner::generate().sign(link.normalize()));
    expression.status = Some(LinkStatus::Shared);
    expression
}

/// Which of `bases` the classifier reports as a Task.
fn tasks_among<'a>(p: &PerspectiveInstance, bases: &[&'a str]) -> Vec<&'a str> {
    let uris: Vec<String> = bases.iter().map(|b| b.to_string()).collect();
    let classes = p.subject_classes_of(&uris).unwrap();
    bases
        .iter()
        .filter(|b| {
            classes
                .get(**b)
                .is_some_and(|c| c.contains(&"Task".to_string()))
        })
        .copied()
        .collect()
}

/// The `?v` bindings of `query` over every link of `p`, admitted or not.
fn values_of(p: &PerspectiveInstance, query: &str) -> Vec<serde_json::Value> {
    let rows = p
        .sparql_store
        .with_unadmitted()
        .query(&EvalStop::none(), query)
        .unwrap();
    serde_json::from_str::<Vec<serde_json::Value>>(&rows)
        .unwrap()
        .into_iter()
        .map(|row| row["v"].clone())
        .collect()
}

/// Writes after a restart change the classification, though no shape changes: a
/// new instance is a Task and a removed one is not.
#[tokio::test(flavor = "multi_thread")]
async fn writes_after_a_restart_change_membership() {
    let persisted = Persisted::new();
    let bases = ["ad4m://t1", "ad4m://t2", "ad4m://t3"];
    let first = persisted.with_tasks(&bases[..2]).await;
    assert_eq!(tasks_among(&first, &bases), bases[..2]);
    drop(first);

    let mut p = persisted.restart().await;
    create_task(&mut p, bases[2]).await;
    let flag = p
        .get_links_local(&LinkQuery {
            source: Some(bases[0].into()),
            predicate: Some("ns://type".into()),
            ..Default::default()
        })
        .unwrap()
        .remove(0)
        .0;
    p.remove_link(flag, None).await.unwrap();

    assert_eq!(tasks_among(&p, &bases), bases[1..]);
    let classes = p.subject_classes_of(&[bases[1].to_string()]).unwrap();
    assert_eq!(
        classes.get(bases[1]),
        Some(&vec!["Task".to_string()]),
        "an instance written before the restart"
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// A `proofValid` triple a link states about another link's reifier admits
/// nothing: the classifier leaves that link out, before and after a restart. The
/// startup sweep removes the triple.
#[tokio::test(flavor = "multi_thread")]
async fn a_forged_verdict_admits_nothing_and_the_startup_sweep_removes_it() {
    let persisted = Persisted::new();
    let bases = ["ad4m://genuine", "ad4m://forged"];
    let first = persisted.with_tasks(&bases[..1]).await;

    // A Task whose flag link carries another link's signature, and a link in
    // the metadata vocabulary, as an older executor stored them, calling it valid.
    let mut flag = signed(bases[1], "ns://type", "ns://task");
    flag.proof = signed("ad4m://other", "ns://type", "ns://task").proof;
    first.sparql_store.add_link(&flag).unwrap();
    let title = signed(bases[1], "ns://title", "literal:string:t");
    first.sparql_store.add_link(&title).unwrap();
    // The flag link is not admitted, so only a read that includes those finds it.
    let reifier = values_of(
        &first,
        "SELECT ?v WHERE { ?v <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
         <<( <ad4m://forged> <ns://type> <ns://task> )>> }",
    )
    .pop()
    .and_then(|v| v.as_str().map(str::to_string))
    .expect("the flag link has a reifier");
    let forged = signed(
        &reifier,
        "ad4m://ontology/proofValid",
        "literal:string:true",
    );
    first.sparql_store.add_link_unguarded(&forged).unwrap();
    let verdicts = format!("SELECT ?v WHERE {{ <{reifier}> <ad4m://ontology/proofValid> ?v }}");
    assert_eq!(
        values_of(&first, &verdicts).len(),
        2,
        "its own and the forged one"
    );
    assert_eq!(tasks_among(&first, &bases), bases[..1]);
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(
        values_of(&p, &verdicts).len(),
        1,
        "the sweep removed the forged one"
    );
    assert_eq!(tasks_among(&p, &bases), bases[..1]);
    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test(flavor = "multi_thread")]
async fn short_and_full_shape_terms_give_identical_reads() {
    use crate::perspectives::shacl_parser::SHACLShape;
    let short=json!({"target_class":"ns://Doc","properties":[
        {"path":"rdf:type","name":"kind","has_value":"ns://Doc","min_count":1,"max_count":1},
        {"path":"ns://title","name":"title","datatype":"xsd:string","max_count":1},
        {"path":"ns://copy","name":"copy","datatype":"xsd:string","max_count":1,"getter":"SELECT ?target WHERE { <Base> <ns://title> ?target . }"}
    ]}).to_string();
    let rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    let full = short
        .replace("rdf:type", rdf)
        .replace("xsd:string", "http://www.w3.org/2001/XMLSchema#string");
    assert_eq!(
        serde_json::from_str::<SHACLShape>(&short).unwrap(),
        serde_json::from_str::<SHACLShape>(&full).unwrap()
    );
    let mut results = vec![];
    for shape in [short, full] {
        let persisted = Persisted::new();
        // Prefix expansion needs no disk store; avoid native teardown at process exit.
        *APP_DATA_PATH.write().unwrap() = None;
        let mut p = PerspectiveInstance::new(persisted.handle.clone(), None);
        p.register_shape_json(&shape, &AgentContext::main_agent())
            .await
            .unwrap();
        for (pred, target) in [(rdf, "ns://Doc"), ("ns://title", "literal:string:hello")] {
            p.sparql_store
                .add_link(&signed("ns://doc1", pred, target))
                .unwrap();
        }
        let read: serde_json::Value =
            serde_json::from_str(&p.model_query("ns://Doc", "{}").await.unwrap()).unwrap();
        let row = &read["instances"][0];
        assert_eq!(row["title"], "hello", "{read}");
        assert_eq!(row["copy"], "hello", "{read}");
        let mut class = crate::mcp::shacl::load_class(&p, "ns://Doc").await.unwrap();
        class.properties.sort_by_key(|p| p.name.clone());
        class.all_predicates.sort();
        results.push((row["title"].clone(), row["copy"].clone(), class));
        crate::perspectives::remove_perspective(&p.uuid).await;
    }
    assert_eq!(results[0], results[1]);
}

#[tokio::test(flavor = "multi_thread")]
async fn hardwired_string_datatypes_are_stored_as_full_iris() {
    let persisted = Persisted::new();
    let mut p = PerspectiveInstance::new(persisted.handle.clone(), None);
    for shape in [
        include_str!("hardwired_sdna/auto_processor.json"),
        include_str!("hardwired_sdna/flow_transition_proposal.json"),
        include_str!("hardwired_sdna/interpretation_run.json"),
    ] {
        p.register_shape_json(shape, &AgentContext::main_agent())
            .await
            .unwrap();
    }
    let links = p.sparql_store.get_all_links(&EvalStop::none()).unwrap();
    assert_eq!(
        links
            .iter()
            .filter(
                |l| l.data.predicate.as_deref() == Some("http://www.w3.org/ns/shacl#datatype")
                    && l.data.target == "http://www.w3.org/2001/XMLSchema#string"
            )
            .count(),
        7
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// The perspective `persisted` holds, stored as shared (a URL and no link language): the
/// start-up opens it.
fn make_shared(persisted: &Persisted) {
    let mut shared = persisted.handle.clone();
    shared.shared_url = Some(format!("neighbourhood://{}", persisted.handle.uuid));
    crate::db_backend::db_backend()
        .update_perspective(&shared)
        .unwrap();
}

async fn start_up() {
    for task in crate::perspectives::initialize_from_db() {
        task.await.unwrap();
    }
}

/// A private perspective is not opened by the start-up (an open store costs memory); the first
/// ask opens it with its links, and it stays listed while closed.
#[tokio::test(flavor = "multi_thread")]
async fn a_private_perspective_stays_closed_at_start_and_opens_on_first_ask() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    drop(persisted.with_tasks(&["ad4m://t1"]).await);

    start_up().await;

    assert!(crate::perspectives::find_open_perspective(&uuid).is_none());
    assert!(!crate::perspectives::all_perspectives()
        .iter()
        .any(|p| p.uuid == uuid));
    assert!(
        crate::perspectives::all_handles()
            .iter()
            .any(|h| h.uuid == uuid),
        "a closed perspective is still listed"
    );
    assert!(!crate::perspectives::failed_to_open(&uuid));

    let p = crate::perspectives::get_perspective(&uuid).expect("the first ask opens it");
    assert_eq!(tasks_among(&p, &["ad4m://t1"]), ["ad4m://t1"]);
    assert!(crate::perspectives::find_open_perspective(&uuid).is_some());
    crate::perspectives::remove_perspective(&uuid).await;
}

/// A change of a closed perspective's row (owners, name) is stored without opening a store.
#[tokio::test(flavor = "multi_thread")]
async fn updating_a_closed_perspective_changes_its_row_and_leaves_it_closed() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    drop(persisted.with_tasks(&[]).await);

    let handle = crate::perspectives::update_perspective_with(&uuid, |h| {
        h.name = Some("renamed".to_string());
    })
    .await
    .expect("a stored perspective is updated");

    assert_eq!(handle.name.as_deref(), Some("renamed"));
    assert!(crate::perspectives::find_open_perspective(&uuid).is_none());
    assert_eq!(
        crate::perspectives::find_handle(&uuid).and_then(|h| h.name),
        Some("renamed".to_string())
    );
    assert!(
        crate::perspectives::update_perspective_with("no-such", |_| {})
            .await
            .is_err()
    );
    let p = crate::perspectives::get_perspective(&uuid).expect("it opens on the first ask");
    assert_eq!(p.persisted.snapshot().name.as_deref(), Some("renamed"));
    crate::perspectives::remove_perspective(&uuid).await;
}

/// Two asks at once for a closed perspective make one instance: two stores on one folder
/// could not both open it.
#[tokio::test(flavor = "multi_thread")]
async fn concurrent_first_asks_open_one_instance() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    drop(persisted.with_tasks(&[]).await);

    let asks: Vec<_> = (0..4)
        .map(|_| {
            let uuid = uuid.clone();
            tokio::task::spawn_blocking(move || crate::perspectives::get_perspective(&uuid))
        })
        .collect();
    let mut opened = Vec::new();
    for ask in asks {
        opened.push(ask.await.unwrap().expect("opens"));
    }
    assert!(opened
        .iter()
        .all(|p| std::sync::Arc::ptr_eq(&p.sparql_store, &opened[0].sparql_store)));
    crate::perspectives::remove_perspective(&uuid).await;
}

/// A shared perspective opens at start: it must run its sync tasks.
#[tokio::test(flavor = "multi_thread")]
async fn a_shared_perspective_opens_at_start() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    drop(persisted.with_tasks(&[]).await);
    make_shared(&persisted);

    start_up().await;

    assert!(crate::perspectives::find_open_perspective(&uuid).is_some());
    crate::perspectives::remove_perspective(&uuid).await;
}

/// A perspective whose sweep fails stays reported as failed, at start (shared) and on a lazy
/// open (private), and opens once the sweep works.
#[tokio::test(flavor = "multi_thread")]
async fn a_perspective_whose_sweep_fails_is_reported_failed_until_it_opens() {
    let shared = Persisted::new();
    drop(shared.with_tasks(&[]).await);
    make_shared(&shared);
    let private = Persisted::new();
    drop(private.with_tasks(&[]).await);
    let (shared_uuid, private_uuid) = (shared.handle.uuid.clone(), private.handle.uuid.clone());
    crate::perspectives::FAIL_METADATA_SWEEP
        .lock()
        .unwrap()
        .extend([shared_uuid.clone(), private_uuid.clone()]);

    start_up().await;
    assert!(crate::perspectives::failed_to_open(&shared_uuid));
    assert!(crate::perspectives::find_open_perspective(&shared_uuid).is_none());
    assert!(
        crate::perspectives::get_perspective(&private_uuid).is_none(),
        "opened unswept"
    );
    assert!(crate::perspectives::failed_to_open(&private_uuid));

    crate::perspectives::FAIL_METADATA_SWEEP
        .lock()
        .unwrap()
        .retain(|u| u != &shared_uuid && u != &private_uuid);
    assert!(crate::perspectives::get_perspective(&private_uuid).is_some());
    assert!(!crate::perspectives::failed_to_open(&private_uuid));
    start_up().await;
    assert!(crate::perspectives::find_open_perspective(&shared_uuid).is_some());
    assert!(!crate::perspectives::failed_to_open(&shared_uuid));
    crate::perspectives::remove_perspective(&shared_uuid).await;
    crate::perspectives::remove_perspective(&private_uuid).await;
}

/// A `Local` link signed by `signer`.
fn local_link(signer: &TestSigner, source: &str) -> LinkExpression {
    let link = Link {
        source: source.to_string(),
        predicate: Some("ns://p".to_string()),
        target: "ns://t".to_string(),
    };
    let mut expression = LinkExpression::from(signer.sign(link.normalize()));
    expression.status = Some(LinkStatus::Local);
    expression
}

/// Removing a closed perspective deletes its row and its files, as for an open one: the
/// shared store and the private stores.
#[tokio::test(flavor = "multi_thread")]
async fn removing_a_closed_perspective_deletes_its_row_and_files() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    let agent = TestSigner::generate();
    {
        let first = persisted.with_tasks(&["ad4m://t1"]).await;
        first
            .sparql_store
            .view_for(&agent.did)
            .add_link(&local_link(&agent, "ns://mine"))
            .unwrap();
    }
    start_up().await;
    assert!(crate::perspectives::find_open_perspective(&uuid).is_none());
    let dir = crate::perspectives::perspective_dir(&uuid).unwrap();
    assert!(dir.exists());
    assert!(crate::perspectives::has_private_store(&uuid, &agent.did));

    // No instance to hand back: a closed perspective was never opened.
    assert!(crate::perspectives::remove_perspective(&uuid)
        .await
        .is_none());

    assert!(crate::perspectives::find_open_perspective(&uuid).is_none());
    assert!(!dir.exists());
    assert!(!crate::perspectives::all_handles()
        .iter()
        .any(|h| h.uuid == uuid));
    assert!(crate::perspectives::get_perspective(&uuid).is_none());
}

/// A re-key moves a retired DID's private store in a closed perspective: the perspective opens
/// for the move, and the `Local` link is the new DID's. A closed perspective with no private
/// store of the retired DID stays closed.
#[tokio::test(flavor = "multi_thread")]
async fn a_rekey_moves_the_private_store_of_a_closed_perspective() {
    let (old, new) = (TestSigner::generate(), TestSigner::generate());
    let persisted = Persisted::new();
    let mut with_private = persisted.handle.clone();
    with_private.owners = Some(vec![old.did.clone()]);
    crate::db_backend::db_backend()
        .update_perspective(&with_private)
        .unwrap();
    let mut without_private = PerspectiveHandle::new_from_name("untouched".to_string());
    without_private.owners = Some(vec![old.did.clone()]);
    crate::db_backend::db_backend()
        .add_perspective(&without_private)
        .unwrap();
    {
        let first = PerspectiveInstance::new(with_private.clone(), None);
        first
            .sparql_store
            .view_for(&old.did)
            .add_link(&local_link(&old, "ns://mine"))
            .unwrap();
    }
    drop(PerspectiveInstance::new(without_private.clone(), None));
    let (moved, untouched) = (with_private.uuid, without_private.uuid);
    start_up().await;
    assert!(crate::perspectives::find_open_perspective(&moved).is_none());

    let failed = crate::identity::rekey::move_from_retired(&[old.did.clone()], &new.did).await;

    assert!(failed.is_empty(), "{failed:?}");
    assert!(
        crate::perspectives::find_open_perspective(&untouched).is_none(),
        "a perspective with nothing to move stays closed"
    );
    assert_eq!(
        crate::perspectives::find_handle(&untouched).and_then(|h| h.owners),
        Some(vec![new.did.clone()])
    );
    let p = crate::perspectives::find_open_perspective(&moved).expect("opened for the move");
    assert!(!crate::perspectives::has_private_store(&moved, &old.did));
    assert!(crate::perspectives::has_private_store(&moved, &new.did));
    let mine: Vec<String> = p
        .sparql_store
        .view_for(&new.did)
        .get_all_links(&EvalStop::none())
        .unwrap()
        .into_iter()
        .map(|l| l.data.source)
        .collect();
    assert_eq!(mine, ["ns://mine"]);
    crate::perspectives::remove_perspective(&moved).await;
    crate::perspectives::remove_perspective(&untouched).await;
}
