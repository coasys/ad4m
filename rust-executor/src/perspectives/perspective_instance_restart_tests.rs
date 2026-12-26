//! A perspective after an executor restart: its store is on disk, and
//! `initialize_from_db` opens it. Scope builds can briefly retain the first store.
//!
//! The type index is read without a model query: a test-build one would give a
//! store with no type rules its own and hide a missing install.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::{ensure_db_init, TASK_SDNA};
use crate::perspectives::sparql_store::type_index::{types_of, ALL_GRAPH};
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

/// Which of `bases` `ad4m://derived/all` holds as a Task.
fn tasks_among<'a>(p: &PerspectiveInstance, bases: &[&'a str]) -> Vec<&'a str> {
    bases
        .iter()
        .filter(|b| types_of(&p.sparql_store, ALL_GRAPH, b).contains(&"ns://Task".to_string()))
        .copied()
        .collect()
}

/// Writes after a restart change the type index, though no shape changes: a
/// new instance is in it and a removed one is not.
#[tokio::test(flavor = "multi_thread")]
async fn writes_after_a_restart_change_the_type_index() {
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
    // A read that asks the rules which classes of the index are concrete ones.
    let classes = p.subject_classes_of(&[bases[1].to_string()]).unwrap();
    assert_eq!(
        classes.get(bases[1]),
        Some(&vec!["Task".to_string()]),
        "an instance written before the restart"
    );
    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// The startup sweep removes a forged verdict, and with it the evidence the
/// type index took from it: the index is built from what the sweep leaves.
#[tokio::test(flavor = "multi_thread")]
async fn the_type_index_of_a_restarted_perspective_follows_the_startup_sweep() {
    sweep_case(false).await;
}

#[tokio::test]
async fn purge_updates_types_and_current_immediately() {
    sweep_case(true).await;
}

async fn sweep_case(direct: bool) {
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
    let rows = first
        .sparql_store
        .query(
            &EvalStop::none(),
            "SELECT ?r WHERE { ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( <ad4m://forged> <ns://type> <ns://task> )>> }",
        )
        .unwrap();
    let reifier = serde_json::from_str::<serde_json::Value>(&rows).unwrap()[0]["r"]
        .as_str()
        .expect("the flag link has a reifier")
        .to_string();
    assert_eq!(tasks_among(&first, &bases), bases[..1], "unverified");
    let forged = signed(
        &reifier,
        "ad4m://ontology/proofValid",
        "literal:string:true",
    );
    first.sparql_store.add_link_unguarded(&forged).unwrap();
    // The index of the first life takes the forged verdict.
    first.refresh_type_index();
    assert_eq!(tasks_among(&first, &bases), bases);
    if direct {
        let current = || {
            first.sparql_store.query(&EvalStop::none(),"SELECT ?v WHERE { GRAPH <ad4m://derived/current> { <ad4m://forged> <ns://title> ?v } }").unwrap()
        };
        assert_ne!(current(), "[]");
        assert_eq!(first.sparql_store.purge_link_metadata_links().unwrap(), 1);
        assert_eq!(tasks_among(&first, &bases), bases[..1]);
        assert_eq!(current(), "[]");
        crate::perspectives::remove_perspective(&first.uuid).await;
        return;
    }
    drop(first);

    let p = persisted.restart().await;
    assert_eq!(tasks_among(&p, &bases), bases[..1]);
    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test]
async fn failed_shape_refresh_reads_new_membership() {
    let persisted = Persisted::new();
    let mut p = persisted.with_tasks(&["ad4m://old"]).await;
    for (pred, obj) in [
        ("ns://type", "ns://replacement"),
        ("ns://title", "literal:string:t"),
    ] {
        p.sparql_store
            .add_link(&signed("ad4m://new", pred, obj))
            .unwrap();
    }
    super::FAIL_REFRESH.with(|v| v.set(true));
    let result = p
        .register_shape_json(
            &TASK_SDNA.replace("ns://task", "ns://replacement"),
            &AgentContext::main_agent(),
        )
        .await;
    super::FAIL_REFRESH.with(|v| v.set(false));
    result.unwrap();
    assert!(p.sparql_store.types_dirty());
    let rows: serde_json::Value =
        serde_json::from_str(&p.model_query("ns://Task", "{}").await.unwrap()).unwrap();
    assert_eq!(rows["instances"].as_array().unwrap().len(), 1, "{rows}");
    assert_eq!(rows["instances"][0]["id"], "ad4m://new");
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

/// Removing a closed perspective deletes its row and its files, as for an open one.
#[tokio::test(flavor = "multi_thread")]
async fn removing_a_closed_perspective_deletes_its_row_and_files() {
    let persisted = Persisted::new();
    let uuid = persisted.handle.uuid.clone();
    drop(persisted.with_tasks(&["ad4m://t1"]).await);
    start_up().await;
    assert!(crate::perspectives::find_open_perspective(&uuid).is_none());
    let dir = crate::perspectives::perspective_dir(&uuid).unwrap();
    assert!(dir.exists());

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
