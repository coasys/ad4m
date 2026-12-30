//! Integration tests for the static `instance_*` surface, driven through
//! the same handler methods the MCP transport dispatches to.

use super::template_tools::TemplateToolParams;
use super::*;
use crate::mcp::server::McpContext;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::register_perspective;
use rmcp::handler::server::wrapper::Parameters;

/// A context whose MCP session presented the admin credential: the operator.
fn admin_context(dynamic_class_tools: bool) -> McpContext {
    McpContext::new(
        Some("test-admin".into()),
        crate::agent::capabilities::ListenerReach::Loopback,
        dynamic_class_tools,
    )
    .with_token("test-admin")
}

/// Flux-shaped Channel: string / boolean / integer scalars, one
/// `has_child` collection, class + property interpretation hints.
const CHANNEL_SDNA: &str = r#"{
  "target_class": "flux://Channel",
  "interpretation_hint": "A chat room that groups messages by topic.",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"flux://entry_type","target":"flux://has_channel"},
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://Channel"}
  ],
  "properties": [
    {"path":"flux://channel_name","name":"name","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "interpretation_hint":"Short room name.",
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://channel_name","target":"value"}]},
    {"path":"flux://channel_description","name":"description","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://channel_description","target":"value"}]},
    {"path":"flux://channel_is_pinned","name":"isPinned","datatype":"xsd:boolean","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://channel_is_pinned","target":"value"}]},
    {"path":"flux://channel_rank","name":"rank","datatype":"xsd:integer","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://channel_rank","target":"value"}]},
    {"path":"ad4m://has_child","name":"messages","collection":true,"writable":true,
     "interpretation_hint":"The messages posted in this room.",
     "adder":[{"action":"addLink","source":"this","predicate":"ad4m://has_child","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ad4m://has_child","target":"value"}]}
  ]
}"#;

/// Message whose body is stored as a signed literal envelope — the read
/// path has to unwrap it to the plain text.
const MESSAGE_SDNA: &str = r#"{
  "target_class": "flux://Message",
  "interpretation_hint": "One chat message.",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"flux://entry_type","target":"flux://has_message"},
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://Message"}
  ],
  "properties": [
    {"path":"flux://body","name":"body","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "resolve_language":"literal","interpretation_hint":"The message text.",
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://body","target":"value"}]}
  ]
}"#;

/// A perspective with both classes registered in the global registry, and
/// an MCP handler authenticated as admin against it — the same path an
/// external client takes minus the HTTP transport.
/// Relation-typed fixtures (`relation_kind` set on every relation):
/// Post --hasOne--> User (`writer`: forward, single-valued, writable),
/// Post --hasMany--> User (`reviewers`: forward relation collection),
/// Comment --belongsToOne--> Post (reverse, read-only on this side).
const USER_SDNA: &str = r#"{
  "target_class": "ns://User",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://User"}
  ],
  "properties": [
    {"path":"ns://user_name","name":"name","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://user_name","target":"value"}]}
  ]
}"#;

const POST_SDNA: &str = r#"{
  "target_class": "ns://Post",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Post"}
  ],
  "properties": [
    {"path":"ns://post_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://post_title","target":"value"}]},
    {"path":"ns://post_author","name":"writer","node_kind":"IRI","relation_kind":"hasOne","max_count":1,
     "target_class_name":"User","writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://post_author","target":"value"}]},
    {"path":"ns://post_reviewer","name":"reviewers","node_kind":"IRI","relation_kind":"hasMany",
     "target_class_name":"User","writable":true,
     "adder":[{"action":"addLink","source":"this","predicate":"ns://post_reviewer","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://post_reviewer","target":"value"}]}
  ]
}"#;

const COMMENT_SDNA: &str = r#"{
  "target_class": "ns://Comment",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Comment"}
  ],
  "properties": [
    {"path":"ns://comment_text","name":"text","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://comment_text","target":"value"}]},
    {"path":"ns://post_comments","name":"post","node_kind":"IRI","relation_kind":"belongsToOne",
     "target_class_name":"Post"}
  ]
}"#;

/// Unregisters the fixture perspective when the test ends (also on
/// panic), so tests that assert on empty global state stay honest.
struct PerspectiveGuard(String);
impl Drop for PerspectiveGuard {
    fn drop(&mut self) {
        crate::perspectives::unregister_perspective(&self.0);
    }
}

async fn setup(dynamic_class_tools: bool) -> (Ad4mMcpHandler, String, PerspectiveGuard) {
    setup_with(
        &[("Channel", CHANNEL_SDNA), ("Message", MESSAGE_SDNA)],
        dynamic_class_tools,
    )
    .await
}

async fn setup_with(
    classes: &[(&str, &str)],
    dynamic_class_tools: bool,
) -> (Ad4mMcpHandler, String, PerspectiveGuard) {
    let (perspective, _shapes, _ctx) = setup_perspective_no_llm(classes).await;
    let uuid = perspective.persisted.load().uuid.clone();
    register_perspective(uuid.clone(), perspective);
    let handler = Ad4mMcpHandler::new(admin_context(dynamic_class_tools));
    let guard = PerspectiveGuard(uuid.clone());
    (handler, uuid, guard)
}

fn parse(s: &str) -> Value {
    serde_json::from_str(s).unwrap_or_else(|e| panic!("tool returned non-JSON ({e}): {s}"))
}

fn find<'a>(list: &'a [Value], name: &str) -> &'a Value {
    list.iter()
        .find(|v| v["name"] == name)
        .unwrap_or_else(|| panic!("no entry named {name} in {list:?}"))
}

fn props(pairs: &[(&str, Value)]) -> Map<String, Value> {
    pairs
        .iter()
        .map(|(k, v)| (k.to_string(), v.clone()))
        .collect()
}

#[test]
fn friendly_type_maps_xsd_datatypes() {
    assert_eq!(friendly_type(None), "string");
    assert_eq!(
        friendly_type(Some("http://www.w3.org/2001/XMLSchema#string")),
        "string"
    );
    assert_eq!(friendly_type(Some("xsd:string")), "string");
    assert_eq!(friendly_type(Some("xsd:boolean")), "boolean");
    assert_eq!(
        friendly_type(Some("http://www.w3.org/2001/XMLSchema#integer")),
        "integer"
    );
    assert_eq!(friendly_type(Some("xsd:int")), "integer");
    assert_eq!(friendly_type(Some("xsd:decimal")), "number");
    assert_eq!(friendly_type(Some("xsd:double")), "number");
    assert_eq!(friendly_type(Some("xsd:dateTime")), "datetime");
    assert_eq!(
        friendly_type(Some("http://www.w3.org/2001/XMLSchema#date")),
        "datetime"
    );
    assert_eq!(friendly_type(Some("xsd:hexBinary")), "hexbinary");
}

#[tokio::test(flavor = "multi_thread")]
async fn describe_perspective_reports_schema_as_data() {
    let (handler, uuid, _guard) = setup(false).await;
    let out = handler
        .describe_perspective(Parameters(DescribePerspectiveParams {
            perspective_id: uuid.clone(),
        }))
        .await;
    let desc = parse(&out);
    assert_eq!(desc["perspective_id"], uuid);

    let classes = desc["classes"].as_array().expect("classes array");
    let channel = find(classes, "Channel");
    assert_eq!(channel["class_uri"], "flux://Channel");
    assert_eq!(
        channel["interpretation_hint"],
        "A chat room that groups messages by topic."
    );

    let properties = channel["properties"].as_array().expect("properties");
    let name = find(properties, "name");
    assert_eq!(name["type"], "string");
    assert_eq!(name["required"], true);
    assert_eq!(name["cardinality"], json!({"min": 1, "max": 1}));
    assert_eq!(name["predicate"], "flux://channel_name");
    assert_eq!(name["interpretation_hint"], "Short room name.");
    assert_eq!(find(properties, "isPinned")["type"], "boolean");
    assert_eq!(find(properties, "rank")["type"], "integer");
    assert_eq!(find(properties, "description")["required"], false);
    assert!(
        properties.iter().all(|p| p["name"] != "messages"),
        "collections must not be listed under properties"
    );

    let collections = channel["collections"].as_array().expect("collections");
    let messages = find(collections, "messages");
    assert_eq!(messages["predicate"], "ad4m://has_child");
    assert_eq!(messages["cardinality"]["max"], Value::Null);
    assert_eq!(
        messages["interpretation_hint"],
        "The messages posted in this room."
    );

    let message = find(classes, "Message");
    let body = find(message["properties"].as_array().unwrap(), "body");
    assert_eq!(body["required"], true);
    assert_eq!(body["resolve_language"], "literal");

    assert!(desc["flows"].as_array().unwrap().is_empty());
    assert!(desc["usage"].as_str().unwrap().contains("instance_create"));
}

/// A class whose state is per-replica: `local: true` declared on the property
/// shapes only, the way an agent writes it through `add_model`. No action
/// carries the flag.
const LOCAL_CACHE_SDNA: &str = r#"{
  "target_class": "cache://Cache",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"cache://Cache"}
  ],
  "properties": [
    {"path":"cache://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"cache://title","target":"value"}]},
    {"path":"cache://state","name":"state","datatype":"xsd:string","max_count":1,"writable":true,"local":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"cache://state","target":"value"}]},
    {"path":"cache://mark","name":"marks","collection":true,"writable":true,"local":true,
     "adder":[{"action":"addLink","source":"this","predicate":"cache://mark","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"cache://mark","target":"value"}]}
  ]
}"#;

/// `describe_perspective` is the only place a client can learn that a property
/// stays on this executor. Until `ShapeProperty` carried `local`, the model-query
/// layer parsed the flag out of the SHACL graph and threw it away, so the
/// description could not say it at all.
#[tokio::test(flavor = "multi_thread")]
async fn describe_perspective_surfaces_the_local_flag() {
    let (handler, uuid, _guard) = setup_with(&[("Cache", LOCAL_CACHE_SDNA)], false).await;
    let desc = parse(
        &handler
            .describe_perspective(Parameters(DescribePerspectiveParams {
                perspective_id: uuid.clone(),
            }))
            .await,
    );

    let cache = find(desc["classes"].as_array().expect("classes"), "Cache");
    let properties = cache["properties"].as_array().expect("properties");

    let state = find(properties, "state");
    assert_eq!(state["local"], json!(true));
    assert!(
        state["local_note"]
            .as_str()
            .unwrap_or_default()
            .contains("not shared"),
        "the flag needs a note saying what it costs: {state:?}"
    );

    let title = find(properties, "title");
    assert!(
        title.get("local").is_none(),
        "a shared property must not be annotated at all: {title:?}"
    );

    let marks = find(
        cache["collections"].as_array().expect("collections"),
        "marks",
    );
    assert_eq!(marks["local"], json!(true));

    // A local property is still writable — only its reach differs.
    assert!(state.get("read_only").is_none());
}

/// `instance_create` and `instance_add_to_collection` write collection links
/// themselves instead of running the class's `adder` action, so they never see
/// the action's `local` flag and have to resolve it from the property shape.
/// Without that, a `local` collection is gossiped by exactly these two tools
/// while its scalar siblings stay local.
#[tokio::test(flavor = "multi_thread")]
async fn instance_writes_honour_the_local_flag() {
    use crate::types::{LinkQuery, LinkStatus};

    let (handler, uuid, _guard) = setup_with(&[("Cache", LOCAL_CACHE_SDNA)], false).await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Cache".to_string(),
                properties: Some(props(&[
                    ("title", json!("a cache")),
                    ("state", json!("warm")),
                    ("marks", json!(["one"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let base_uri = created["base_uri"]
        .as_str()
        .unwrap_or_else(|| panic!("instance_create returned no base_uri: {created}"))
        .to_string();

    parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Cache".to_string(),
                base_uri: base_uri.clone(),
                collection: "marks".to_string(),
                item_uri: "cache://item/two".to_string(),
            }))
            .await,
    );

    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let statuses = |predicate: &'static str| {
        let perspective = perspective.clone();
        let base_uri = base_uri.clone();
        async move {
            perspective
                .get_links(&LinkQuery {
                    source: Some(base_uri),
                    predicate: Some(predicate.to_string()),
                    ..Default::default()
                })
                .await
                .expect("get_links")
                .into_iter()
                .map(|l| l.status.clone().unwrap_or(LinkStatus::Shared))
                .collect::<Vec<_>>()
        }
    };

    assert_eq!(
        statuses("cache://state").await,
        vec![LinkStatus::Local],
        "a local scalar written by instance_create",
    );
    assert_eq!(
        statuses("cache://title").await,
        vec![LinkStatus::Shared],
        "a shared property is unaffected",
    );
    let marks = statuses("cache://mark").await;
    assert_eq!(
        marks.len(),
        2,
        "one from create, one from add_to_collection"
    );
    assert!(
        marks.iter().all(|s| *s == LinkStatus::Local),
        "both collection write paths must honour local, got {marks:?}",
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn validation_names_property_type_and_cardinality() {
    let (_handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let shape = perspective.get_shape("Channel").expect("Channel shape");

    // Missing required property.
    let errs = validate_properties(
        &shape,
        &props(&[("description", json!("no name"))]),
        WriteMode::Create,
    )
    .expect_err("missing name must fail");
    assert_eq!(errs.len(), 1);
    assert_eq!(errs[0].property, "name");
    assert!(errs[0].problem.contains("missing required"));
    assert_eq!(errs[0].expected_type.as_deref(), Some("string"));
    assert!(errs[0]
        .cardinality
        .as_deref()
        .unwrap()
        .contains("minCount 1"));

    // Wrong type + array on a single-valued property: both reported.
    let errs = validate_properties(
        &shape,
        &props(&[("name", json!(["a", "b"])), ("isPinned", json!("maybe"))]),
        WriteMode::Create,
    )
    .expect_err("bad values must fail");
    assert_eq!(errs.len(), 2, "{errs:?}");
    let pinned = errs.iter().find(|e| e.property == "isPinned").unwrap();
    assert_eq!(pinned.expected_type.as_deref(), Some("boolean"));
    assert!(pinned.received.as_deref().unwrap().contains("maybe"));
    let name = errs.iter().find(|e| e.property == "name").unwrap();
    assert!(name.problem.contains("array of 2"));
    assert!(name.cardinality.as_deref().unwrap().contains("maxCount 1"));

    // Unknown property lists the available ones.
    let errs = validate_properties(
        &shape,
        &props(&[("name", json!("x")), ("nmae", json!("typo"))]),
        WriteMode::Create,
    )
    .expect_err("unknown property must fail");
    assert_eq!(errs[0].property, "nmae");
    assert!(errs[0].problem.contains("unknown property"));
    assert!(errs[0].problem.contains("description"));

    // Lenient coercion where intent is unambiguous.
    let ok = validate_properties(
        &shape,
        &props(&[
            ("name", json!("general")),
            ("rank", json!("7")),
            ("isPinned", json!("TRUE")),
            ("messages", json!(["flux://m1", "flux://m2"])),
        ]),
        WriteMode::Create,
    )
    .expect("valid create");
    assert_eq!(ok.scalars["rank"], json!(7));
    assert_eq!(ok.scalars["isPinned"], json!(true));
    assert_eq!(
        ok.collections,
        vec![(
            "messages".to_string(),
            vec![json!("flux://m1"), json!("flux://m2")]
        )]
    );

    // Case-insensitive property names resolve to the canonical spelling.
    let ok = validate_properties(
        &shape,
        &props(&[("Name", json!("x")), ("ispinned", json!(false))]),
        WriteMode::Create,
    )
    .expect("case-insensitive names");
    assert!(ok.scalars.contains_key("name"));
    assert!(ok.scalars.contains_key("isPinned"));

    // Update: no required check, an array on a collection sets its members.
    let ok = validate_properties(
        &shape,
        &props(&[("description", json!("only this"))]),
        WriteMode::Update,
    )
    .expect("partial update");
    assert_eq!(ok.scalars.len(), 1);
    let set = validate_properties(
        &shape,
        &props(&[("messages", json!(["flux://m1"]))]),
        WriteMode::Update,
    )
    .expect("a collection on update sets its members");
    assert_eq!(set.collections.len(), 1);
    let errs = validate_properties(&shape, &props(&[("nope", json!(5))]), WriteMode::Update)
        .expect_err("an undeclared property is refused");

    // The error payload carries the summary in `error` too.
    let payload = parse(&validation_failure("Channel", &errs));
    assert!(payload["error"].as_str().unwrap().contains("nope"));
    assert_eq!(payload["validation_errors"][0]["property"], "nope");
}

/// A relation may name a `target_class` the perspective never registered
/// (issue #1015). Describing the *same* shape in two perspectives — one
/// without `User`, one with it — shows the marker follows the perspective's
/// class set rather than anything in the shape itself.
#[tokio::test(flavor = "multi_thread")]
async fn describe_perspective_marks_unregistered_relation_targets() {
    async fn post_class(classes: &[(&str, &str)]) -> Value {
        let (handler, uuid, _guard) = setup_with(classes, false).await;
        let desc = parse(
            &handler
                .describe_perspective(Parameters(DescribePerspectiveParams {
                    perspective_id: uuid.clone(),
                }))
                .await,
        );
        find(desc["classes"].as_array().expect("classes array"), "Post").clone()
    }

    // Post on its own: `writer` (hasOne) and `reviewers` (hasMany) both point
    // at User, which no class in this perspective declares.
    let post = post_class(&[("Post", POST_SDNA)]).await;
    let writer = find(post["properties"].as_array().unwrap(), "writer");
    assert_eq!(writer["target_class"], "User", "{writer}");
    assert_eq!(writer["target_class_registered"], false, "{writer}");
    assert!(
        writer["target_class_note"]
            .as_str()
            .unwrap_or_default()
            .contains("not registered"),
        "{writer}"
    );
    let reviewers = find(post["collections"].as_array().unwrap(), "reviewers");
    assert_eq!(reviewers["target_class_registered"], false, "{reviewers}");

    // Same shape, User registered alongside it: nothing to warn about, and the
    // keys are absent rather than present-and-true.
    let post = post_class(&[("User", USER_SDNA), ("Post", POST_SDNA)]).await;
    let writer = find(post["properties"].as_array().unwrap(), "writer");
    assert_eq!(writer["target_class"], "User", "{writer}");
    assert!(writer.get("target_class_registered").is_none(), "{writer}");
    assert!(writer.get("target_class_note").is_none(), "{writer}");
    let reviewers = find(post["collections"].as_array().unwrap(), "reviewers");
    assert!(
        reviewers.get("target_class_registered").is_none(),
        "{reviewers}"
    );
}

/// A `Task` shape in namespace `ns`.
fn task_sdna(ns: &str) -> String {
    format!(
        r#"{{
  "target_class": "{ns}://Task",
  "constructor_actions": [
    {{"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"{ns}://Task"}}
  ],
  "properties": [
    {{"path":"{ns}://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{{"action":"setSingleTarget","source":"this","predicate":"{ns}://title","target":"value"}}]}}
  ]
}}"#
    )
}

/// Two classes of one name (`a://Task`, `b://Task`) are both described,
/// each named by its target class IRI, and the instance tools take that IRI
/// (and the IRI of a class whose name is its own) as `class_name`.
#[tokio::test(flavor = "multi_thread")]
async fn describe_perspective_lists_two_classes_of_one_name() {
    let (a, b) = (task_sdna("a"), task_sdna("b"));
    let (handler, uuid, _guard) = setup_with(
        &[("Task", &a), ("Task", &b), ("Channel", CHANNEL_SDNA)],
        false,
    )
    .await;
    let desc = parse(
        &handler
            .describe_perspective(Parameters(DescribePerspectiveParams {
                perspective_id: uuid.clone(),
            }))
            .await,
    );
    let classes = desc["classes"].as_array().expect("classes array");
    let listed: Vec<(&str, &str)> = classes
        .iter()
        .map(|c| {
            (
                c["name"].as_str().unwrap(),
                c["class_uri"].as_str().unwrap(),
            )
        })
        .collect();
    assert_eq!(
        listed,
        vec![
            ("Channel", "flux://Channel"),
            ("a://Task", "a://Task"),
            ("b://Task", "b://Task"),
        ],
        "{desc}"
    );

    for class_name in ["b://Task", "a://Task"] {
        let created = parse(
            &handler
                .instance_create(Parameters(InstanceCreateParams {
                    perspective_id: uuid.clone(),
                    class_name: class_name.into(),
                    properties: Some(props(&[("title", json!(class_name))])),
                    base_uri: None,
                    parent: None,
                }))
                .await,
        );
        assert_eq!(created["created"], true, "{created}");
        let base_uri = created["base_uri"].as_str().unwrap().to_string();
        let (ns, _) = class_name.split_once("://").unwrap();
        let p = crate::perspectives::get_perspective(&uuid).unwrap();
        let titles = p
            .get_links(&crate::types::LinkQuery {
                source: Some(base_uri.clone()),
                predicate: Some(format!("{ns}://title")),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(titles.len(), 1, "{class_name} writes its own predicate");
    }

    let channel = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "flux://Channel".into(),
                properties: Some(props(&[("name", json!("general"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(channel["created"], true, "{channel}");
}

/// Relation-typed properties through the generic tools: schema exposure,
/// URI-gated writes on a forward hasOne, rejection of non-URI values, and
/// read-only enforcement on a belongsTo (reverse) relation.
#[tokio::test(flavor = "multi_thread")]
async fn instance_tools_relation_typed_properties() {
    let (handler, uuid, _guard) = setup_with(
        &[
            ("User", USER_SDNA),
            ("Post", POST_SDNA),
            ("Comment", COMMENT_SDNA),
        ],
        false,
    )
    .await;

    // describe_perspective exposes the relation with kind + target class,
    // and marks the reverse side read-only.
    let desc = parse(
        &handler
            .describe_perspective(Parameters(DescribePerspectiveParams {
                perspective_id: uuid.clone(),
            }))
            .await,
    );
    let classes = desc["classes"].as_array().expect("classes array");
    let post = find(classes, "Post");
    let writer = find(post["properties"].as_array().expect("post props"), "writer");
    assert_eq!(writer["type"], "reference");
    assert_eq!(writer["relation_kind"], "hasOne");
    assert_eq!(writer["target_class"], "User");
    let comment = find(classes, "Comment");
    let post_rel = find(
        comment["properties"].as_array().expect("comment props"),
        "post",
    );
    assert_eq!(post_rel["relation_kind"], "belongsToOne");
    assert_eq!(post_rel["read_only"], true, "{post_rel}");

    // Create a User, then a Post pointing at it through the relation.
    let user = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "User".into(),
                properties: Some(props(&[("name", json!("Geordi"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(user["created"], true, "{user}");
    let user_uri = user["base_uri"].as_str().unwrap().to_string();

    let post = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                properties: Some(props(&[
                    ("title", json!("Warp field notes")),
                    ("writer", json!(user_uri.clone())),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(post["created"], true, "{post}");
    let post_uri = post["base_uri"].as_str().unwrap().to_string();

    // Read back: the hasOne relation resolves to the linked User's URI.
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                base_uri: post_uri.clone(),
            }))
            .await,
    );
    assert_eq!(got["title"], "Warp field notes", "{got}");
    let writer_val = &got["writer"];
    let writer_str = writer_val
        .as_str()
        .map(|s| s.to_string())
        .or_else(|| {
            writer_val
                .get("id")
                .and_then(|v| v.as_str())
                .map(|s| s.to_string())
        })
        .unwrap_or_else(|| writer_val.to_string());
    assert!(
        writer_str.contains(&user_uri),
        "writer should resolve to the linked user, got: {got}"
    );

    // A non-URI value for a relation property is rejected before any write
    // (the is_safe_iri_target gate).
    let bad = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                properties: Some(props(&[
                    ("title", json!("Bad author")),
                    ("writer", json!("Geordi La Forge")),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert!(bad["error"].is_string(), "{bad}");
    assert_eq!(bad["validation_errors"][0]["property"], "writer", "{bad}");
    assert!(
        bad["validation_errors"][0]["problem"]
            .as_str()
            .unwrap()
            .contains("existing User instance"),
        "{bad}"
    );

    // Writing the reverse side of a belongsTo relation is rejected: the
    // link lives on the target instance.
    let comment = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Comment".into(),
                properties: Some(props(&[("text", json!("Fascinating."))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(comment["created"], true, "{comment}");
    let comment_uri = comment["base_uri"].as_str().unwrap().to_string();

    let reverse_write = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Comment".into(),
                base_uri: comment_uri,
                properties: props(&[("post", json!(post_uri))]),
            }))
            .await,
    );
    assert!(reverse_write["error"].is_string(), "{reverse_write}");
    assert_eq!(
        reverse_write["validation_errors"][0]["property"], "post",
        "{reverse_write}"
    );
}

/// The URIs a hydrated relation value refers to: a scalar relation is a
/// URI string or an `{id: …}` object, a collection relation an array of
/// either.
fn relation_ids(value: &Value) -> Vec<String> {
    let one = |v: &Value| -> Option<String> {
        v.as_str()
            .map(str::to_string)
            .or_else(|| v.get("id").and_then(Value::as_str).map(str::to_string))
    };
    match value {
        Value::Array(items) => items.iter().filter_map(one).collect(),
        other => one(other).into_iter().collect(),
    }
}

/// Every write path that stores a relation target runs through the
/// `is_safe_iri_target` gate, on a class whose relations carry
/// `relationKind`: well-formed instance URIs are stored and read back;
/// prose — including scheme-lookalike prose such as "Note: …" — is
/// rejected before anything is written. Covered: instance_create (scalar
/// relation and relation-collection items), instance_update, and
/// instance_add_to_collection.
#[tokio::test(flavor = "multi_thread")]
async fn relation_targets_are_iri_gated_on_every_write_path() {
    let (handler, uuid, _guard) = setup_with(
        &[
            ("User", USER_SDNA),
            ("Post", POST_SDNA),
            ("Comment", COMMENT_SDNA),
        ],
        false,
    )
    .await;

    async fn get_post(handler: &Ad4mMcpHandler, uuid: &str, base_uri: &str) -> Value {
        parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    include_unverified: None,
                    perspective_id: uuid.to_string(),
                    class_name: "Post".into(),
                    base_uri: base_uri.to_string(),
                }))
                .await,
        )
    }
    async fn post_count(handler: &Ad4mMcpHandler, uuid: &str) -> u64 {
        parse(
            &handler
                .instance_query(Parameters(InstanceQueryParams {
                    include_unverified: None,
                    perspective_id: uuid.to_string(),
                    class_name: "Post".into(),
                    filter: None,
                    parent: None,
                    limit: None,
                    offset: None,
                }))
                .await,
        )["count"]
            .as_u64()
            .unwrap()
    }

    // The hasMany relation is presented as a collection typed as a
    // reference to User, with its kind.
    let desc = parse(
        &handler
            .describe_perspective(Parameters(DescribePerspectiveParams {
                perspective_id: uuid.clone(),
            }))
            .await,
    );
    let post_class = find(desc["classes"].as_array().unwrap(), "Post");
    let reviewers = find(post_class["collections"].as_array().unwrap(), "reviewers");
    assert_eq!(reviewers["type"], "reference", "{reviewers}");
    assert_eq!(reviewers["relation_kind"], "hasMany", "{reviewers}");
    assert_eq!(reviewers["target_class"], "User", "{reviewers}");

    let mut users = Vec::new();
    for name in ["Data", "Geordi"] {
        let u = parse(
            &handler
                .instance_create(Parameters(InstanceCreateParams {
                    perspective_id: uuid.clone(),
                    class_name: "User".into(),
                    properties: Some(props(&[("name", json!(name))])),
                    base_uri: None,
                    parent: None,
                }))
                .await,
        );
        assert_eq!(u["created"], true, "{u}");
        users.push(u["base_uri"].as_str().unwrap().to_string());
    }
    let (data, geordi) = (users[0].clone(), users[1].clone());

    // instance_create: instance URIs are accepted on the scalar relation
    // and as relation-collection items, and read back as those instances.
    let post = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                properties: Some(props(&[
                    ("title", json!("Warp field notes")),
                    ("writer", json!(data.clone())),
                    ("reviewers", json!([geordi.clone()])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(post["created"], true, "{post}");
    assert_eq!(
        post["collections_set"]["reviewers"],
        json!([geordi.clone()]),
        "{post}"
    );
    let post_uri = post["base_uri"].as_str().unwrap().to_string();
    let got = get_post(&handler, &uuid, &post_uri).await;
    assert_eq!(relation_ids(&got["writer"]), vec![data.clone()], "{got}");
    assert_eq!(
        relation_ids(&got["reviewers"]),
        vec![geordi.clone()],
        "{got}"
    );

    // instance_create: a prose relation-collection item is rejected by
    // validation and nothing is created.
    let posts_before = post_count(&handler, &uuid).await;
    let bad = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                properties: Some(props(&[
                    ("title", json!("Bad reviewers")),
                    ("writer", json!(data.clone())),
                    ("reviewers", json!(["Beverly Crusher"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert!(bad["error"].is_string(), "{bad}");
    assert_eq!(
        bad["validation_errors"][0]["property"], "reviewers",
        "{bad}"
    );
    let problem = bad["validation_errors"][0]["problem"].as_str().unwrap();
    assert!(
        problem.contains("collection item") && problem.contains("existing User instance"),
        "{bad}"
    );
    assert_eq!(post_count(&handler, &uuid).await, posts_before);

    // instance_update on the hasOne relation: a URI is stored; prose (plain
    // or scheme-lookalike) is rejected and the stored value survives.
    let upd = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                base_uri: post_uri.clone(),
                properties: props(&[("writer", json!(geordi.clone()))]),
            }))
            .await,
    );
    assert_eq!(upd["success"], true, "{upd}");
    let got = get_post(&handler, &uuid, &post_uri).await;
    assert_eq!(relation_ids(&got["writer"]), vec![geordi.clone()], "{got}");
    for prose in ["Data Soong", "Note: buy milk"] {
        let rejected = parse(
            &handler
                .instance_update(Parameters(InstanceUpdateParams {
                    perspective_id: uuid.clone(),
                    class_name: "Post".into(),
                    base_uri: post_uri.clone(),
                    properties: props(&[("writer", json!(prose))]),
                }))
                .await,
        );
        assert!(rejected["error"].is_string(), "{prose}: {rejected}");
        assert_eq!(
            rejected["validation_errors"][0]["property"], "writer",
            "{prose}: {rejected}"
        );
        assert!(
            rejected["validation_errors"][0]["problem"]
                .as_str()
                .unwrap()
                .contains("existing User instance"),
            "{prose}: {rejected}"
        );
    }
    let got = get_post(&handler, &uuid, &post_uri).await;
    assert_eq!(relation_ids(&got["writer"]), vec![geordi.clone()], "{got}");

    // instance_add_to_collection on the hasMany relation: same gate.
    let add = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Post".into(),
                base_uri: post_uri.clone(),
                collection: "reviewers".into(),
                item_uri: data.clone(),
            }))
            .await,
    );
    assert_eq!(add["success"], true, "{add}");
    assert_eq!(add["links_added"], 1, "{add}");
    let got = get_post(&handler, &uuid, &post_uri).await;
    let mut ids = relation_ids(&got["reviewers"]);
    ids.sort();
    let mut expected = vec![data.clone(), geordi.clone()];
    expected.sort();
    assert_eq!(ids, expected, "{got}");
    for prose in ["Beverly Crusher", "TODO: ask Picard"] {
        let rejected = parse(
            &handler
                .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                    perspective_id: uuid.clone(),
                    class_name: "Post".into(),
                    base_uri: post_uri.clone(),
                    collection: "reviewers".into(),
                    item_uri: prose.into(),
                }))
                .await,
        );
        assert!(rejected["error"].is_string(), "{prose}: {rejected}");
        assert_eq!(
            rejected["validation_errors"][0]["property"], "reviewers",
            "{prose}: {rejected}"
        );
        assert!(
            rejected["validation_errors"][0]["problem"]
                .as_str()
                .unwrap()
                .contains("existing User instance"),
            "{prose}: {rejected}"
        );
    }

    // Nothing but the two instance URIs ever reached the store as a
    // reviewer link — no prose target was written and then hidden.
    let raw = crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(post_uri.clone()),
            predicate: Some("ns://post_reviewer".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    let mut stored: Vec<&str> = raw.iter().map(|l| l.data.target.as_str()).collect();
    stored.sort();
    let mut expected: Vec<&str> = vec![data.as_str(), geordi.as_str()];
    expected.sort();
    assert_eq!(stored, expected, "{raw:?}");
}

#[tokio::test(flavor = "multi_thread")]
async fn instance_tools_round_trip_typed_data() {
    let (handler, uuid, _guard) = setup(false).await;

    // Create a channel with typed values.
    let out = handler
        .instance_create(Parameters(InstanceCreateParams {
            perspective_id: uuid.clone(),
            class_name: "Channel".into(),
            properties: Some(props(&[
                ("name", json!("general")),
                ("isPinned", json!(true)),
                ("rank", json!(3)),
            ])),
            base_uri: None,
            parent: None,
        }))
        .await;
    let created = parse(&out);
    assert_eq!(created["created"], true, "{out}");
    let channel = created["base_uri"].as_str().unwrap().to_string();

    // Read it back: native JSON types, not strings.
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert_eq!(got["id"], channel);
    assert_eq!(got["name"], "general");
    assert_eq!(got["isPinned"], true);
    assert_eq!(got["rank"], 3);

    // Validation happens before any write: nothing created on failure.
    let bad = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("isPinned", json!("maybe"))])),
                base_uri: Some("flux://never-created".into()),
                parent: None,
            }))
            .await,
    );
    let err = bad["error"].as_str().unwrap();
    assert!(err.contains("name") && err.contains("isPinned"), "{err}");
    assert!(
        err.contains("boolean") && err.contains("minCount 1"),
        "{err}"
    );
    let missing = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: "flux://never-created".into(),
            }))
            .await,
    );
    assert!(missing["error"]
        .as_str()
        .unwrap()
        .contains("No Channel instance"));

    // Messages: one linked via `parent`, one via the collection tool.
    let m1 = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                properties: Some(props(&[("body", json!("Hello from a static tool"))])),
                base_uri: None,
                parent: Some(channel.clone()),
            }))
            .await,
    );
    assert_eq!(m1["created"], true, "{m1}");
    assert_eq!(m1["added_to_parent"], true);
    let msg1 = m1["base_uri"].as_str().unwrap().to_string();

    let m2 = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "message".into(), // case-insensitive class name
                properties: Some(props(&[("body", json!("Second message"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(m2["created"], true, "{m2}");
    assert_eq!(m2["class_name"], "Message");
    let msg2 = m2["base_uri"].as_str().unwrap().to_string();

    let add = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                collection: "messages".into(),
                item_uri: msg2.clone(),
            }))
            .await,
    );
    assert_eq!(add["success"], true, "{add}");
    assert_eq!(add["links_added"], 1, "{add}");

    // Adding an item that is already a member is a no-op: no second link,
    // no duplicate entry when the collection is read back.
    let again = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                collection: "messages".into(),
                item_uri: msg2.clone(),
            }))
            .await,
    );
    assert_eq!(again["success"], true, "{again}");
    assert_eq!(again["links_added"], 0, "{again}");
    assert_eq!(again["already_member"], true, "{again}");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    let members = got["messages"].as_array().expect("messages array");
    assert!(members.contains(&json!(msg1)) && members.contains(&json!(msg2)));
    assert_eq!(members.len(), 2, "no duplicate membership: {got}");
    let raw_membership = crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(channel.clone()),
            predicate: Some("ad4m://has_child".to_string()),
            target: Some(msg2.clone()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(
        raw_membership.len(),
        1,
        "exactly one membership link: {raw_membership:?}"
    );

    // Query: envelope-stored bodies come back as plain text; parent
    // scope and filters narrow; pagination reports the full count.
    let all = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(all["count"], 2, "{all}");
    let bodies: Vec<&str> = all["instances"]
        .as_array()
        .unwrap()
        .iter()
        .map(|i| i["body"].as_str().unwrap())
        .collect();
    assert!(bodies.contains(&"Hello from a static tool"));
    assert!(bodies.contains(&"Second message"));

    let in_channel = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: None,
                parent: Some(channel.clone()),
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(in_channel["count"], 2, "{in_channel}");

    let filtered = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: Some(props(&[("body", json!({"contains": "Second"}))])),
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(filtered["count"], 1, "{filtered}");
    assert_eq!(filtered["instances"][0]["id"], msg2);

    let paged = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: None,
                parent: None,
                limit: Some(1),
                offset: None,
            }))
            .await,
    );
    assert_eq!(paged["count"], 1);
    assert_eq!(paged["total_count"], 2);

    let bad_filter = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: Some(props(&[("subject", json!("x"))])),
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    let err = bad_filter["error"].as_str().unwrap();
    assert!(err.contains("subject") && err.contains("body"), "{err}");

    // Update: partial, validated, atomic.
    let upd = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                properties: props(&[
                    ("name", json!("general-renamed")),
                    ("isPinned", json!(false)),
                ]),
            }))
            .await,
    );
    assert_eq!(upd["success"], true, "{upd}");
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert_eq!(got["name"], "general-renamed");
    assert_eq!(got["isPinned"], false);
    assert_eq!(got["rank"], 3, "untouched property must survive the update");

    // An array on a relation sets its members: the collection holds exactly those.
    let set_members = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                properties: props(&[("messages", json!([msg1.clone()]))]),
            }))
            .await,
    );
    assert_eq!(set_members["success"], true, "{set_members}");
    let after_set = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert_eq!(after_set["messages"], json!([msg1.clone()]), "{after_set}");

    // Remove: refuses when the class doesn't match, cascades when it does.
    let wrong = parse(
        &handler
            .instance_remove(Parameters(InstanceRemoveParams {
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert!(wrong["error"]
        .as_str()
        .unwrap()
        .contains("No Message instance"));

    let removed = parse(
        &handler
            .instance_remove(Parameters(InstanceRemoveParams {
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                base_uri: msg2.clone(),
            }))
            .await,
    );
    assert_eq!(removed["success"], true, "{removed}");
    assert!(removed["links_removed"].as_u64().unwrap() > 0);

    let left = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(left["count"], 1);
    assert_eq!(left["instances"][0]["id"], msg1);

    // Unknown class: lists what is registered.
    let unknown = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Widget".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    let err = unknown["error"].as_str().unwrap();
    assert!(err.contains("Widget") && err.contains("Channel") && err.contains("Message"));
}

/// What a request without a token on a loopback listener contributes, proxied (with a
/// forwarding header) or not.
fn tokenless_request(proxied: bool) -> crate::mcp::tools::RequestAuth {
    let mut request = axum::http::Request::builder();
    if proxied {
        request = request.header("x-forwarded-for", "203.0.113.9");
    }
    let (parts, _) = request
        .extension(crate::agent::capabilities::ListenerReach::Loopback)
        .body(())
        .unwrap()
        .into_parts();
    crate::mcp::tools::RequestAuth {
        header: None,
        reach: Some(crate::api::auth::listener_reach(&parts)),
    }
}

// On a loopback listener of an executor without an admin credential, a caller without a
// token is the operator unless its request came through a proxy (#1059). What a tool resolves
// without the request in hand (`session()` for tools/list's class tools, the login tools'
// call without a token, `sign_in`) must read the request's reach, not the listener's.
#[tokio::test(flavor = "multi_thread")]
async fn a_proxied_request_without_a_token_is_not_the_operator_anywhere() {
    let (_admin, _uuid, _guard) = setup(true).await;
    let handler = Ad4mMcpHandler::new(McpContext::new(
        None,
        crate::agent::capabilities::ListenerReach::Loopback,
        true,
    ));
    let names = |tools: Vec<rmcp::model::Tool>| -> Vec<String> {
        tools.iter().map(|t| t.name.to_string()).collect()
    };

    let local = handler.for_request(&tokenless_request(false));
    assert!(local.session().await.unwrap().is_operator());
    assert!(local.tokenless_session().unwrap().is_operator());
    let listed = names(local.exposed_tools().await);
    assert!(listed.iter().any(|n| n == "channel_create"), "{listed:?}");

    let proxied = handler.for_request(&tokenless_request(true));
    let err = proxied.session().await.unwrap_err();
    assert!(err.starts_with("Authentication required"), "{err}");
    assert!(!proxied.tokenless_session().unwrap().is_authenticated());
    let listed = names(proxied.exposed_tools().await);
    assert!(
        !listed
            .iter()
            .any(|n| n.starts_with("channel_") || n.starts_with("message_")),
        "a proxied caller lists the operator's classes: {listed:?}"
    );
}

/// `tools/list` on a fresh MCP session (no remembered caller) with `header` as its
/// `Authorization` credential, on a network listener: the names it lists.
async fn listed_on_a_fresh_session(header: Option<&str>) -> Vec<String> {
    let handler = Ad4mMcpHandler::new(McpContext::new(
        Some("test-admin".into()),
        crate::agent::capabilities::ListenerReach::Network,
        true,
    ));
    listed_names(&handler, header).await
}

async fn listed_names(handler: &Ad4mMcpHandler, header: Option<&str>) -> Vec<String> {
    let auth = crate::mcp::tools::RequestAuth {
        header: header.map(str::to_string),
        reach: Some(crate::agent::capabilities::ListenerReach::Network),
    };
    handler
        .listed_tools(auth)
        .await
        .iter()
        .map(|t| t.name.to_string())
        .collect()
}

fn lists_classes(names: &[String]) -> bool {
    names
        .iter()
        .any(|n| n.starts_with("channel_") || n.starts_with("message_"))
}

// tools/list authenticates with its own request's header, as tools/call does: a client that
// discovers tools before its first call sees what that credential may read, and only that.
#[tokio::test(flavor = "multi_thread")]
async fn tools_list_authenticates_with_its_request_header() {
    let (_admin, _uuid, _guard) = setup(true).await;

    let listed = listed_on_a_fresh_session(Some("test-admin")).await;
    assert!(listed.iter().any(|n| n == "channel_create"), "{listed:?}");

    for header in [None, Some("not-a-credential")] {
        let listed = listed_on_a_fresh_session(header).await;
        assert!(
            !lists_classes(&listed),
            "{header:?} lists private classes: {listed:?}"
        );
        assert!(listed.iter().any(|n| n == "instance_create"), "{listed:?}");
    }

    // A fresh header replaces a remembered session that expired.
    let expired = crate::agent::session::Session::for_test(
        crate::agent::session::Principal::Agent(crate::agent::AgentContext::main_agent()),
    )
    .expiring_at(1);
    let handler = Ad4mMcpHandler::new(
        McpContext::new(
            Some("test-admin".into()),
            crate::agent::capabilities::ListenerReach::Network,
            true,
        )
        .with_session(std::sync::Arc::new(expired)),
    );
    let listed = listed_names(&handler, Some("test-admin")).await;
    assert!(listed.iter().any(|n| n == "channel_create"), "{listed:?}");
}

#[tokio::test(flavor = "multi_thread")]
async fn dynamic_tools_are_hidden_unless_flag_is_set() {
    let (hidden, uuid, _guard) = setup(false).await;
    let names: Vec<String> = hidden
        .exposed_tools()
        .await
        .iter()
        .map(|t| t.name.to_string())
        .collect();
    for expected in [
        "describe_perspective",
        "instance_create",
        "instance_query",
        "instance_get",
        "instance_update",
        "instance_add_to_collection",
        "instance_remove",
    ] {
        assert!(names.iter().any(|n| n == expected), "missing {expected}");
    }
    assert!(
        !names
            .iter()
            .any(|n| n.starts_with("channel_") || n.starts_with("message_")),
        "per-class tools leaked into the static surface: {names:?}"
    );

    let refused = hidden
        .dispatch_non_router_tool(
            "channel_create",
            Some(props(&[
                ("perspective_id", json!(uuid.clone())),
                ("name", json!("x")),
            ])),
        )
        .await
        .expect("dispatch returns a tool result, not a protocol error");
    assert_eq!(refused.is_error, Some(true));
    let text = refused
        .content
        .iter()
        .filter_map(|c| c.as_text().map(|t| t.text.clone()))
        .collect::<Vec<_>>()
        .join("\n");
    assert!(text.contains("channel_create") && text.contains("instance_create"));
    assert!(text.contains("dynamicClassTools"));

    // Same perspective, flag on: both surfaces are advertised.
    let shown = Ad4mMcpHandler::new(admin_context(true));
    let names: Vec<String> = shown
        .exposed_tools()
        .await
        .iter()
        .map(|t| t.name.to_string())
        .collect();
    assert!(names.iter().any(|n| n == "channel_create"), "{names:?}");
    assert!(names.iter().any(|n| n == "instance_create"));
}

#[tokio::test(flavor = "multi_thread")]
async fn instance_remove_from_collection_removes_only_the_membership_link() {
    let (handler, uuid, _guard) = setup(false).await;

    let channel = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("general"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let channel = channel["base_uri"].as_str().unwrap().to_string();

    let mut msgs = Vec::new();
    for body in ["kept", "dropped"] {
        let m = parse(
            &handler
                .instance_create(Parameters(InstanceCreateParams {
                    perspective_id: uuid.clone(),
                    class_name: "Message".into(),
                    properties: Some(props(&[("body", json!(body))])),
                    base_uri: None,
                    parent: Some(channel.clone()),
                }))
                .await,
        );
        assert_eq!(m["created"], true, "{m}");
        msgs.push(m["base_uri"].as_str().unwrap().to_string());
    }
    let (kept, dropped) = (msgs[0].clone(), msgs[1].clone());

    let members = |got: &Value| got["messages"].as_array().cloned().unwrap_or_default();
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert_eq!(members(&got).len(), 2, "{got}");

    let removed = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "channel".into(), // case-insensitive class name
                base_uri: channel.clone(),
                collection: "Messages".into(), // case-insensitive collection
                item_uri: dropped.clone(),
            }))
            .await,
    );
    assert_eq!(removed["success"], true, "{removed}");
    assert_eq!(removed["links_removed"], 1, "{removed}");
    assert_eq!(removed["collection"], "messages");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
            }))
            .await,
    );
    assert_eq!(members(&got), vec![json!(kept)], "{got}");

    // Only the membership link went away — the item itself still exists.
    let still_there = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                base_uri: dropped.clone(),
            }))
            .await,
    );
    assert_eq!(still_there["body"], "dropped", "{still_there}");

    // Removing again is a no-op, not an error.
    let again = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                collection: "messages".into(),
                item_uri: dropped.clone(),
            }))
            .await,
    );
    assert_eq!(again["success"], true, "{again}");
    assert_eq!(again["links_removed"], 0, "{again}");

    // Same validation as the add side: unknown / single-valued collections.
    let unknown = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                collection: "members".into(),
                item_uri: kept.clone(),
            }))
            .await,
    );
    assert!(
        unknown["error"]
            .as_str()
            .unwrap()
            .contains("unknown collection"),
        "{unknown}"
    );
    let scalar = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: channel.clone(),
                collection: "name".into(),
                item_uri: kept.clone(),
            }))
            .await,
    );
    assert!(
        scalar["error"]
            .as_str()
            .unwrap()
            .contains("instance_update"),
        "{scalar}"
    );

    // Wrong owner: refuses before touching any link.
    let missing = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: "ad4m://obj/nosuchchannel".into(),
                collection: "messages".into(),
                item_uri: kept.clone(),
            }))
            .await,
    );
    assert!(
        missing["error"]
            .as_str()
            .unwrap()
            .contains("No Channel instance"),
        "{missing}"
    );
}

/// A membership link that does not count must not pass the idempotency
/// check: a forged, uncheckable or flagged member link would otherwise
/// suppress every legitimate add of that item. The counting cut is the
/// same one model reads apply — `proof.valid == Some(true)` — so Invalid,
/// CantCheck and Flagged all fail it.
#[tokio::test(flavor = "multi_thread")]
async fn instance_add_to_collection_writes_when_the_only_membership_does_not_count() {
    use crate::agent::signatures::{anchored_signing_bytes, TestSigner};
    use crate::identity::cache::tests::TestLog;
    use crate::identity::cache::{global_key_map, TrustedLog};
    use crate::identity::verdict::LinkVerdict;
    use crate::types::{ExpressionProof, Link as CoreLink, LinkExpression, LinkStatus};
    use ad4m_identity_core::build::Signer;

    let (handler, uuid, _guard) = setup(false).await;
    let channel = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("room"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    )["base_uri"]
        .as_str()
        .unwrap()
        .to_string();
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let data_for = |target: &str| {
        CoreLink {
            source: channel.clone(),
            predicate: Some("ad4m://has_child".to_string()),
            target: target.to_string(),
        }
        .normalize()
    };
    let store = |link: &LinkExpression| {
        let mut link = link.clone();
        link.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&link).unwrap();
    };
    let verdict_of = |target: &str| {
        perspective
            .sparql_store
            .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
            .unwrap()
            .into_iter()
            .find(|l| l.data.target == target)
            .and_then(|l| l.verdict)
    };

    // Invalid: a real signature over the membership, then corrupted.
    let invalid_item = "flux://item/invalid".to_string();
    let mut forged: LinkExpression = TestSigner::generate().sign(data_for(&invalid_item)).into();
    forged.proof.signature = "ab".repeat(64);
    store(&forged);
    assert!(
        matches!(verdict_of(&invalid_item), Some(LinkVerdict::Invalid(_))),
        "premise: the membership must be invalid, got {:?}",
        verdict_of(&invalid_item)
    );

    // CantCheck: genuinely signed and anchored, by a key the key map has
    // no answer for.
    let cant_check_item = "flux://item/cantcheck".to_string();
    let uncheckable: LinkExpression = TestSigner::generate()
        .sign_anchored(data_for(&cant_check_item), 0)
        .into();
    store(&uncheckable);
    assert_eq!(
        verdict_of(&cant_check_item),
        Some(LinkVerdict::CantCheck),
        "premise: the membership must be uncheckable"
    );

    // Flagged: the signer's log revoked its key after the link's anchor,
    // and no stored order says the link arrived first.
    let mut log = TestLog::new(61);
    log.revoke_d1();
    let chain = log.chain();
    let map = global_key_map();
    map.publish(
        &log.scid(),
        TrustedLog {
            state: chain.state().clone(),
            trusted: chain.head().seq,
        },
    );
    let flagged_item = "flux://item/flagged".to_string();
    let data = data_for(&flagged_item);
    let timestamp = chrono::Utc::now().to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
    let key = log.device.key();
    let bytes = anchored_signing_bytes(&data, &timestamp, 0).unwrap();
    store(&LinkExpression {
        author: format!("did:key:{key}"),
        timestamp,
        data,
        proof: ExpressionProof {
            key: format!("did:key:{key}#{key}"),
            signature: hex::encode(log.device.sign(&bytes)),
            anchor: Some(0),
        },
        status: Some(LinkStatus::Shared),
    });
    assert_eq!(
        verdict_of(&flagged_item),
        Some(LinkVerdict::Flagged),
        "premise: the membership must be flagged"
    );

    for item in [&invalid_item, &cant_check_item, &flagged_item] {
        let add = parse(
            &handler
                .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                    perspective_id: uuid.clone(),
                    class_name: "Channel".into(),
                    base_uri: channel.clone(),
                    collection: "messages".into(),
                    item_uri: item.clone(),
                }))
                .await,
        );
        assert_eq!(add["success"], true, "{add}");
        assert_eq!(
            add["links_added"], 1,
            "a membership that does not count must not suppress the add: {add}"
        );
    }

    // Control: with a counting membership already stored, the add is the
    // documented no-op.
    let control_item = "flux://item/control".to_string();
    for expected in [1, 0] {
        let add = parse(
            &handler
                .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                    perspective_id: uuid.clone(),
                    class_name: "Channel".into(),
                    base_uri: channel.clone(),
                    collection: "messages".into(),
                    item_uri: control_item.clone(),
                }))
                .await,
        );
        assert_eq!(add["links_added"], expected, "{add}");
    }
    map.forget(&log.scid());
}

#[tokio::test(flavor = "multi_thread")]
async fn add_child_and_get_children_are_class_agnostic() {
    let (handler, uuid, _guard) = setup(false).await;

    // Bare-string parent and a URI child: the parent is wrapped as a literal.
    let first = parse(
        &handler
            .add_child(Parameters(AddChildParams {
                perspective_id: uuid.clone(),
                parent: "my-room".into(),
                child: "ad4m://obj/one".into(),
            }))
            .await,
    );
    assert_eq!(first["success"], true, "{first}");
    assert_eq!(first["child"], "ad4m://obj/one");
    let wrapped_parent = first["parent"].as_str().unwrap().to_string();
    assert!(
        wrapped_parent.starts_with("literal:"),
        "bare parent must be literal-wrapped, got {wrapped_parent}"
    );

    // Bare-string child gets wrapped too.
    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
    let second = parse(
        &handler
            .add_child(Parameters(AddChildParams {
                perspective_id: uuid.clone(),
                parent: "my-room".into(),
                child: "second-thing".into(),
            }))
            .await,
    );
    assert_eq!(second["success"], true, "{second}");
    let second_child = second["child"].as_str().unwrap().to_string();
    assert!(second_child.starts_with("literal:"), "{second_child}");

    let listed = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: "my-room".into(),
                limit: None,
            }))
            .await,
    );
    assert_eq!(listed["parent"], wrapped_parent, "{listed}");
    assert_eq!(listed["count"], 2, "{listed}");
    assert_eq!(listed["total_count"], 2);
    let children = listed["children"].as_array().unwrap();
    assert_eq!(
        children[0]["id"], "ad4m://obj/one",
        "oldest first: {listed}"
    );
    assert_eq!(children[1]["id"], second_child);
    assert!(
        children[0]["timestamp"].as_str().unwrap() <= children[1]["timestamp"].as_str().unwrap()
    );
    assert!(children[0]["author"].as_str().unwrap().starts_with("did:"));

    // limit keeps the most recent N but still reports the full count.
    let last = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: "my-room".into(),
                limit: Some(1),
            }))
            .await,
    );
    assert_eq!(last["count"], 1, "{last}");
    assert_eq!(last["total_count"], 2);
    assert_eq!(last["children"][0]["id"], second_child);

    // The already-wrapped form addresses the same node.
    let via_uri = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: wrapped_parent.clone(),
                limit: None,
            }))
            .await,
    );
    assert_eq!(via_uri["count"], 2, "{via_uri}");

    // Unknown parent: empty, not an error.
    let none = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: "nobody-home".into(),
                limit: None,
            }))
            .await,
    );
    assert_eq!(none["count"], 0, "{none}");
    assert_eq!(none["children"], json!([]));

    // Interop with the class-aware side: an instance created with `parent`
    // shows up in the raw children listing of that parent.
    let channel = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("interop"))])),
                base_uri: None,
                parent: Some("ad4m://self".into()),
            }))
            .await,
    );
    let channel = channel["base_uri"].as_str().unwrap().to_string();
    let root = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: "ad4m://self".into(),
                limit: None,
            }))
            .await,
    );
    assert_eq!(root["parent"], "ad4m://self");
    assert!(
        root["children"]
            .as_array()
            .unwrap()
            .iter()
            .any(|c| c["id"] == channel),
        "{root}"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn instance_transcript_reads_children_chronologically() {
    let (handler, uuid, _guard) =
        setup_with(&[("Channel", CHANNEL_SDNA), ("Block", BLOCK_SDNA)], false).await;
    let channel = "ad4m://test/channel-chrono";
    for text in ["first words", "second words", "third words"] {
        create_under(
            &handler,
            &uuid,
            "Block",
            props(&[("title", json!("t")), ("text", json!(text))]),
            channel,
        )
        .await;
    }

    let all = handler
        .instance_transcript(Parameters(transcript(&uuid, channel)))
        .await;
    assert!(!all.starts_with("(showing"), "{all}");
    let pos = |needle: &str| {
        all.find(needle)
            .unwrap_or_else(|| panic!("{needle} missing in:\n{all}"))
    };
    assert!(pos("first words") < pos("second words") && pos("second words") < pos("third words"));
    assert!(all.contains("(did:key:"), "author DID per entry: {all}");
    assert_eq!(all.matches("):\n").count(), 3, "{all}");

    let last_two = handler
        .instance_transcript(Parameters(InstanceTranscriptParams {
            limit: Some(2),
            ..transcript(&uuid, channel)
        }))
        .await;
    assert!(
        last_two.starts_with(&format!(
            "(showing last 2 of 3 TextContent instances under {channel})"
        )),
        "{last_two}"
    );
    assert!(!last_two.contains("first words"), "{last_two}");
    assert!(last_two.find("second words").unwrap() < last_two.find("third words").unwrap());

    let blank = parse(
        &handler
            .instance_transcript(Parameters(transcript(&uuid, "  ")))
            .await,
    );
    assert!(
        blank["error"].as_str().unwrap_or("").contains("parent"),
        "{blank}"
    );

    let empty = handler
        .instance_transcript(Parameters(transcript(&uuid, "ad4m://obj/emptyroom")))
        .await;
    assert_eq!(
        empty,
        "(no TextContent instances under ad4m://obj/emptyroom)"
    );
}

#[test]
fn legacy_literal_uris_are_normalised_to_the_single_colon_form() {
    // `literal://string:x` is not a parseable IRI — `string:x` reads as
    // host:port with a non-numeric port — so oxigraph rejects
    // `<literal://string:x>` and any query that inlines it fails outright.
    assert_eq!(
        normalize_legacy_literal("literal://string:Alice"),
        "literal:string:Alice"
    );
    assert_eq!(
        link_target("literal://string:Alice"),
        "literal:string:Alice"
    );
    // Non-legacy spellings are untouched.
    assert_eq!(
        normalize_legacy_literal("literal:string:Alice"),
        "literal:string:Alice"
    );
    assert_eq!(normalize_legacy_literal("ad4m://obj/abc"), "ad4m://obj/abc");
    assert_eq!(normalize_legacy_literal("did:key:z6Mk"), "did:key:z6Mk");
    // `literal://` with no `<kind>:` body is not the legacy form.
    assert_eq!(normalize_legacy_literal("literal://"), "literal://");
}

#[test]
fn instance_uri_normalises_legacy_ids_and_rejects_prose() {
    assert_eq!(
        instance_uri("base_uri", " literal://string:my-channel ").unwrap(),
        "literal:string:my-channel"
    );
    assert_eq!(
        instance_uri("base_uri", "ad4m://obj/abc").unwrap(),
        "ad4m://obj/abc"
    );
    let err = instance_uri("base_uri", "Note: buy milk").unwrap_err();
    assert!(
        parse(&err)["error"]
            .as_str()
            .unwrap()
            .contains("not a usable base_uri"),
        "{err}"
    );
}

/// The legacy `literal://…` spelling — which `add_link`'s tool description
/// used to advertise — must not reach the SPARQL builder. An instance
/// created under it is readable and queryable through both spellings, and
/// prose in an identity position gets a named error instead of a SPARQL
/// parse failure surfacing as "Error querying …".
#[tokio::test(flavor = "multi_thread")]
async fn legacy_literal_ids_round_trip_through_the_instance_tools() {
    let (handler, uuid, _guard) = setup(false).await;

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("General"))])),
                base_uri: Some("literal://string:my-channel".into()),
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    assert_eq!(
        created["base_uri"], "literal:string:my-channel",
        "{created}"
    );

    // Both spellings resolve to the same node.
    for spelling in ["literal://string:my-channel", "literal:string:my-channel"] {
        let got = parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    class_name: "Channel".into(),
                    base_uri: spelling.into(),
                }))
                .await,
        );
        assert_eq!(got["name"], "General", "{spelling}: {got}");
    }

    // A message under that channel, read back with the legacy parent
    // spelling — the "read a channel" recipe.
    let msg = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                properties: Some(props(&[("body", json!("Hi"))])),
                base_uri: None,
                parent: Some("literal://string:my-channel".into()),
            }))
            .await,
    );
    assert_eq!(msg["created"], true, "{msg}");

    let listed = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Message".into(),
                filter: None,
                parent: Some("literal://string:my-channel".into()),
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(listed["count"], 1, "{listed}");

    // Prose in an identity position is named, not passed to SPARQL.
    let bad = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: "Note: buy milk".into(),
            }))
            .await,
    );
    assert!(
        bad["error"]
            .as_str()
            .unwrap()
            .contains("not a usable base_uri"),
        "{bad}"
    );
}

/// A class whose collection property declares a *custom* `resolveLanguage`
/// (an expression-language address, not "literal"): every member is stored
/// as the `expression_create` URL that language returns, never as the value
/// the caller passed.
const ALBUM_SDNA: &str = r#"{
  "target_class": "flux://Album",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://Album"}
  ],
  "properties": [
    {"path":"flux://album_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://album_title","target":"value"}]},
    {"path":"flux://album_photo","name":"photos","collection":true,"writable":true,
     "resolve_language":"QmPhotoLanguageAddress",
     "adder":[{"action":"addLink","source":"this","predicate":"flux://album_photo","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"flux://album_photo","target":"value"}]}
  ]
}"#;

/// `instance_remove_from_collection` used to answer `{"success": true,
/// "links_removed": 0}` for a collection whose property has a custom
/// `resolveLanguage` — the stored target is an expression address, so no
/// value-based match can ever hit, and the tool silently contradicted its
/// own "Undo with instance_remove_from_collection" promise. It now says
/// what the members actually are.
#[tokio::test(flavor = "multi_thread")]
async fn removing_from_a_custom_resolve_language_collection_is_not_a_silent_no_op() {
    let (handler, uuid, _guard) = setup_with(&[("Album", ALBUM_SDNA)], false).await;

    let album = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Album".into(),
                properties: Some(props(&[("title", json!("Holodeck run 3"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(album["created"], true, "{album}");
    let album_uri = album["base_uri"].as_str().unwrap().to_string();

    // Stand in for what `expression_create` on the custom language stores:
    // an address that has nothing to do with the value passed to
    // instance_add_to_collection.
    let stored = "QmPhotoLanguageAddress://QmPhotoExpressionHash";
    let added = parse(
        &handler
            .add_link(Parameters(crate::mcp::tools::perspectives::AddLinkParams {
                perspective_id: uuid.clone(),
                source: album_uri.clone(),
                predicate: "flux://album_photo".into(),
                target: stored.into(),
            }))
            .await,
    );
    assert_eq!(added["success"], true, "{added}");

    let removed = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Album".into(),
                base_uri: album_uri.clone(),
                collection: "photos".into(),
                item_uri: "ad4m://obj/thephotoitself".into(),
            }))
            .await,
    );
    let err = removed["error"]
        .as_str()
        .unwrap_or_else(|| panic!("expected an error, got: {removed}"));
    assert!(err.contains("QmPhotoLanguageAddress"), "{err}");
    assert!(err.contains(stored), "{err}");
    assert!(err.contains("instance_get"), "{err}");

    // Passing the address instance_get actually lists does remove it.
    let ok = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Album".into(),
                base_uri: album_uri,
                collection: "photos".into(),
                item_uri: stored.into(),
            }))
            .await,
    );
    assert_eq!(ok["success"], true, "{ok}");
    assert_eq!(ok["links_removed"], 1, "{ok}");
}

/// An explicit `limit` above `MAX_QUERY_LIMIT` is clamped: `instance_query`
/// returns at most `MAX_QUERY_LIMIT` instances, while `total_count` keeps
/// reporting the true number of matches so the caller can page through the
/// rest. A limit under the cap is passed through untouched.
#[tokio::test(flavor = "multi_thread")]
async fn instance_query_clamps_an_oversized_limit_without_hiding_the_total() {
    let (handler, uuid, _guard) = setup(false).await;

    // Enough Channels that the cap actually bites. The create path has its
    // own tests; here the instances are staged in one batch so the fixture
    // stays cheap.
    let total = MAX_QUERY_LIMIT + 7;
    let (mut perspective, agent_context) = handler
        .get_writable_perspective(&uuid)
        .await
        .expect("writable fixture perspective");
    let batch_id = perspective.create_batch().await;
    for i in 0..total {
        perspective
            .create_subject_raw(
                subject_class("Channel"),
                format!("ad4m://obj/clamp-{i}"),
                Some(json!({ "name": format!("channel-{i}") })),
                Some(batch_id.clone()),
                &agent_context,
            )
            .await
            .unwrap_or_else(|e| panic!("staging channel {i}: {e:#}"));
    }
    perspective
        .commit_batch(batch_id, &agent_context)
        .await
        .expect("commit fixture channels");

    let query = |limit: Option<usize>| {
        let handler = &handler;
        let uuid = uuid.clone();
        async move {
            parse(
                &handler
                    .instance_query(Parameters(InstanceQueryParams {
                        include_unverified: None,
                        perspective_id: uuid,
                        class_name: "Channel".into(),
                        filter: None,
                        parent: None,
                        limit,
                        offset: None,
                    }))
                    .await,
            )
        }
    };

    let clamped = query(Some(MAX_QUERY_LIMIT * 2)).await;
    assert_eq!(
        clamped["count"].as_u64().unwrap(),
        MAX_QUERY_LIMIT as u64,
        "an oversized limit must be clamped to MAX_QUERY_LIMIT: {clamped}"
    );
    assert_eq!(
        clamped["instances"].as_array().unwrap().len(),
        MAX_QUERY_LIMIT,
        "count must match the instances actually returned"
    );
    assert_eq!(
        clamped["total_count"].as_u64().unwrap(),
        total as u64,
        "total_count must still report every match: {clamped}"
    );

    // A limit below the cap is honoured as given, so the clamp is a ceiling
    // and not a fixed page size.
    let small = query(Some(3)).await;
    assert_eq!(small["count"].as_u64().unwrap(), 3, "{small}");
    assert_eq!(small["total_count"].as_u64().unwrap(), total as u64);

    // The default (no limit) is DEFAULT_QUERY_LIMIT, also below the total.
    let defaulted = query(None).await;
    assert_eq!(
        defaulted["count"].as_u64().unwrap(),
        DEFAULT_QUERY_LIMIT as u64,
        "{defaulted}"
    );
    assert_eq!(defaulted["total_count"].as_u64().unwrap(), total as u64);
}

// ============================================================================
// #981 — a staged-subject write failure must leave nothing behind
// ============================================================================
//
// `instance_create`/`instance_update`/`instance_add_to_collection` stage
// their writes in a batch and call `discard_batch` on every pre-commit error
// path — asserted only by reading the code until now. `PerspectiveInstance`'s
// `fail_next_add_link` (test-only, #981) forces the Nth `add_link_expression`
// call to fail so these tests exercise the real discard path instead of
// trusting it.

/// `instance_create`'s two discard_batch call sites are create_subject
/// failing outright, and a collection-link failing after the subject is
/// already staged (create.rs). This hits the second one: Channel's
/// create_subject issues exactly three `add_link_expression` calls for this
/// input — the two constructor actions (`flux://entry_type`, `http://www.w3.org/1999/02/22-rdf-syntax-ns#type`)
/// plus one `SetSingleTarget` for `name` — so letting three through and
/// failing the fourth fails the first collection-link add, after the subject
/// itself has already landed in the batch's diff.
#[tokio::test(flavor = "multi_thread")]
async fn create_failing_after_the_subject_is_staged_leaves_no_instance() {
    let (handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).expect("perspective");
    perspective.fail_next_add_link(3);

    let result = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[
                    ("name", json!("General")),
                    ("messages", json!(["ad4m://obj/somemessage"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert!(
        result["error"].is_string(),
        "the induced fault must surface as an error, not a false success: {result}"
    );

    let found = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(
        found["total_count"], 0,
        "a batch that failed after staging the subject must leave no instance behind: {found}"
    );
}

/// `instance_update` has one discard_batch call site. `update_subject`'s
/// `SetSingleTarget` for a changed scalar removes the old link (no
/// `add_link_expression` call — removal is a different code path) then adds
/// the new one, so failing the very first `add_link_expression` call fails
/// that single write.
#[tokio::test(flavor = "multi_thread")]
async fn update_failing_mid_batch_leaves_the_old_value_in_place() {
    let (handler, uuid, _guard) = setup(false).await;

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("Original"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let base_uri = created["base_uri"].as_str().unwrap().to_string();

    let perspective = crate::perspectives::get_perspective(&uuid).expect("perspective");
    perspective.fail_next_add_link(0);

    let updated = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: base_uri.clone(),
                properties: props(&[("name", json!("Renamed"))]),
            }))
            .await,
    );
    assert!(updated["error"].is_string(), "{updated}");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri,
            }))
            .await,
    );
    assert_eq!(
        got["name"], "Original",
        "a failed update must not leave a partially-applied value: {got}"
    );
}

/// `instance_add_to_collection` writes exactly one link — the membership
/// link itself — so failing the first `add_link_expression` call fails the
/// whole operation before anything lands.
#[tokio::test(flavor = "multi_thread")]
async fn add_to_collection_failing_leaves_the_collection_unchanged() {
    let (handler, uuid, _guard) = setup(false).await;

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("General"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let base_uri = created["base_uri"].as_str().unwrap().to_string();

    let perspective = crate::perspectives::get_perspective(&uuid).expect("perspective");
    perspective.fail_next_add_link(0);

    let added = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: base_uri.clone(),
                collection: "messages".into(),
                item_uri: "ad4m://obj/somemessage".into(),
            }))
            .await,
    );
    assert!(added["error"].is_string(), "{added}");

    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri,
            }))
            .await,
    );
    let messages = got["messages"].as_array();
    assert!(
        messages.is_none_or(|m| m.is_empty()),
        "a failed add_to_collection must not leave the item linked: {got}"
    );
}

/// Abstract (#1435): anything with `body` and `replies`, on predicates no
/// concrete class here reads, so a write through it that is not dispatched
/// lands where it can be seen.
const READABLE_SDNA: &str = r#"{
  "target_class": "flux://Readable",
  "abstract": true,
  "properties": [
    {"path":"flux://text","name":"body","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://text","target":"value"}]},
    {"path":"flux://reply","name":"replies","collection":true,"writable":true,
     "adder":[{"action":"addLink","source":"this","predicate":"flux://reply","target":"value"}]}
  ]
}"#;

/// Concrete, conforms to Readable with predicates of its own.
const THREAD_SDNA: &str = r#"{
  "target_class": "flux://Thread",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://Thread"}
  ],
  "destructor_actions": [
    {"action":"removeLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://Thread"}
  ],
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"type","has_value":"flux://Thread","min_count":1,"max_count":1},
    {"path":"flux://thread_body","name":"body","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://thread_body","target":"value"}]},
    {"path":"flux://thread_reply","name":"replies","collection":true,"writable":true,
     "adder":[{"action":"addLink","source":"this","predicate":"flux://thread_reply","target":"value"}]}
  ]
}"#;

/// Through an abstract class, `instance_update` and `instance_remove` go to
/// the record's own class (the dispatch itself is tested on the
/// perspective). Collection membership and the generated write tools, which
/// write at one class's predicates, are refused; its generated tools are
/// its reads.
#[tokio::test(flavor = "multi_thread")]
async fn writes_through_an_abstract_class() {
    let (handler, uuid, _guard) = setup_with(
        &[("Thread", THREAD_SDNA), ("Readable", READABLE_SDNA)],
        true,
    )
    .await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Thread".into(),
                properties: Some(props(&[("body", json!("hello"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let thread = created["base_uri"].as_str().unwrap().to_string();
    let get = || async {
        parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    class_name: "Thread".into(),
                    base_uri: thread.clone(),
                }))
                .await,
        )
    };

    let names: Vec<String> = handler
        .exposed_tools()
        .await
        .iter()
        .map(|t| t.name.to_string())
        .collect();
    assert!(
        names.iter().any(|n| n == "readable_get_replies"),
        "{names:?}"
    );
    for write in ["readable_create", "readable_delete", "readable_set_body"] {
        assert!(!names.iter().any(|n| n == write), "{write}: {names:?}");
    }
    let refused = handler
        .dispatch_non_router_tool(
            "readable_set_body",
            Some(props(&[
                ("perspective_id", json!(uuid.clone())),
                ("expression_address", json!(thread.clone())),
                ("value", json!("edited")),
            ])),
        )
        .await
        .expect("a tool result");
    let text = refused
        .content
        .iter()
        .filter_map(|c| c.as_text().map(|t| t.text.clone()))
        .collect::<String>();
    assert!(text.contains("generated tools only read"), "{text}");
    let added = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Readable".into(),
                base_uri: thread.clone(),
                collection: "replies".into(),
                item_uri: "ad4m://obj/reply".into(),
            }))
            .await,
    );
    assert!(
        added["error"]
            .as_str()
            .unwrap_or("")
            .contains("collection membership is written through the record's own class"),
        "{added}"
    );

    let update = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Readable".into(),
                base_uri: thread.clone(),
                properties: props(&[("body", json!("edited"))]),
            }))
            .await,
    );
    assert_eq!(update["success"], true, "{update}");
    assert_eq!(get().await["body"], "edited");
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    for predicate in ["flux://text", "flux://reply"] {
        assert!(perspective
            .get_links(&LinkQuery {
                source: Some(thread.clone()),
                predicate: Some(predicate.into()),
                ..Default::default()
            })
            .await
            .unwrap()
            .is_empty());
    }

    let removed = parse(
        &handler
            .instance_remove(Parameters(InstanceRemoveParams {
                perspective_id: uuid.clone(),
                class_name: "Readable".into(),
                base_uri: thread.clone(),
            }))
            .await,
    );
    assert_eq!(removed["success"], true, "{removed}");
    let gone = get().await;
    assert!(
        gone["error"]
            .as_str()
            .unwrap_or("")
            .contains("No Thread instance"),
        "{gone}"
    );
}

// ── Reading through TextContent (#1446) ─────────────────────────────────────

/// A class that aliases a property of another name to TextContent's `text`,
/// and has an identity property that is not the text.
const ALIASED_NOTE_SDNA: &str = r#"{
  "target_class": "app://Note",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"app://kind","target":"app://note"}
  ],
  "properties": [
    {"path":"app://kind","name":"kind","has_value":"app://note","min_count":1,"max_count":1},
    {"path":"app://title","name":"title","datatype":"xsd:string","max_count":1,"identity":true,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"app://title","target":"value"}]},
    {"path":"app://content","name":"content","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "resolve_language":"literal","alias":{"TextContent":"text"},
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"app://content","target":"value"}]}
  ]
}"#;

/// A We-shaped block, with its own `text` and an identity property that is
/// not the text.
const BLOCK_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://title","name":"title","datatype":"xsd:string","max_count":1,"identity":true,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://title","target":"value"}]},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]}
  ]
}"#;

async fn create_under(
    handler: &Ad4mMcpHandler,
    uuid: &str,
    class_name: &str,
    properties: Map<String, Value>,
    parent: &str,
) -> String {
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.to_string(),
                class_name: class_name.into(),
                properties: Some(properties),
                base_uri: None,
                parent: Some(parent.to_string()),
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    // Distinct reifier timestamps so the chronological order is defined.
    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
    created["base_uri"].as_str().unwrap().to_string()
}

fn transcript(uuid: &str, parent: &str) -> InstanceTranscriptParams {
    InstanceTranscriptParams {
        perspective_id: uuid.to_string(),
        parent: parent.to_string(),
        limit: None,
    }
}

/// A transcript is a model query on TextContent: a class's aliased `content`
/// and a We block's `text`, in one chronology, each text as stored (HTML
/// here) — never the identity property (`title`) of either.
#[tokio::test(flavor = "multi_thread")]
async fn a_transcript_reads_through_text_content() {
    let (handler, uuid, _guard) = setup_with(
        &[
            ("Channel", CHANNEL_SDNA),
            ("Note", ALIASED_NOTE_SDNA),
            ("Block", BLOCK_SDNA),
        ],
        false,
    )
    .await;
    let channel = "ad4m://test/channel-tc";
    create_under(
        &handler,
        &uuid,
        "Note",
        props(&[
            ("title", json!("a note")),
            (
                "content",
                json!(r#"<p>Hey <span class="mention" data-id="did:key:zData">@data</span>, look &amp; see</p>"#),
            ),
        ]),
        channel,
    )
    .await;
    create_under(
        &handler,
        &uuid,
        "Block",
        props(&[
            ("title", json!("notes")),
            ("text", json!("<ul><li>one</li><li>two</li></ul>")),
        ]),
        channel,
    )
    .await;

    let all = handler
        .instance_transcript(Parameters(transcript(&uuid, channel)))
        .await;
    let hey = all
        .find(r#"<p>Hey <span class="mention" data-id="did:key:zData">@data</span>, look &amp; see</p>"#)
        .unwrap_or_else(|| panic!("the note's text, as stored:\n{all}"));
    let list = all
        .find("<ul><li>one</li><li>two</li></ul>")
        .unwrap_or_else(|| panic!("the block's text, as stored:\n{all}"));
    assert!(hey < list, "oldest first:\n{all}");

    assert!(
        !all.contains("a note") && !all.contains("notes"),
        "the text, not the identity property:\n{all}"
    );
}

/// The transcript is TextContent's answer and nothing else: a `Message` whose
/// `body` is not aliased to `text` does not conform, so it is not shown next
/// to a block that does, under the same parent.
#[tokio::test(flavor = "multi_thread")]
async fn a_transcript_has_only_what_conforms_to_text_content() {
    let (handler, uuid, _guard) = setup_with(
        &[
            ("Channel", CHANNEL_SDNA),
            ("Message", MESSAGE_SDNA),
            ("Block", BLOCK_SDNA),
        ],
        false,
    )
    .await;
    let channel = "ad4m://test/channel-plain";
    create_under(
        &handler,
        &uuid,
        "Message",
        props(&[("body", json!("<p>plain body</p>"))]),
        channel,
    )
    .await;
    create_under(
        &handler,
        &uuid,
        "Block",
        props(&[("title", json!("b")), ("text", json!("<p>block text</p>"))]),
        channel,
    )
    .await;
    let all = handler
        .instance_transcript(Parameters(transcript(&uuid, channel)))
        .await;
    assert!(all.contains("<p>block text</p>"), "{all}");
    assert!(!all.contains("plain body"), "{all}");
    assert_eq!(all.matches("):\n").count(), 1, "{all}");
}

/// A store error while `instance_update` asks whether the class is abstract
/// is returned. Read as "not abstract", the update would go on.
#[tokio::test(flavor = "multi_thread")]
async fn instance_update_returns_the_store_error_of_the_abstract_check() {
    let (handler, uuid, _guard) = setup_with(
        &[("Thread", THREAD_SDNA), ("Readable", READABLE_SDNA)],
        true,
    )
    .await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Thread".into(),
                properties: Some(props(&[("body", json!("hello"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let thread = created["base_uri"].as_str().unwrap().to_string();

    crate::perspectives::perspective_instance::fail_next_index(&uuid);
    let update = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Readable".into(),
                base_uri: thread.clone(),
                properties: props(&[("body", json!("edited"))]),
            }))
            .await,
    );
    assert!(
        update["error"]
            .as_str()
            .unwrap_or("")
            .contains("injected store error"),
        "{update}"
    );
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Thread".into(),
                base_uri: thread,
            }))
            .await,
    );
    assert_eq!(got["body"], "hello", "{got}");
}

/// A class whose `body` setter invokes a language interaction: any write
/// that touches it can make an interaction.
const INTERACT_NOTE_SDNA: &str = r#"{
  "target_class": "flux://InteractNote",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://InteractNote"}
  ],
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"type","has_value":"flux://InteractNote","min_count":1,"max_count":1},
    {"path":"flux://note_body","name":"body","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"interact","source":"this","predicate":"update","target":"{}"}]}
  ]
}"#;

/// An `instance_*` write whose class can invoke a language interaction needs
/// the caller's `expression:update` capability — the rule the `perspective.mutate`
/// RPC applies — asked of the session the MCP session holds, before anything
/// is written. A class without one writes under `perspective:UPDATE` alone.
#[tokio::test(flavor = "multi_thread")]
async fn an_instance_write_needs_expression_update_when_the_class_interacts() {
    use crate::agent::capabilities::{
        perspective_update_capability, Capability, EXPRESSION_UPDATE_CAPABILITY, WILD_CARD,
    };
    use crate::agent::session::{Principal, Session};
    let (_admin, uuid, _guard) = setup_with(&[("InteractNote", INTERACT_NOTE_SDNA)], true).await;
    let caller = |caps: Vec<Capability>| {
        handler_holding(
            Session::for_test(Principal::Agent(crate::agent::AgentContext::main_agent()))
                .with_caps(caps),
        )
    };
    let update = |perspective_id: String| {
        Parameters(InstanceUpdateParams {
            perspective_id,
            class_name: "InteractNote".into(),
            base_uri: "flux://note-1".into(),
            properties: props(&[("body", json!("edited"))]),
        })
    };
    let create = |perspective_id: String| {
        Parameters(InstanceCreateParams {
            perspective_id,
            class_name: "InteractNote".into(),
            properties: Some(props(&[("body", json!("new"))])),
            base_uri: None,
            parent: None,
        })
    };

    // `perspective:UPDATE` alone is not enough.
    let write_only = caller(vec![perspective_update_capability(vec![WILD_CARD.into()])]);
    let refused_update = parse(&write_only.instance_update(update(uuid.clone())).await);
    assert_eq!(refused_update["status"], 403, "{refused_update}");
    assert!(
        refused_update["error"]
            .as_str()
            .unwrap_or_default()
            .contains("expression:update"),
        "{refused_update}"
    );
    let refused_create = parse(&write_only.instance_create(create(uuid.clone())).await);
    assert_eq!(refused_create["status"], 403, "{refused_create}");
    assert!(
        refused_create["error"]
            .as_str()
            .unwrap_or_default()
            .contains("expression:update"),
        "{refused_create}"
    );

    // With the capability the call is admitted; the refusal to go on is the
    // missing record, not the capability.
    let admitted = caller(vec![
        perspective_update_capability(vec![WILD_CARD.into()]),
        EXPRESSION_UPDATE_CAPABILITY.clone(),
    ]);
    let answer = parse(&admitted.instance_update(update(uuid.clone())).await);
    assert_ne!(
        answer["status"].as_i64().unwrap_or_default(),
        403,
        "{answer}"
    );
    assert!(
        !answer["error"]
            .as_str()
            .unwrap_or_default()
            .contains("expression:update"),
        "{answer}"
    );
}

/// A WE-like text block whose text property and `we://mention` relation
/// carry other names, aliased to TextContent's `text` and Mentioning's
/// `mentions`. (WE's own `TextBlock`, [`WE_TEXT_BLOCK_SDNA`], names them
/// `text` and `mentions` and conforms to both by name.)
const ALIASED_WE_BLOCK_SDNA: &str = r#"{
  "target_class": "we://TextBlock",
  "properties": [
    {"path":"we://flag","name":"flag","has_value":"we://text_block","min_count":1,"max_count":1},
    {"path":"we://text","name":"body","datatype":"xsd:string","max_count":1,"alias":{"TextContent":"text"}},
    {"path":"we://mention","name":"mentionedAgents","node_kind":"IRI","relation_kind":"hasMany","collection":true,"alias":{"Mentioning":"mentions"}}
  ]
}"#;

/// WE's mention predicate, in the fixtures only: the executor knows no app's
/// predicate, it reads whatever a class names or aliases `mentions`.
const WE_MENTION: &str = "we://mention";

/// [`ALIASED_NOTE_SDNA`] with a relation of another name, `cc`, aliased to
/// Mentioning's `mentions`.
const MENTION_NOTE_SDNA: &str = r#"{
  "target_class": "app://Note",
  "properties": [
    {"path":"app://kind","name":"kind","has_value":"app://note","min_count":1,"max_count":1},
    {"path":"app://content","name":"content","datatype":"xsd:string","min_count":1,"max_count":1,"alias":{"TextContent":"text"}},
    {"path":"app://cc","name":"cc","node_kind":"IRI","relation_kind":"hasMany","collection":true,"alias":{"Mentioning":"mentions"}}
  ]
}"#;

/// A chat line with `text` and no mention relation: TextContent, not
/// Mentioning.
const TEXT_ONLY_CHAT_SDNA: &str = r#"{
  "target_class": "app://Chat",
  "properties": [
    {"path":"app://chat_kind","name":"kind","has_value":"app://chat","min_count":1,"max_count":1},
    {"path":"app://chat_text","name":"text","datatype":"xsd:string","max_count":1}
  ]
}"#;

/// The links of a [`TEXT_ONLY_CHAT_SDNA`] line `id` with `text`, by `signer`
/// at `minutes`.
fn text_only_chat(
    signer: &crate::agent::signatures::TestSigner,
    id: &str,
    text: &str,
    minutes: i64,
) -> Vec<crate::types::LinkExpression> {
    vec![
        signed_link(signer, id, "app://chat_kind", "app://chat", minutes),
        signed_link(signer, id, "app://chat_text", &as_text(text), minutes),
    ]
}

/// `literal:string:` with `text` encoded, as a string property is stored.
fn as_text(text: &str) -> String {
    format!("literal:string:{}", urlencoding::encode(text))
}

/// The links of a WE text block `id` with `text`, by `signer` at `minutes`.
fn we_block(
    signer: &crate::agent::signatures::TestSigner,
    id: &str,
    text: &str,
    minutes: i64,
) -> Vec<crate::types::LinkExpression> {
    vec![
        signed_link(signer, id, "we://flag", "we://text_block", minutes),
        signed_link(signer, id, "we://text", &as_text(text), minutes),
    ]
}

/// The links of a [`MENTION_NOTE_SDNA`] note `id` with `text`, by `signer`
/// at `minutes`: another class, whose `mentions` is `app://cc`.
fn app_note(
    signer: &crate::agent::signatures::TestSigner,
    id: &str,
    text: &str,
    minutes: i64,
) -> Vec<crate::types::LinkExpression> {
    vec![
        signed_link(signer, id, "app://kind", "app://note", minutes),
        signed_link(signer, id, "app://content", &as_text(text), minutes),
    ]
}

/// The aliased WE-like block, the note with `cc` and the text-only chat line.
const MENTION_CLASSES: &[(&str, &str)] = &[
    ("TextBlock", ALIASED_WE_BLOCK_SDNA),
    ("Note", MENTION_NOTE_SDNA),
    ("Chat", TEXT_ONLY_CHAT_SDNA),
];

/// WE's own `CollectionBlock` and `TextBlock`.
const WE_CLASSES: &[(&str, &str)] = &[
    ("CollectionBlock", WE_COLLECTION_BLOCK_SDNA),
    ("TextBlock", WE_TEXT_BLOCK_SDNA),
];

/// The rows of the waker's two mention queries for `did` and `names`, in the
/// order each gives them.
struct MentionRows {
    /// The mention query's, over Mentioning.
    mentions: Vec<serde_json::Value>,
    /// The text query's, over TextContent.
    text: Vec<serde_json::Value>,
}

impl MentionRows {
    /// The records the waker's subscription finds: the mention query's, then
    /// the text query's that the mention query does not hold, as the waker
    /// reads them when both open (before its whole-word check on the text).
    fn ids(&self) -> Vec<String> {
        let mut found = ids_of(&self.mentions);
        for id in ids_of(&self.text) {
            if !found.contains(&id) {
                found.push(id);
            }
        }
        found
    }
}

/// The `id` of each row, in order.
fn ids_of(rows: &[serde_json::Value]) -> Vec<String> {
    rows.iter()
        .map(|row| {
            row["id"]
                .as_str()
                .unwrap_or_else(|| panic!("a row without its id: {row}"))
                .to_string()
        })
        .collect()
}

/// Run both of the waker's mention queries for `did` and `names` over
/// `perspective`.
async fn mention_rows_of(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
    did: &str,
    names: &[&str],
) -> MentionRows {
    use crate::mcp::tools::subscriptions::{build_mention_query, build_mentioning_query};
    use crate::perspectives::model_query::builtin_classes::{MENTIONING_URI, TEXT_CONTENT_URI};
    let names: Vec<String> = names.iter().map(|n| n.to_string()).collect();
    let rows = |class: &'static str, query: serde_json::Value| async move {
        let found = parse(
            &perspective
                .model_query(class, &query.to_string())
                .await
                .unwrap_or_else(|e| panic!("{class} {query}: {e}")),
        );
        found["instances"]
            .as_array()
            .unwrap_or_else(|| panic!("{found}"))
            .clone()
    };
    MentionRows {
        mentions: rows(MENTIONING_URI, build_mentioning_query(did)).await,
        text: rows(TEXT_CONTENT_URI, build_mention_query(&names, did)).await,
    }
}

/// Run the waker's mention queries for `did` and `names` over `links`,
/// delivered the way a peer's links arrive (`diff_from_link_language`), in a
/// perspective with `classes`.
async fn mention_rows_in(
    classes: &[(&str, &str)],
    did: &str,
    names: &[&str],
    links: Vec<crate::types::LinkExpression>,
) -> MentionRows {
    use crate::types::PerspectiveDiff;
    let (_handler, uuid, _guard) = setup_with(classes, false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    perspective
        .diff_from_link_language(PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");
    mention_rows_of(&perspective, did, names).await
}

/// A link `source -predicate-> target` signed by `signer`, `minutes` after a
/// fixed instant.
fn signed_link(
    signer: &crate::agent::signatures::TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    minutes: i64,
) -> crate::types::LinkExpression {
    use crate::types::{Link, LinkExpression};
    let at = chrono::DateTime::parse_from_rfc3339("2026-10-01T12:00:00Z")
        .unwrap()
        .with_timezone(&chrono::Utc)
        + chrono::Duration::minutes(minutes);
    LinkExpression::from(
        signer.sign_at(
            Link {
                source: source.to_string(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            }
            .normalize(),
            at,
        ),
    )
}

/// The text query finds a record whose text names the agent or holds its
/// DID, in any class with a text property (aliased or by name), in a link
/// another agent wrote. Not one the agent wrote itself (its own reply naming
/// it, #1459), not one that names no one, and not one whose only mention is a
/// mention link: that is the mention query's. Text matches by substring
/// ("metadata"): the waker keeps only whole words (`WakerSubscriptionManager`).
#[tokio::test(flavor = "multi_thread")]
async fn the_text_mention_query_finds_text_naming_the_agent_by_others() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let mut links = Vec::new();
    links.extend(we_block(&other, "ad4m://name", "Data, can you look?", 1));
    links.extend(app_note(&other, "ad4m://did", &format!("cc {}", me.did), 2));
    links.extend(we_block(
        &other,
        "ad4m://metadata",
        "the metadata is stale",
        3,
    ));
    links.extend(text_only_chat(&other, "ad4m://chat", "Data, the chat?", 4));
    links.extend(text_only_chat(&other, "ad4m://quiet", "lunch?", 5));
    links.extend(we_block(&me, "ad4m://mine", "Data here, on it", 6));
    links.extend(we_block(&other, "ad4m://link-only", "look at this", 7));
    links.push(signed_link(
        &other,
        "ad4m://link-only",
        WE_MENTION,
        &me.did,
        7,
    ));

    let rows = mention_rows_in(MENTION_CLASSES, &me.did, &["Data"], links).await;
    assert_eq!(
        ids_of(&rows.text),
        vec![
            "ad4m://chat",
            "ad4m://metadata",
            "ad4m://did",
            "ad4m://name"
        ],
        "newest first"
    );
}

/// The mention query finds a record whose `mentions` relation links the
/// agent's DID, in a verified link another agent wrote, whatever its text
/// says, in any class with a relation named or aliased `mentions` (WE's
/// `we://mention`, a note's `app://cc`). Not the agent's own link (#1459),
/// not one whose signature fails for the author it claims, not a link to
/// someone else, not another predicate to the DID, and not a class without a
/// mention relation, even with a link on another class's mention predicate.
/// A record found both ways is one row of each query.
#[tokio::test(flavor = "multi_thread")]
async fn the_mentioning_query_finds_verified_mention_links_by_others() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let someone_else = TestSigner::generate();
    let mut links = Vec::new();

    // The chip's label runs into the next word: no whole-word name.
    links.extend(we_block(
        &other,
        "ad4m://chip",
        "@Datai have taken a dump",
        1,
    ));
    links.push(signed_link(&other, "ad4m://chip", WE_MENTION, &me.did, 1));
    // A second class whose own predicate is aliased to `mentions`.
    links.extend(app_note(&other, "ad4m://cc", "fyi", 2));
    links.push(signed_link(&other, "ad4m://cc", "app://cc", &me.did, 2));
    // Both a mention link and the name in the text.
    links.extend(we_block(&other, "ad4m://both", "hey Data", 3));
    links.push(signed_link(&other, "ad4m://both", WE_MENTION, &me.did, 3));

    // The agent's own record, by link.
    links.extend(we_block(&me, "ad4m://mine", "on it", 4));
    links.push(signed_link(&me, "ad4m://mine", WE_MENTION, &me.did, 4));
    // A mention link whose signature fails for the author it claims.
    links.extend(we_block(&other, "ad4m://forged", "hello there", 5));
    let mut forged = signed_link(&other, "ad4m://forged", WE_MENTION, &me.did, 5);
    forged.author = someone_else.did.clone();
    links.push(forged);
    // A mention of someone else.
    links.extend(we_block(&other, "ad4m://not-me", "hello", 6));
    links.push(signed_link(
        &other,
        "ad4m://not-me",
        WE_MENTION,
        &someone_else.did,
        6,
    ));
    // Another predicate to the DID.
    links.extend(we_block(&other, "ad4m://other-predicate", "hi", 7));
    links.push(signed_link(
        &other,
        "ad4m://other-predicate",
        "we://child",
        &me.did,
        7,
    ));
    // A class without a mention relation, with a link on the Note's mention
    // predicate.
    links.extend(text_only_chat(&other, "ad4m://chat", "fyi", 8));
    links.push(signed_link(&other, "ad4m://chat", "app://cc", &me.did, 8));

    let rows = mention_rows_in(MENTION_CLASSES, &me.did, &["Data"], links).await;
    assert_eq!(
        ids_of(&rows.mentions),
        vec!["ad4m://both", "ad4m://cc", "ad4m://chip"],
        "newest first"
    );
    assert_eq!(ids_of(&rows.text), vec!["ad4m://both", "ad4m://chip"]);
    assert_eq!(
        rows.ids(),
        vec!["ad4m://both", "ad4m://cc", "ad4m://chip"],
        "each record once"
    );
}

/// A mention is a relation of a class: a node no class describes, with a
/// mention link to the agent's DID and nothing else, is no Mentioning, so it
/// does not wake the agent. (A raw SPARQL query over the predicate, #1586,
/// would find it.)
#[tokio::test(flavor = "multi_thread")]
async fn a_bare_node_with_a_mention_link_and_no_class_does_not_wake() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let links = vec![signed_link(&other, "ad4m://bare", WE_MENTION, &me.did, 1)];
    for classes in [MENTION_CLASSES, WE_CLASSES] {
        let rows = mention_rows_in(classes, &me.did, &["Data"], links.clone()).await;
        assert_eq!(rows.ids(), Vec::<String>::new());
    }
}

/// Mentioning reads only the classes with a mention relation: a `where` on
/// `mentions` finds the note, its negation finds no row of a class without
/// one (the chat line is not a Mentioning), and reading it gives the mention
/// links of each row under `__links`.
#[tokio::test(flavor = "multi_thread")]
async fn a_class_without_a_mention_relation_is_no_mentioning() {
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::model_query::builtin_classes::MENTIONING_URI;
    use crate::types::PerspectiveDiff;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let (_handler, uuid, _guard) = setup_with(
        &[("Note", MENTION_NOTE_SDNA), ("Chat", TEXT_ONLY_CHAT_SDNA)],
        false,
    )
    .await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let mut links = app_note(&other, "ad4m://note", "fyi", 1);
    links.push(signed_link(&other, "ad4m://note", "app://cc", &me.did, 1));
    links.extend(app_note(&other, "ad4m://quiet-note", "lunch?", 2));
    links.extend(text_only_chat(
        &other,
        "ad4m://chat",
        "Data, can you look?",
        3,
    ));
    links.push(signed_link(&other, "ad4m://chat", "app://cc", &me.did, 3));
    perspective
        .diff_from_link_language(PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let query = |q: Value| {
        let perspective = perspective.clone();
        async move {
            parse(
                &perspective
                    .model_query(MENTIONING_URI, &q.to_string())
                    .await
                    .unwrap_or_else(|e| panic!("{q}: {e}")),
            )
        }
    };
    let ids = |found: &Value| ids_of(found["instances"].as_array().unwrap());

    let by_mention = query(json!({ "where": { "mentions": me.did } })).await;
    assert_eq!(ids(&by_mention), vec!["ad4m://note"], "{by_mention}");
    let not_mentioning = query(json!({ "where": { "NOT": { "mentions": me.did } } })).await;
    assert_eq!(
        ids(&not_mentioning),
        vec!["ad4m://quiet-note"],
        "{not_mentioning}"
    );
    let read = query(json!({
        "where": { "id": "ad4m://note" },
        "properties": ["mentions"],
        "links": ["mentions"],
    }))
    .await;
    let note = &read["instances"][0];
    assert_eq!(note["mentions"], json!([me.did]), "{read}");
    assert_eq!(
        note["__links"]["mentions"][0]["author"],
        other.did.as_str(),
        "{read}"
    );
}

/// Each query holds the newest [`MENTION_WINDOW`] mentions, however many the
/// neighbourhood has.
#[tokio::test(flavor = "multi_thread")]
async fn the_mention_queries_hold_the_newest_window() {
    use crate::agent::signatures::TestSigner;
    use crate::mcp::tools::subscriptions::MENTION_WINDOW;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let total = MENTION_WINDOW + 5;
    let mut links = Vec::new();
    for i in 0..total {
        let id = format!("ad4m://m{i:03}");
        links.extend(we_block(&other, &id, "see Data", i as i64));
        links.push(signed_link(&other, &id, WE_MENTION, &me.did, i as i64));
    }
    let newest: Vec<String> = (0..total)
        .rev()
        .take(MENTION_WINDOW)
        .map(|i| format!("ad4m://m{i:03}"))
        .collect();
    let rows = mention_rows_in(MENTION_CLASSES, &me.did, &["Data"], links).await;
    assert_eq!(ids_of(&rows.mentions), newest);
    assert_eq!(ids_of(&rows.text), newest);
}

/// A typed WE message that @-mentions the agent, with the links WE wrote for
/// it in a live space (2026-10-27): the chip's label "@Data" runs into the
/// next word, so the text holds "@Datai" and no whole-word "Data", and the
/// DID is only in the `marks` JSON and the `we://mention` link. The text
/// query returns it as a substring candidate the waker's word check drops;
/// the mention query returns it with the mention link's provenance, which
/// wakes the agent as it is.
#[tokio::test(flavor = "multi_thread")]
async fn a_we_at_mention_whose_label_runs_into_the_next_word_is_a_mention() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let block = "ad4m://obj/qxxtzxsmhyskwmatpzklxjmt";
    let marks = format!(
        r#"[{{"start":0,"end":5,"type":"mention","did":"{}"}}]"#,
        me.did
    );
    let rows = mention_rows_in(
        &[("TextBlock", WE_TEXT_BLOCK_SDNA)],
        &me.did,
        &["Data"],
        vec![
            signed_link(&other, block, "we://flag", "we://text_block", 0),
            signed_link(
                &other,
                block,
                "we://text",
                "literal:string:@Datai have taken a dump of prod successfully",
                0,
            ),
            signed_link(
                &other,
                block,
                "we://marks",
                &format!("literal:string:{marks}"),
                0,
            ),
            signed_link(&other, block, "we://text_source", "literal:string:typed", 0),
            signed_link(&other, block, WE_MENTION, &me.did, 1),
        ],
    )
    .await;
    assert_eq!(ids_of(&rows.mentions), vec![block], "{:?}", rows.mentions);
    let mentions = rows.mentions[0]["__links"]["mentions"]
        .as_array()
        .unwrap_or_else(|| panic!("the mention links: {}", rows.mentions[0]));
    assert_eq!(mentions.len(), 1, "{mentions:?}");
    assert_eq!(mentions[0]["data"]["target"], me.did.as_str());
    assert_eq!(mentions[0]["author"], other.did.as_str());
    assert_eq!(mentions[0]["timestamp"], "2026-10-01T12:01:00.000Z");
    assert_eq!(mentions[0]["proof"]["valid"], true);
}

/// WE's own `TextBlock`, as the SDK writes it today, has `text` and a
/// `mentions` relation over `we://mention` by name, so it conforms to
/// TextContent and to Mentioning: its text finds a record ("@Datai" as a
/// substring candidate), and its mention link finds it through the mention
/// query too. The waker wakes once for a record both find.
#[tokio::test(flavor = "multi_thread")]
async fn we_text_blocks_take_part_by_their_own_names() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let mut links = we_block(&other, "ad4m://chip", "@Datai have news", 1);
    links.push(signed_link(&other, "ad4m://chip", WE_MENTION, &me.did, 1));
    links.extend(we_block(&other, "ad4m://spoken", "Hey, data!", 2));
    links.extend(we_block(&other, "ad4m://unrelated", "good morning", 3));
    let rows = mention_rows_in(
        &[("TextBlock", WE_TEXT_BLOCK_SDNA)],
        &me.did,
        &["Data"],
        links,
    )
    .await;
    assert_eq!(ids_of(&rows.text), vec!["ad4m://spoken", "ad4m://chip"]);
    assert_eq!(ids_of(&rows.mentions), vec!["ad4m://chip"]);
    assert_eq!(rows.ids(), vec!["ad4m://chip", "ad4m://spoken"]);
}

/// A WE post is a composition: a root `CollectionBlock` whose children are
/// text blocks. WE puts the post's `we://mention` link on the root, which has
/// no text, so the root is no TextContent. A post that @-mentions the agent,
/// whose blocks do not hold its name as plain text, must still wake it: the
/// root's `CollectionBlock` has `mentions` over `we://mention`, like every WE
/// block, so it is a Mentioning by name.
#[tokio::test(flavor = "multi_thread")]
async fn a_we_post_that_mentions_the_agent_only_on_its_root_wakes_it() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let other = TestSigner::generate();
    let post = "ad4m://post";
    let mut links = vec![
        signed_link(&other, post, "we://flag", "we://collection_block", 1),
        signed_link(&other, post, "we://child", "ad4m://post/b1", 1),
        signed_link(&other, post, "we://child", "ad4m://post/b2", 1),
        signed_link(&other, post, WE_MENTION, &me.did, 1),
    ];
    links.extend(we_block(&other, "ad4m://post/b1", "have taken a dump", 1));
    links.extend(we_block(&other, "ad4m://post/b2", "logs attached", 1));
    let rows = mention_rows_in(WE_CLASSES, &me.did, &["Data"], links).await;
    assert_eq!(rows.ids(), vec![post.to_string()], "{:?}", rows.mentions);
    let mention = &rows.mentions[0]["__links"]["mentions"][0];
    assert_eq!(mention["author"], other.did.as_str());
    assert_eq!(mention["proof"]["valid"], true);
}

/// Each row carries the provenance of the link the mention is in (#1563):
/// the DID that signed it, its timestamp and the proof verdict, so the waker
/// hands a woken agent who mentioned it and when without a second query. An
/// edit by someone else that adds the mention link shows that editor on the
/// mention query's row; the text query's row lists its text link, its
/// writer's.
#[tokio::test(flavor = "multi_thread")]
async fn a_mention_row_carries_its_links_provenance() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let writer = TestSigner::generate();
    let editor = TestSigner::generate();
    let mut links = we_block(&writer, "ad4m://post", "@Data hi", 0);
    links.push(signed_link(&editor, "ad4m://post", WE_MENTION, &me.did, 2));
    let rows = mention_rows_in(MENTION_CLASSES, &me.did, &["Data"], links).await;

    assert_eq!(rows.mentions.len(), 1, "{:?}", rows.mentions);
    let row = &rows.mentions[0];
    assert_eq!(row["id"], "ad4m://post", "{row}");
    let mention = &row["__links"]["mentions"][0];
    assert_eq!(mention["author"], editor.did.as_str(), "{row}");
    assert_eq!(mention["timestamp"], "2026-10-01T12:02:00.000Z", "{row}");
    assert_eq!(mention["proof"]["valid"], true, "{row}");
    assert_eq!(mention["data"]["target"], me.did.as_str(), "{row}");

    assert_eq!(rows.text.len(), 1, "{:?}", rows.text);
    let row = &rows.text[0];
    assert_eq!(row["id"], "ad4m://post", "{row}");
    assert_eq!(row["text"], "@Data hi", "{row}");
    let text = &row["__links"]["text"][0];
    assert_eq!(text["author"], writer.did.as_str(), "{row}");
    assert_eq!(text["timestamp"], "2026-10-01T12:00:00.000Z", "{row}");
    assert_eq!(text["proof"]["valid"], true, "{row}");
}

/// A record with two text links answers the text query when either one
/// matches, but its `text` is the newest link's, whoever wrote it, and
/// `__links.text` lists every link. So the row's `text` and any one of its
/// text links need not be the same link: the waker reads each link's own
/// target to find the one that names the agent (`mentionOf`).
#[tokio::test(flavor = "multi_thread")]
async fn a_mention_rows_text_and_its_text_links_can_come_from_different_links() {
    use crate::agent::signatures::TestSigner;
    let me = TestSigner::generate();
    let writer = TestSigner::generate();
    let mut links = text_only_chat(&writer, "ad4m://line", "the metadata is stale", 1);
    links.push(signed_link(
        &me,
        "ad4m://line",
        "app://chat_text",
        &as_text("Data"),
        2,
    ));
    let rows = mention_rows_in(MENTION_CLASSES, &me.did, &["Data"], links).await;
    assert_eq!(rows.text.len(), 1, "{:?}", rows.text);
    let row = &rows.text[0];
    assert_eq!(row["text"], "Data", "the newest link's text: {row}");
    let text: Vec<(&str, &str)> = row["__links"]["text"]
        .as_array()
        .unwrap_or_else(|| panic!("{row}"))
        .iter()
        .map(|l| {
            (
                l["author"].as_str().unwrap(),
                l["data"]["target"].as_str().unwrap(),
            )
        })
        .collect();
    let metadata = as_text("the metadata is stale");
    let data = as_text("Data");
    assert!(
        text.contains(&(writer.did.as_str(), metadata.as_str())),
        "{row}"
    );
    assert!(text.contains(&(me.did.as_str(), data.as_str())), "{row}");
}

/// The reifier the store keeps `source -predicate-> target`'s metadata on. Any
/// peer can name it: it is a hash of the link's public data.
fn reifier_of(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
    source: &str,
    predicate: &str,
    target: &str,
) -> String {
    let found = parse(
        // The unverified link is only in the dataset of a `with_unadmitted` handle.
        &perspective
            .sparql_store
            .with_unadmitted()
            .query_arbitrary(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &format!(
                    "SELECT ?r WHERE {{ ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
                 <<( <{source}> <{predicate}> <{target}> )>> }}"
                ),
            )
            .unwrap(),
    );
    found[0]["r"]
        .as_str()
        .unwrap_or_else(|| panic!("no reifier for {source} {predicate} {target}: {found}"))
        .to_string()
}

/// A mention's author, timestamp and verdict are the executor's facts about
/// the signed mention link, which no peer link can write or erase (#1564). A
/// member who validly signs links in that vocabulary, on the reifier of
/// someone else's mention, adds no second author, no later time and no "true"
/// to a link whose signature failed; removals of those facts strip nothing.
#[tokio::test(flavor = "multi_thread")]
async fn peer_links_cannot_write_or_erase_a_mentions_provenance() {
    use crate::agent::signatures::TestSigner;
    use crate::types::PerspectiveDiff;
    let me = TestSigner::generate();
    let writer = TestSigner::generate();
    let member = TestSigner::generate();
    let impostor = TestSigner::generate();

    let (_handler, uuid, _guard) = setup_with(&[("TextBlock", ALIASED_WE_BLOCK_SDNA)], false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let mut unverified = signed_link(&member, "ad4m://claimed", WE_MENTION, &me.did, 2);
    unverified.author = impostor.did.clone();
    let mut first = we_block(&writer, "ad4m://post", "see", 1);
    first.push(signed_link(&writer, "ad4m://post", WE_MENTION, &me.did, 1));
    first.extend(we_block(&member, "ad4m://claimed", "see", 2));
    perspective
        .diff_from_link_language(PerspectiveDiff::from_additions(first))
        .await
        .expect("the mentions");
    // A link language's diff no longer stores a link whose signature fails
    // (#1146), so the unverified mention is one the store already holds:
    // kept from before that, or written through `addLinkExpression`.
    unverified.status = Some(crate::types::LinkStatus::Shared);
    perspective
        .sparql_store
        .add_link(&unverified)
        .expect("the unverified mention");
    let genuine = reifier_of(&perspective, "ad4m://post", WE_MENTION, &me.did);
    let claimed = reifier_of(&perspective, "ad4m://claimed", WE_MENTION, &me.did);

    let ontology = |name: &str| format!("ad4m://ontology/{name}");
    let as_string = |value: &str| format!("literal:string:{value}");
    let additions = vec![
        signed_link(
            &member,
            &genuine,
            &ontology("author"),
            &as_string(&impostor.did),
            3,
        ),
        signed_link(&member, &genuine, &ontology("author"), &impostor.did, 3),
        signed_link(
            &member,
            &genuine,
            &ontology("timestamp"),
            &as_string("2099-01-01T00:00:00.000Z"),
            3,
        ),
        signed_link(
            &member,
            &claimed,
            &ontology("proofValid"),
            &as_string("true"),
            3,
        ),
    ];
    let removals = vec![
        signed_link(
            &member,
            &genuine,
            &ontology("author"),
            &as_string(&writer.did),
            4,
        ),
        signed_link(
            &member,
            &genuine,
            &ontology("proofValid"),
            &as_string("true"),
            4,
        ),
    ];
    perspective
        .diff_from_link_language(PerspectiveDiff::from_additions(additions))
        .await
        .expect("the member's additions");
    perspective
        .diff_from_link_language(PerspectiveDiff::from_removals(removals))
        .await
        .expect("the member's removals");

    let rows = mention_rows_of(&perspective, &me.did, &[]).await.mentions;
    assert_eq!(ids_of(&rows), vec!["ad4m://post"], "{rows:?}");
    let mentions = rows[0]["__links"]["mentions"].as_array().unwrap();
    assert_eq!(mentions.len(), 1, "{rows:?}");
    assert_eq!(mentions[0]["author"], writer.did.as_str());
    assert_eq!(mentions[0]["timestamp"], "2026-10-01T12:01:00.000Z");
    assert_eq!(mentions[0]["proof"]["valid"], true);
    assert_eq!(mentions[0]["data"]["target"], me.did.as_str());
}

// ── Containers (#1446): We's shapes as We writes them ───────────────────────

/// We's `CollectionBlock` and `TextBlock` as the SDK writes them.
/// `CollectionBlock.children` is a relation over `we://child`, so it conforms
/// to the built-in Container by name, and its `we://child` links are
/// containment on CollectionBlocks only.
const WE_COLLECTION_BLOCK_SDNA: &str = include_str!("we_shapes/collection_block.json");
const WE_TEXT_BLOCK_SDNA: &str = include_str!("we_shapes/text_block.json");

async fn we_setup() -> (Ad4mMcpHandler, String, PerspectiveGuard) {
    setup_with(
        &[
            ("CollectionBlock", WE_COLLECTION_BLOCK_SDNA),
            ("TextBlock", WE_TEXT_BLOCK_SDNA),
        ],
        false,
    )
    .await
}

/// Create one instance with no parent; its id.
async fn create_plain(
    handler: &Ad4mMcpHandler,
    uuid: &str,
    class_name: &str,
    properties: Map<String, Value>,
) -> String {
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.to_string(),
                class_name: class_name.into(),
                properties: Some(properties),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
    created["base_uri"].as_str().unwrap().to_string()
}

/// The targets of `source`'s links on `predicate`.
async fn targets_of(uuid: &str, source: &str, predicate: &str) -> Vec<String> {
    let perspective = crate::perspectives::get_perspective(uuid).unwrap();
    perspective
        .get_links(&crate::types::LinkQuery {
            source: Some(source.into()),
            predicate: Some(predicate.into()),
            ..Default::default()
        })
        .await
        .unwrap()
        .into_iter()
        .map(|l| l.data.target)
        .collect()
}

/// Test 10: a We call (`CollectionBlock`) holds a `TextBlock` through
/// `we://child`, the link We writes. `get_children`, `instance_transcript`
/// and `instance_query(parent)` read it beside a `has_child` child, and
/// writes under the call go through its own `children` relation (open
/// question 5): `instance_create(parent)` and `add_child` write
/// `we://child`, not `has_child`.
#[tokio::test(flavor = "multi_thread")]
async fn a_we_calls_blocks_are_its_children() {
    let (handler, uuid, _guard) = we_setup().await;
    let call = create_plain(
        &handler,
        &uuid,
        "CollectionBlock",
        props(&[("kind", json!("call"))]),
    )
    .await;
    let by_we = create_plain(
        &handler,
        &uuid,
        "TextBlock",
        props(&[("text", json!("Hey @data, can you summarise?"))]),
    )
    .await;
    let linked = parse(
        &handler
            .add_link(Parameters(crate::mcp::tools::perspectives::AddLinkParams {
                perspective_id: uuid.clone(),
                source: call.clone(),
                predicate: "we://child".into(),
                target: by_we.clone(),
            }))
            .await,
    );
    assert_eq!(linked["success"], true, "{linked}");
    tokio::time::sleep(std::time::Duration::from_millis(5)).await;
    let by_has_child = create_plain(
        &handler,
        &uuid,
        "TextBlock",
        props(&[("text", json!("filed with has_child"))]),
    )
    .await;
    let linked = parse(
        &handler
            .add_link(Parameters(crate::mcp::tools::perspectives::AddLinkParams {
                perspective_id: uuid.clone(),
                source: call.clone(),
                predicate: "ad4m://has_child".into(),
                target: by_has_child.clone(),
            }))
            .await,
    );
    assert_eq!(linked["success"], true, "{linked}");
    tokio::time::sleep(std::time::Duration::from_millis(5)).await;

    let listed = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: call.clone(),
                limit: None,
            }))
            .await,
    );
    let ids: Vec<&str> = listed["children"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|c| c["id"].as_str())
        .collect();
    assert_eq!(ids, vec![by_we.as_str(), by_has_child.as_str()], "{listed}");
    assert!(listed["children"][0]["author"]
        .as_str()
        .unwrap()
        .starts_with("did:"));

    let transcript = handler
        .instance_transcript(Parameters(transcript(&uuid, &call)))
        .await;
    assert!(
        transcript.contains("Hey @data, can you summarise?")
            && transcript.contains("filed with has_child"),
        "{transcript}"
    );

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "TextBlock".into(),
                filter: None,
                parent: Some(call.clone()),
                limit: None,
                offset: None,
            }))
            .await,
    );
    assert_eq!(queried["total_count"], 2, "{queried}");

    // Writes under the call use its own relation.
    let created = create_under(
        &handler,
        &uuid,
        "TextBlock",
        props(&[("text", json!("created under the call"))]),
        &call,
    )
    .await;
    let added = parse(
        &handler
            .add_child(Parameters(AddChildParams {
                perspective_id: uuid.clone(),
                parent: call.clone(),
                child: "ad4m://re/parented".into(),
            }))
            .await,
    );
    assert_eq!(added["success"], true, "{added}");
    let we_children = targets_of(&uuid, &call, "we://child").await;
    assert!(
        we_children.contains(&created) && we_children.contains(&"ad4m://re/parented".to_string()),
        "{we_children:?}"
    );
    assert_eq!(
        targets_of(&uuid, &call, "ad4m://has_child").await,
        vec![by_has_child.clone()]
    );

    // A node no class describes is held by has_child, and a we://child link
    // on it holds nothing.
    let plain = "ad4m://plain/node";
    let added = parse(
        &handler
            .add_child(Parameters(AddChildParams {
                perspective_id: uuid.clone(),
                parent: plain.into(),
                child: by_we.clone(),
            }))
            .await,
    );
    assert_eq!(added["success"], true, "{added}");
    assert_eq!(
        targets_of(&uuid, plain, "ad4m://has_child").await,
        vec![by_we.clone()]
    );
    let linked = parse(
        &handler
            .add_link(Parameters(crate::mcp::tools::perspectives::AddLinkParams {
                perspective_id: uuid.clone(),
                source: plain.into(),
                predicate: "we://child".into(),
                target: by_has_child.clone(),
            }))
            .await,
    );
    assert_eq!(linked["success"], true, "{linked}");
    let listed = parse(
        &handler
            .get_children(Parameters(GetChildrenParams {
                perspective_id: uuid.clone(),
                parent: plain.into(),
                limit: None,
            }))
            .await,
    );
    assert_eq!(listed["total_count"], 1, "{listed}");
    assert_eq!(listed["children"][0]["id"], by_we.as_str());
}

// ── template tools (WE's rules, compiled in) ─────────────────────────────

/// WE's `Template`, as far as the template tools read and write it: the schema is stored through
/// a language (a file, in WE) and the version moves with it.
const TEMPLATE_SDNA: &str = r#"{
  "target_class": "we://Template",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"we://Template"}
  ],
  "properties": [
    {"path":"we://name","name":"name","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://name","target":"value"}]},
    {"path":"we://template_schema","name":"schema","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "resolve_language":"QmzSYwdTestFileLanguage",
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://template_schema","target":"value"}]},
    {"path":"we://version","name":"version","datatype":"xsd:integer","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://version","target":"value"}]}
  ]
}"#;

/// The same, with the schema held as a literal: what a template written as JSON text looks like.
fn literal_template_sdna() -> String {
    TEMPLATE_SDNA.replace(r#""resolve_language":"QmzSYwdTestFileLanguage","#, "")
}

/// A small template: a column holding a heading.
fn small_template() -> Value {
    json!({
        "type": "Column",
        "meta": { "name": "Small", "description": "A heading", "icon": "house" },
        "props": { "bg": "page" },
        "children": [{ "type": "we-text", "props": { "variant": "heading-lg" }, "children": ["Hello"] }]
    })
}

/// A perspective holding one Template, its schema written as `schema`.
async fn template_setup(
    sdna: &str,
    schema: Value,
) -> (Ad4mMcpHandler, String, PerspectiveGuard, String) {
    crate::test_utils::init_v8_platform();
    let (handler, uuid, guard) = setup_with(&[("Template", sdna)], false).await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                properties: Some(props(&[
                    ("name", json!("Small")),
                    ("schema", schema),
                    ("version", json!(1)),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let base_uri = created["base_uri"].as_str().expect("created").to_string();
    (handler, uuid, guard, base_uri)
}

fn template_params(uuid: &str, base_uri: &str, arguments: Value) -> Parameters<TemplateToolParams> {
    Parameters(TemplateToolParams {
        perspective_id: uuid.to_string(),
        base_uri: base_uri.to_string(),
        arguments: arguments.as_object().cloned().unwrap_or_default(),
    })
}

#[tokio::test(flavor = "multi_thread")]
async fn the_template_tools_are_listed_with_the_bundle_s_arguments() {
    let (handler, _uuid, _guard) = setup(false).await;
    let tools = handler.exposed_tools().await;
    let declared_tools = &crate::tool_bundles::builtin::declared().tools;
    for name in super::template_tools::NOT_OFFERED {
        assert!(
            declared_tools.iter().any(|t| t.name == *name),
            "{name} is not in the bundle: take it out of NOT_OFFERED"
        );
        assert!(
            !tools.iter().any(|t| t.name == *name),
            "{name} is listed: take it out of NOT_OFFERED"
        );
    }
    let offered = declared_tools
        .iter()
        .filter(|t| !super::template_tools::NOT_OFFERED.contains(&t.name.as_str()));
    for declared in offered.clone() {
        let listed = tools
            .iter()
            .find(|t| t.name == declared.name)
            .unwrap_or_else(|| panic!("{} is not listed", declared.name));
        assert_eq!(
            listed.description.as_deref(),
            Some(declared.description.as_str())
        );
        let schema = Value::Object((*listed.input_schema).clone());
        for own in declared.parameters["properties"]
            .as_object()
            .unwrap()
            .keys()
        {
            assert_eq!(
                schema["properties"][own], declared.parameters["properties"][own],
                "{}: {own}",
                declared.name
            );
        }
        for named in ["perspective_id", "base_uri"] {
            assert!(schema["required"]
                .as_array()
                .unwrap()
                .contains(&json!(named)));
        }
    }
    assert_eq!(
        offered.map(|t| t.name.as_str()).collect::<Vec<_>>(),
        vec!["template_read", "template_update"],
        "a tool the bundle adds or renames needs its #[tool] method here, or a place in NOT_OFFERED"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn template_read_answers_with_the_stored_template_and_its_version() {
    let sdna = literal_template_sdna();
    let (handler, uuid, _guard, base_uri) =
        template_setup(&sdna, json!(small_template().to_string())).await;
    let read = parse(
        &handler
            .template_read(template_params(&uuid, &base_uri, json!({})))
            .await,
    );
    assert_eq!(read["version"], 1, "{read}");
    assert!(read.to_string().contains("Hello"), "{read}");

    let found = handler
        .template_read(template_params(
            &uuid,
            &base_uri,
            json!({ "find": "Hello" }),
        ))
        .await;
    assert!(found.contains("n2 we-text — Hello"), "{found}");
}

#[tokio::test(flavor = "multi_thread")]
async fn template_update_saves_the_schema_and_its_version_in_one_write() {
    // No file language runs here, so the schema is stored as the text of what was written, and
    // read back as that text: an object is what both sides can read.
    let (handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let patch = |version: u32| {
        json!({
            "version": version,
            "patches": [{ "targetId": "n2", "node": { "type": "we-text", "props": { "variant": "heading-lg" }, "children": ["Goodbye"] } }]
        })
    };

    let stale = handler
        .template_update(template_params(&uuid, &base_uri, patch(0)))
        .await;
    assert!(stale.contains("has changed since it was read"), "{stale}");

    let mut dry_run = patch(1);
    dry_run["dry_run"] = json!(true);
    let checked = handler
        .template_update(template_params(&uuid, &base_uri, dry_run))
        .await;
    assert!(checked.starts_with("Valid"), "{checked}");

    let saved = handler
        .template_update(template_params(&uuid, &base_uri, patch(1)))
        .await;
    assert!(saved.starts_with("Saved as version 2."), "{saved}");
    let after = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri: base_uri.clone(),
            }))
            .await,
    );
    assert_eq!(after["version"], 2, "{after}");
    assert!(
        after["schema"].to_string().contains("data_base64"),
        "the schema is written as the file WE stores it as: {after}"
    );
}

/// `write_record` writes a property to clear (`null`) as well as the scalars: the values map
/// `instance_update` builds, not the scalars alone.
#[tokio::test(flavor = "multi_thread")]
async fn template_write_record_clears_a_property_the_record_sets_to_null() {
    let sdna = literal_template_sdna();
    let (handler, uuid, _guard, base_uri) =
        template_setup(&sdna, json!(small_template().to_string())).await;
    let mut properties = Map::new();
    properties.insert("name".into(), Value::Null);
    properties.insert("version".into(), json!(2));
    handler
        .write_record(&uuid, "Template", &base_uri, properties, Vec::new())
        .await
        .unwrap_or_else(|e| {
            panic!(
                "{}",
                match e {
                    super::template_tools::WriteError::Changed => "changed".to_string(),
                    super::template_tools::WriteError::Refused(m) => m,
                }
            )
        });
    let after = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri: base_uri.clone(),
            }))
            .await,
    );
    assert_eq!(after["version"], 2, "{after}");
    assert!(
        after.get("name").is_none_or(|n| n.is_null() || n == ""),
        "the name is cleared: {after}"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn template_update_writes_nothing_the_class_schema_refuses() {
    // A literal schema property cannot take the file the tool writes: nothing is written, the
    // version included.
    let sdna = literal_template_sdna();
    let (handler, uuid, _guard, base_uri) =
        template_setup(&sdna, json!(small_template().to_string())).await;
    let refused = parse(
        &handler
            .template_update(template_params(
                &uuid,
                &base_uri,
                json!({
                    "version": 1,
                    "patches": [{ "targetId": "n2", "node": { "type": "we-text", "children": ["Bye"] } }]
                }),
            ))
            .await,
    );
    let error = refused["error"].as_str().unwrap_or_default();
    assert!(error.contains("Nothing was written"), "{refused}");
    assert!(error.contains("schema"), "{refused}");
    let after = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri,
            }))
            .await,
    );
    assert_eq!(after["version"], 1, "{after}");
}

/// A class the perspective defines that WE's reference does not know.
const SIGHTING_SDNA: &str = r#"{
  "target_class": "ns://Sighting",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Sighting"}
  ],
  "properties": [
    {"path":"ns://species","name":"species","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://species","target":"value"}]}
  ]
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn a_template_may_query_a_class_the_perspective_defines() {
    crate::test_utils::init_v8_platform();
    let (handler, uuid, _guard) = setup_with(
        &[("Template", TEMPLATE_SDNA), ("Sighting", SIGHTING_SDNA)],
        false,
    )
    .await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                properties: Some(props(&[
                    ("schema", small_template()),
                    ("version", json!(1)),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let base_uri = created["base_uri"].as_str().expect("created").to_string();

    let read = handler
        .template_read(template_params(&uuid, &base_uri, json!({})))
        .await;
    assert!(read.contains("species"), "the model is described: {read}");

    let checked = handler
        .template_update(template_params(
            &uuid,
            &base_uri,
            json!({
                "version": 1,
                "dry_run": true,
                "patches": [{ "targetId": "n2", "node": {
                    "type": "Column",
                    "$queries": { "rows": { "entity": "Sighting", "limit": 5 } },
                    "children": []
                } }]
            }),
        ))
        .await;
    assert!(checked.starts_with("Valid"), "{checked}");
}

#[tokio::test(flavor = "multi_thread")]
async fn two_updates_from_the_same_version_save_once() {
    let (handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let update = |text: &str| {
        handler.template_update(template_params(
            &uuid,
            &base_uri,
            json!({
                "version": 1,
                "patches": [{ "targetId": "n2", "node": { "type": "we-text", "children": [text] } }]
            }),
        ))
    };
    let (first, second) = tokio::join!(update("One"), update("Two"));
    let saved = [&first, &second]
        .iter()
        .filter(|answer| answer.starts_with("Saved as version 2."))
        .count();
    // The other reads the record the first saved. No file language runs here, so it cannot decode
    // that schema and errors before it reaches the version check: what matters is that it saves
    // nothing.
    assert_eq!(saved, 1, "{first}\n{second}");
    let after = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri: base_uri.clone(),
            }))
            .await,
    );
    assert_eq!(after["version"], 2, "{after}");
}

#[tokio::test(flavor = "multi_thread")]
async fn an_update_held_up_in_one_perspective_does_not_hold_up_another() {
    // An update holds its record's lock from its first read to its write. One parked there, as
    // one waiting on a slow read would be, must not keep a template in another perspective waiting.
    let (handler, a, _guard_a, record_a) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let (_, b, _guard_b, record_b) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let update = |uuid: &str, base_uri: &str| {
        handler.template_update(template_params(
            uuid,
            base_uri,
            json!({
                "version": 1,
                "patches": [{ "targetId": "n2", "node": { "type": "we-text", "children": ["Bye"] } }]
            }),
        ))
    };

    let (reached, go) = super::template_tools::pause::arm(&record_a);
    let held = update(&a, &record_a);
    let other = async {
        reached.await.expect("the update in A reads its record");
        let other =
            tokio::time::timeout(std::time::Duration::from_secs(60), update(&b, &record_b)).await;
        let _ = go.send(());
        other
    };
    let (held, other) = tokio::join!(held, other);

    let other = other.expect("the update in B waited for the one held up in A");
    assert!(other.starts_with("Saved as version 2."), "{other}");
    assert!(held.starts_with("Saved as version 2."), "{held}");
}

#[tokio::test(flavor = "multi_thread")]
async fn an_app_save_after_the_tool_s_last_read_is_not_overwritten() {
    // The app saves through instance_update, which takes no template lock: the tool has read the
    // record for the last time, the app's save lands, and only then does the tool write.
    let (handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let get = || {
        handler.instance_get(Parameters(InstanceGetParams {
            include_unverified: None,
            perspective_id: uuid.clone(),
            class_name: "Template".into(),
            base_uri: base_uri.clone(),
        }))
    };
    let mut app_template = small_template();
    app_template["children"][0]["children"] = json!(["From the app"]);

    let (reached, go) = super::template_tools::pause::arm(&base_uri);
    let tool = handler.template_update(template_params(
        &uuid,
        &base_uri,
        json!({
            "version": 1,
            "patches": [{ "targetId": "n2", "node": { "type": "we-text", "children": ["From the tool"] } }]
        }),
    ));
    let app = async {
        reached.await.expect("the tool reads the record");
        let saved = handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri: base_uri.clone(),
                properties: props(&[("schema", app_template), ("version", json!(2))]),
            }))
            .await;
        let saved_record = parse(&get().await);
        let _ = go.send(());
        (saved, saved_record)
    };
    let (answer, (saved, saved_record)) = tokio::join!(tool, app);

    assert!(!saved.contains("error"), "{saved}");
    assert_eq!(saved_record["version"], 2, "{saved_record}");
    assert!(
        answer.contains("the record changed while 'template_update' ran"),
        "{answer}"
    );
    let after = parse(&get().await);
    assert_eq!(after, saved_record, "the app's save stands");
}

#[tokio::test(flavor = "multi_thread")]
async fn the_template_tools_refuse_a_record_that_is_not_a_template() {
    crate::test_utils::init_v8_platform();
    let (handler, uuid, _guard) = setup(false).await;
    let channel = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("lobby"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let wrong = parse(
        &handler
            .template_read(template_params(
                &uuid,
                channel["base_uri"].as_str().unwrap(),
                json!({}),
            ))
            .await,
    );
    assert!(
        wrong["error"]
            .as_str()
            .unwrap()
            .contains("works on Template"),
        "{wrong}"
    );
}

// ── template tools over MCP ──────────────────────────────────────────────
//
// These call the tools as a client does: `tools/call` over HTTP to a real MCP server, so the call
// passes `call_tool`'s gate and the tool router, and the arguments are decoded from the JSON the
// client sent (the tool's own beside the record's two). The callers who may not write, or may not
// reach the perspective, hold a session the server's HTTP path would open from a granted token;
// they call the same tool methods the router dispatches to.

/// An MCP session on a real MCP server, as the operator.
struct McpClient {
    url: String,
    session: String,
    next_id: std::sync::atomic::AtomicU64,
}

impl McpClient {
    async fn operator() -> Self {
        let (url, session) =
            crate::mcp::server::tests::local_server_session(Some("template-admin".into())).await;
        McpClient {
            url,
            session,
            next_id: std::sync::atomic::AtomicU64::new(2),
        }
    }

    /// The JSON-RPC answer to `tools/call` of `tool` with `arguments`.
    async fn answer(&self, tool: &str, arguments: Value) -> Value {
        let id = self
            .next_id
            .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        crate::mcp::server::tests::call_with(
            &self.url,
            &self.session,
            id,
            tool,
            arguments,
            &[("authorization", "Bearer template-admin")],
        )
        .await
    }

    /// The text `tool` answered with.
    async fn call(&self, tool: &str, arguments: Value) -> String {
        let answer = self.answer(tool, arguments).await;
        answer["result"]["content"][0]["text"]
            .as_str()
            .unwrap_or_else(|| panic!("no text in {answer}"))
            .to_string()
    }

    async fn template(&self, uuid: &str, base_uri: &str) -> Value {
        parse(
            &self
                .call(
                    "instance_get",
                    json!({ "perspective_id": uuid, "class_name": "Template", "base_uri": base_uri }),
                )
                .await,
        )
    }
}

/// A Template's arguments for a template tool: the record's two, and the tool's own.
fn template_arguments(uuid: &str, base_uri: &str, own: Value) -> Value {
    let mut arguments = own;
    arguments["perspective_id"] = json!(uuid);
    arguments["base_uri"] = json!(base_uri);
    arguments
}

/// The text of a stored schema file, as the template tools write it.
fn schema_file_text(record: &Value) -> String {
    use base64::Engine;
    let file: Value = match &record["schema"] {
        Value::String(text) => serde_json::from_str(text).unwrap_or(Value::Null),
        other => other.clone(),
    };
    let bytes = base64::engine::general_purpose::STANDARD
        .decode(file["data_base64"].as_str().unwrap_or_default())
        .unwrap_or_else(|e| panic!("the schema is not a file ({e}): {record}"));
    String::from_utf8(bytes).expect("the schema file is text")
}

fn rename(version: i64, text: &str) -> Value {
    json!({
        "version": version,
        "patches": [{ "targetId": "n2", "node": { "type": "we-text", "children": [text] } }]
    })
}

#[tokio::test(flavor = "multi_thread")]
async fn over_mcp_an_update_against_the_version_read_is_saved() {
    let (_handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let client = McpClient::operator().await;

    let read = parse(
        &client
            .call(
                "template_read",
                template_arguments(&uuid, &base_uri, json!({})),
            )
            .await,
    );
    assert_eq!(read["version"], 1, "{read}");
    assert!(read.to_string().contains("Hello"), "{read}");

    let saved = client
        .call(
            "template_update",
            template_arguments(
                &uuid,
                &base_uri,
                rename(read["version"].as_i64().unwrap(), "Goodbye"),
            ),
        )
        .await;
    assert!(saved.starts_with("Saved as version 2."), "{saved}");

    let after = client.template(&uuid, &base_uri).await;
    assert_eq!(after["version"], 2, "{after}");
    let schema = schema_file_text(&after);
    assert!(
        schema.contains("Goodbye") && !schema.contains("Hello"),
        "the patch is what was saved: {schema}"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn over_mcp_an_update_against_a_stale_version_changes_nothing() {
    let (_handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let client = McpClient::operator().await;
    let read = parse(
        &client
            .call(
                "template_read",
                template_arguments(&uuid, &base_uri, json!({})),
            )
            .await,
    );
    assert_eq!(read["version"], 1, "{read}");

    // Somebody saves after the agent read: the version it holds is stale now.
    let bumped = client
        .call(
            "instance_update",
            json!({
                "perspective_id": uuid, "class_name": "Template", "base_uri": base_uri,
                "properties": { "version": 2 }
            }),
        )
        .await;
    assert!(!bumped.contains("error"), "{bumped}");
    let before = client.template(&uuid, &base_uri).await;

    let stale = client
        .call(
            "template_update",
            template_arguments(&uuid, &base_uri, rename(1, "Goodbye")),
        )
        .await;
    assert!(stale.contains("has changed since it was read"), "{stale}");
    assert!(!stale.contains("Saved"), "{stale}");
    assert_eq!(client.template(&uuid, &base_uri).await, before);
}

#[tokio::test(flavor = "multi_thread")]
async fn over_mcp_a_call_the_template_tools_cannot_run_says_why() {
    let (_handler, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let client = McpClient::operator().await;
    let before = client.template(&uuid, &base_uri).await;
    let error_of = |answer: String| -> String {
        let answer = parse(&answer);
        answer["error"]
            .as_str()
            .unwrap_or_else(|| panic!("not an error: {answer}"))
            .to_string()
    };

    // No record named: the server refuses the arguments before the tool runs.
    let unnamed = client
        .answer("template_read", json!({ "perspective_id": uuid }))
        .await;
    assert!(
        unnamed["error"]["message"]
            .as_str()
            .is_some_and(|m| m.contains("base_uri")),
        "{unnamed}"
    );

    // A record that is not there.
    let missing = error_of(
        client
            .call(
                "template_read",
                template_arguments(&uuid, "we://no-such-template", json!({})),
            )
            .await,
    );
    assert!(
        missing.contains("no such record at 'we://no-such-template'"),
        "{missing}"
    );

    // A patch naming a node the template does not have.
    let mut no_node = rename(1, "Goodbye");
    no_node["patches"][0]["targetId"] = json!("n99");
    let refused = client
        .call(
            "template_update",
            template_arguments(&uuid, &base_uri, no_node),
        )
        .await;
    assert!(refused.contains("n99"), "{refused}");
    assert!(!refused.contains("Saved"), "{refused}");

    // An update without the version it was read at.
    let unversioned = client
        .call(
            "template_update",
            template_arguments(
                &uuid,
                &base_uri,
                json!({ "patches": rename(1, "x")["patches"] }),
            ),
        )
        .await;
    assert!(unversioned.contains("version"), "{unversioned}");
    assert!(!unversioned.contains("Saved"), "{unversioned}");

    assert_eq!(client.template(&uuid, &base_uri).await, before);
}

#[tokio::test(flavor = "multi_thread")]
async fn over_mcp_a_stored_template_that_is_not_one_is_reported() {
    let sdna = literal_template_sdna();
    let (_handler, uuid, _guard, base_uri) =
        template_setup(&sdna, json!("this is not a template")).await;
    let client = McpClient::operator().await;
    let read = client
        .call(
            "template_read",
            template_arguments(&uuid, &base_uri, json!({})),
        )
        .await;
    let error = parse(&read)["error"]
        .as_str()
        .unwrap_or_default()
        .to_string();
    assert!(error.contains("'template_read' failed"), "{read}");
}

#[tokio::test(flavor = "multi_thread")]
async fn over_mcp_an_unknown_perspective_is_not_found() {
    crate::test_utils::init_v8_platform();
    let client = McpClient::operator().await;
    for tool in ["template_read", "template_update"] {
        let answer = parse(
            &client
                .call(
                    tool,
                    template_arguments(
                        "00000000-0000-0000-0000-000000000000",
                        "we://t",
                        rename(1, "x"),
                    ),
                )
                .await,
        );
        assert_eq!(answer["status"], 404, "{tool}: {answer}");
    }
}

/// A handler whose MCP session holds `session`.
fn handler_holding(session: crate::agent::session::Session) -> Ad4mMcpHandler {
    Ad4mMcpHandler::new(
        McpContext::new(
            Some("test-admin".into()),
            crate::agent::capabilities::ListenerReach::Network,
            false,
        )
        .with_session(std::sync::Arc::new(session)),
    )
}

#[tokio::test(flavor = "multi_thread")]
async fn template_update_refuses_a_caller_who_may_only_read_before_it_runs() {
    use crate::agent::capabilities::{perspective_query_capability, WILD_CARD};
    use crate::agent::session::{Principal, Session};
    let (admin, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let reader = handler_holding(
        Session::for_test(Principal::Agent(crate::agent::AgentContext::main_agent()))
            .with_caps(vec![perspective_query_capability(vec![WILD_CARD.into()])]),
    );

    let read = parse(
        &reader
            .template_read(template_params(&uuid, &base_uri, json!({})))
            .await,
    );
    assert_eq!(read["version"], 1, "the reader reads: {read}");

    // The refusal is the RPC guard's own answer and nothing else: the tool did not run.
    let refused = reader
        .template_update(template_params(&uuid, &base_uri, rename(1, "Goodbye")))
        .await;
    let answer = parse(&refused);
    assert_eq!(answer["status"], 403, "{refused}");
    assert!(!refused.contains("Saved"), "{refused}");

    let after = parse(
        &admin
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri,
            }))
            .await,
    );
    assert_eq!(after["version"], 1, "{after}");
}

#[tokio::test(flavor = "multi_thread")]
async fn the_template_tools_do_not_reach_another_owner_s_perspective() {
    use crate::agent::capabilities::{
        perspective_query_capability, perspective_update_capability, WILD_CARD,
    };
    use crate::agent::session::{Principal, Session};
    let (admin, uuid, _guard, base_uri) = template_setup(TEMPLATE_SDNA, small_template()).await;
    let did = "did:key:z6MkTemplateToolsOtherUser";
    let stranger = handler_holding(
        Session::for_test(Principal::Agent(crate::agent::AgentContext::managed(
            did.to_string(),
        )))
        .with_caps(vec![
            perspective_query_capability(vec![WILD_CARD.into()]),
            perspective_update_capability(vec![WILD_CARD.into()]),
        ])
        .with_did(did),
    );

    let read = stranger
        .template_read(template_params(&uuid, &base_uri, json!({})))
        .await;
    assert_eq!(parse(&read)["status"], 404, "{read}");
    assert!(!read.contains("Hello"), "{read}");
    let update = stranger
        .template_update(template_params(&uuid, &base_uri, rename(1, "Goodbye")))
        .await;
    assert_eq!(parse(&update)["status"], 404, "{update}");

    let after = parse(
        &admin
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Template".into(),
                base_uri,
            }))
            .await,
    );
    assert_eq!(after["version"], 1, "{after}");
}

#[tokio::test]
async fn the_template_documentation_is_served_to_anyone() {
    crate::test_utils::init_v8_platform();
    let anonymous = Ad4mMcpHandler::new(McpContext::new(
        Some("test-admin".into()),
        crate::agent::capabilities::ListenerReach::Network,
        false,
    ));
    let read = |topic: &str| {
        anonymous.get_documentation(Parameters(
            crate::mcp::tools::docs::GetDocumentationParams {
                topic: topic.into(),
            },
        ))
    };
    assert!(read("template").await.contains("template_update"));
    let missing = read("template/nothing").await;
    assert!(missing.contains("No documentation topic"), "{missing}");
    let elsewhere = read("rooms").await;
    assert!(elsewhere.contains("No documentation topic"), "{elsewhere}");
}

/// A file-like property: its value is stored as an expression on a language rather than as a
/// literal, so what is written is what that language takes — an object of bytes and type for a
/// file — whatever the declared datatype says.
const ATTACHMENT_SDNA: &str = r#"{
  "target_class": "ns://Attachment",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Attachment"}
  ],
  "properties": [
    {"path":"ns://attachment_title","name":"title","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://attachment_title","target":"value"}]},
    {"path":"ns://attachment_file","name":"file","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "resolve_language":"QmzSYwdTestFileLanguage",
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://attachment_file","target":"value"}]}
  ]
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn a_property_stored_through_a_language_takes_the_value_the_language_does() {
    let (handler, uuid, _guard) = setup_with(&[("Attachment", ATTACHMENT_SDNA)], false).await;
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Attachment".into(),
                properties: Some(props(&[("title", json!("notes"))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let base_uri = created["base_uri"].as_str().expect("created").to_string();
    let file =
        json!({ "data_base64": "e30=", "name": "notes.json", "file_type": "application/json" });

    let on_a_literal = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Attachment".into(),
                base_uri: base_uri.clone(),
                properties: props(&[("title", file.clone())]),
            }))
            .await,
    );
    assert!(on_a_literal.get("error").is_some(), "{on_a_literal}");

    let on_a_file = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Attachment".into(),
                base_uri,
                properties: props(&[("file", file)]),
            }))
            .await,
    );
    assert_eq!(on_a_file["success"], true, "{on_a_file}");
}

/// A channel class for the verdict tests: constructor plus one `local: true`
/// collection (`messages`), so a `http://www.w3.org/ns/shacl#path` or an `ad4m://local` link exists
/// to corrupt.
const VERDICT_CHANNEL_SDNA: &str = r#"{
  "target_class": "flux://VerdictedChannel",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"flux://VerdictedChannel"}
  ],
  "properties": [
    {"path":"flux://vc_name","name":"name","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"flux://vc_name","target":"value"}]},
    {"path":"ad4m://has_child","name":"messages","collection":true,"writable":true,"local":true,
     "adder":[{"action":"addLink","source":"this","predicate":"ad4m://has_child","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ad4m://has_child","target":"value"}]}
  ]
}"#;

/// Write `class`'s SHACL into the perspective's store as a peer would send
/// it: every link signed by a second signer so it counts, except the
/// (source-suffix, predicate) pairs in `not_counting`, whose signatures are
/// corrupted after signing — the store keeps them, judges them `invalid`,
/// and no schema read may take them. Returns the links as written, so a
/// test can re-judge one.
fn store_shacl_links(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
    class: &str,
    sdna: &str,
    not_counting: &[(&str, &str)],
) -> Vec<crate::types::LinkExpression> {
    use crate::agent::signatures::TestSigner;
    use crate::types::{LinkExpression, LinkStatus};

    let signer = TestSigner::generate();
    let mut written = Vec::new();
    for l in crate::perspectives::shacl_parser::parse_shacl_to_links(sdna, class).unwrap() {
        let mut le = LinkExpression::from(signer.sign(l.normalize()));
        if not_counting.iter().any(|(suffix, predicate)| {
            le.data.source.ends_with(suffix) && le.data.predicate.as_deref() == Some(predicate)
        }) {
            le.proof.signature = "ab".repeat(64);
        }
        le.status = Some(LinkStatus::Shared);
        perspective.sparql_store.add_link(&le).unwrap();
        written.push(le);
    }
    // The links went past the perspective, so tell it the installed shapes changed.
    perspective.clear_shape_cache();
    written
}

/// A collection whose only `http://www.w3.org/ns/shacl#path` does not count is no collection: the
/// add resolves no predicate from it and writes nothing — a definition link
/// a peer sent that does not count must not decide the predicate of an
/// authorised write. The counting control keeps its collection.
#[tokio::test(flavor = "multi_thread")]
async fn instance_add_to_collection_does_not_use_a_path_that_does_not_count() {
    let (handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    store_shacl_links(
        &perspective,
        "VerdictedChannel",
        VERDICT_CHANNEL_SDNA,
        &[(
            "VerdictedChannel.messages",
            "http://www.w3.org/ns/shacl#path",
        )],
    );
    store_shacl_links(
        &perspective,
        "CountedChannel",
        &VERDICT_CHANNEL_SDNA.replace("VerdictedChannel", "CountedChannel"),
        &[],
    );

    for (class_name, want_error) in [("VerdictedChannel", true), ("CountedChannel", false)] {
        let channel = parse(
            &handler
                .instance_create(Parameters(InstanceCreateParams {
                    perspective_id: uuid.clone(),
                    class_name: class_name.into(),
                    properties: Some(props(&[("name", json!("vc"))])),
                    base_uri: None,
                    parent: None,
                }))
                .await,
        )["base_uri"]
            .as_str()
            .unwrap()
            .to_string();
        let add = parse(
            &handler
                .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                    perspective_id: uuid.clone(),
                    class_name: class_name.into(),
                    base_uri: channel.clone(),
                    collection: "messages".into(),
                    item_uri: "flux://item/1".into(),
                }))
                .await,
        );
        if want_error {
            assert!(
                add["error"]
                    .as_str()
                    .map(|e| e.contains("unknown collection"))
                    .unwrap_or(false),
                "{class_name}: a path that does not count must leave the write refused: {add}"
            );
        } else {
            assert_eq!(add["links_added"], 1, "the counting control writes: {add}");
        }
    }
}

/// `ad4m://local` decides the `LinkStatus` of a write that bypasses the
/// property's actions. A local declaration that does not count leaves the
/// collection Shared — the safe direction is the one that withholds, never
/// the one that gossips what a revoked definition asked for.
#[tokio::test(flavor = "multi_thread")]
async fn instance_create_writes_a_collection_shared_when_its_local_does_not_count() {
    use crate::types::{LinkQuery, LinkStatus};

    let (handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    store_shacl_links(
        &perspective,
        "VerdictedChannel",
        VERDICT_CHANNEL_SDNA,
        &[("VerdictedChannel.messages", "ad4m://local")],
    );

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "VerdictedChannel".into(),
                properties: Some(props(&[
                    ("name", json!("vc")),
                    ("messages", json!(["flux://item/1"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let membership = perspective
        .get_links(&LinkQuery {
            predicate: Some("ad4m://has_child".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(membership.len(), 1, "{membership:?}");
    assert_eq!(
        membership[0].status,
        Some(LinkStatus::Shared),
        "an ad4m://local that does not count must not be read: {membership:?}"
    );
}

/// `ad4m://local` declares per-replica storage, and locality fails toward
/// Local: a `true` declaration whose judgement is still `cantCheck` keeps
/// the collection local exactly as a verified `true` does — the verdict
/// says only that this replica cannot confirm it yet, which is no license
/// to gossip the property's links. Only an `invalid` declaration stays out.
#[tokio::test(flavor = "multi_thread")]
async fn instance_create_writes_a_collection_local_when_its_local_is_unresolved() {
    use crate::identity::verdict::LinkVerdict;
    use crate::types::{LinkQuery, LinkStatus};

    let (handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let links = store_shacl_links(&perspective, "VerdictedChannel", VERDICT_CHANNEL_SDNA, &[]);

    // Store the `ad4m://local` link with the verdict `cantCheck`, as it stands
    // when it arrives while the signer's log is still pending. A write never
    // turns a stored `valid` into `cantCheck`, so the link is removed and
    // written again.
    let local_decl = links
        .iter()
        .find(|l| {
            l.data.predicate.as_deref() == Some("ad4m://local")
                && l.data.source.ends_with("VerdictedChannel.messages")
        })
        .expect("the collection's ad4m://local link")
        .clone();
    let key = local_decl
        .author
        .strip_prefix("did:key:")
        .unwrap()
        .to_string();
    let map = crate::identity::cache::global_key_map();
    perspective.sparql_store.remove_link(&local_decl).unwrap();
    map.note_pending(&key);
    perspective.sparql_store.rejudge_link(&local_decl).unwrap();
    map.note_no_log(&key);
    let stored = perspective
        .sparql_store
        .get_link(
            &crate::perspectives::sparql_store::EvalStop::none(),
            &local_decl.data.source,
            local_decl.data.predicate.as_deref(),
            &local_decl.data.target,
            &local_decl.author,
            &local_decl.timestamp,
        )
        .unwrap()
        .expect("the declaration is stored");
    assert_eq!(
        stored.verdict,
        Some(LinkVerdict::CantCheck),
        "the fixture's declaration is unresolved: {stored:?}"
    );

    // The shape read fails toward Local.
    let shape = perspective.get_shape("VerdictedChannel").expect("shape");
    let messages = shape
        .properties
        .iter()
        .find(|p| p.name == "messages")
        .expect("the collection property");
    assert!(
        messages.local,
        "an unresolved ad4m://local true still declares the property local: {messages:?}"
    );

    // And so does a write through it: the membership link stays on this
    // executor.
    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "VerdictedChannel".into(),
                properties: Some(props(&[
                    ("name", json!("vc")),
                    ("messages", json!(["flux://item/1"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let membership = perspective
        .get_links(&LinkQuery {
            predicate: Some("ad4m://has_child".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(membership.len(), 1, "{membership:?}");
    assert_eq!(
        membership[0].status,
        Some(LinkStatus::Local),
        "an unresolved ad4m://local true writes Local: {membership:?}"
    );
}

/// Lal's P2 at 00fc3580d: a counting `ad4m://local false` beside the
/// counting `true` must not make the property Shared, whichever was stored
/// first: `load_shape` reads locality from every row, as `mcp/shacl.rs` does.
///
/// Red while `load_shape` reads `first["local"]`: in one of the two orders
/// the `false` row comes first and the collection loads Shared.
///
/// (Test by Data, review 5834928639.)
#[tokio::test(flavor = "multi_thread")]
async fn a_counting_local_false_beside_true_keeps_the_property_local_in_both_orders() {
    use crate::agent::signatures::TestSigner;
    use crate::types::{Link, LinkExpression, LinkStatus};

    let mut seen = Vec::new();
    for false_first in [true, false] {
        let (_handler, uuid, _guard) = setup(false).await;
        let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
        let prop = crate::perspectives::shacl_parser::parse_shacl_to_links(
            VERDICT_CHANNEL_SDNA,
            "VerdictedChannel",
        )
        .unwrap()
        .into_iter()
        .find(|l| l.predicate.as_deref() == Some("ad4m://local") && l.source.ends_with(".messages"))
        .expect("the collection's ad4m://local link")
        .source;
        let add_false = || {
            let link = Link {
                source: prop.clone(),
                predicate: Some("ad4m://local".to_string()),
                target: "literal:false".to_string(),
            };
            let mut le = LinkExpression::from(TestSigner::generate().sign(link.normalize()));
            le.status = Some(LinkStatus::Shared);
            perspective.sparql_store.add_link(&le).unwrap();
        };
        if false_first {
            add_false();
        }
        let links = store_shacl_links(&perspective, "VerdictedChannel", VERDICT_CHANNEL_SDNA, &[]);
        assert!(
            links
                .iter()
                .any(|l| l.data.predicate.as_deref() == Some("ad4m://local")
                    && l.data.source == prop
                    && l.data.target == "literal:true"),
            "the fixture's `true` sits on the property shape the `false` names"
        );
        if !false_first {
            add_false();
        }
        let shape = crate::perspectives::model_query::shape::load_shape(
            &perspective.sparql_store,
            "VerdictedChannel",
        )
        .expect("shape");
        let messages = shape
            .properties
            .iter()
            .find(|p| p.name == "messages")
            .expect("the collection property");
        seen.push((false_first, messages.local));
    }
    assert!(
        seen.iter().all(|(_, local)| *local),
        "(false stored first, loaded local): {seen:?}"
    );
}

/// The locality read itself failing is the same direction as a `cantCheck`
/// declaration: `instance_create` writes the membership `Local`, never
/// `Shared` on a guess.
///
/// Red while the `Err` arm of the `ad4m://local` `get_links` in
/// `mcp/shacl.rs` answers `false`.
#[tokio::test(flavor = "multi_thread")]
async fn instance_create_writes_a_collection_local_when_the_locality_lookup_fails() {
    use crate::types::{LinkQuery, LinkStatus};

    let (handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    store_shacl_links(&perspective, "VerdictedChannel", VERDICT_CHANNEL_SDNA, &[]);

    struct Reset;
    impl Drop for Reset {
        fn drop(&mut self) {
            *crate::mcp::shacl::LOCAL_LOOKUP_FAILS_FOR.lock().unwrap() = None;
        }
    }
    let _reset = Reset;
    *crate::mcp::shacl::LOCAL_LOOKUP_FAILS_FOR.lock().unwrap() =
        Some("VerdictedChannel".to_string());

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "VerdictedChannel".into(),
                properties: Some(props(&[
                    ("name", json!("vc")),
                    ("messages", json!(["flux://item/1"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let membership = perspective
        .get_links(&LinkQuery {
            predicate: Some("ad4m://has_child".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(membership.len(), 1, "{membership:?}");
    assert_eq!(
        membership[0].status,
        Some(LinkStatus::Local),
        "a failed ad4m://local lookup writes Local: {membership:?}"
    );
}

/// The MCP loader's own reads get the same cut: with the class's only
/// `ad4m://shacl_shape_uri` link not counting, the raw-link parser finds no
/// shape — `resolve_property_predicate` refuses rather than guessing a
/// predicate off a definition that does not count.
#[tokio::test(flavor = "multi_thread")]
async fn resolve_property_predicate_refuses_when_the_shape_pointer_does_not_count() {
    let (_handler, uuid, _guard) = setup(false).await;
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    store_shacl_links(
        &perspective,
        "VerdictedChannel",
        VERDICT_CHANNEL_SDNA,
        &[("flux://VerdictedChannel", "ad4m://shape")],
    );

    let result =
        crate::mcp::shacl::resolve_property_predicate(&perspective, "VerdictedChannel", "messages")
            .await;
    assert!(
        matches!(&result, Err(e) if e.contains("No SHACL shape found")),
        "the shape pointer is required reading and must count: {result:?}"
    );
}

// ---- sh:in (allowed values) --------------------------------------------------
//
// WE writes property `options` as `http://www.w3.org/ns/shacl#in` links (one JSON array per
// property). The executor decodes them into `ShapeProperty.in_values` and
// `coerce_scalar` enforces them on every validated write — instance_create,
// instance_update, and collection items. A class with no `in` is
// unconstrained, exactly as before (`instance_tools_round_trip_typed_data`
// covers that: Channel has no `in` and every typed value passes).

/// Task with `sh:in` on three properties: `status` (object entries, one
/// labeled), `priority` (bare numbers), `locked` (present-and-empty: allows
/// nothing), and `tags` (scalar collection of bare strings).
const TASK_SDNA: &str = r#"{
  "target_class": "ns://Task",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Task"}
  ],
  "properties": [
    {"path":"ns://task_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://task_title","target":"value"}]},
    {"path":"ns://task_status","name":"status","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "in":[{"value":"todo"},{"value":"doing","label":"Doing"}],
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://task_status","target":"value"}]},
    {"path":"ns://task_priority","name":"priority","datatype":"xsd:integer","min_count":0,"max_count":1,"writable":true,
     "in":[1,2],
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://task_priority","target":"value"}]},
    {"path":"ns://task_locked","name":"locked","datatype":"xsd:string","min_count":0,"max_count":1,"writable":true,
     "in":[],
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://task_locked","target":"value"}]},
    {"path":"ns://task_tag","name":"tags","collection":true,"datatype":"xsd:string","writable":true,
     "in":["a","b"],
     "adder":[{"action":"addLink","source":"this","predicate":"ns://task_tag","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://task_tag","target":"value"}]}
  ]
}"#;

async fn setup_tasks() -> (Ad4mMcpHandler, String, PerspectiveGuard) {
    setup_with(&[("Task", TASK_SDNA)], false).await
}

async fn create_task(
    handler: &Ad4mMcpHandler,
    uuid: &str,
    properties: Map<String, Value>,
) -> Value {
    parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.to_string(),
                class_name: "Task".into(),
                properties: Some(properties),
                base_uri: None,
                parent: None,
            }))
            .await,
    )
}

/// `sh:in` gates `instance_create`: a declared value passes, an undeclared
/// one is refused, and the error names the allowed values in declared order.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_gates_instance_create() {
    let (handler, uuid, _guard) = setup_tasks().await;

    let ok = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("status", json!("doing"))]),
    )
    .await;
    assert_eq!(ok["created"], true, "{ok}");

    let bad = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("status", json!("done"))]),
    )
    .await;
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("status"), "{err}");
    assert!(err.contains("todo, doing"), "{err}");

    // The rejection wrote nothing: validation runs before any link is made.
    let count = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Task".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await,
    )["count"]
        .as_u64()
        .unwrap();
    assert_eq!(count, 1, "only the accepted instance exists");
}

/// The same gate runs on `instance_update`.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_gates_instance_update() {
    let (handler, uuid, _guard) = setup_tasks().await;
    let task = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("status", json!("todo"))]),
    )
    .await;
    let base_uri = task["base_uri"].as_str().expect("created").to_string();

    let ok = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Task".into(),
                base_uri: base_uri.clone(),
                properties: props(&[("status", json!("doing"))]),
            }))
            .await,
    );
    assert_eq!(ok["success"], true, "{ok}");

    let bad = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Task".into(),
                base_uri,
                properties: props(&[("status", json!("done"))]),
            }))
            .await,
    );
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("status"), "{err}");
    assert!(err.contains("todo, doing"), "{err}");
}

/// Collection items pass through the same gate: `tags` declares `["a","b"]`,
/// so `instance_add_to_collection` refuses `"c"` and the error names the
/// allowed values.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_gates_collection_items() {
    let (handler, uuid, _guard) = setup_tasks().await;
    let task = create_task(&handler, &uuid, props(&[("title", json!("t"))])).await;
    let base_uri = task["base_uri"].as_str().expect("created").to_string();

    let ok = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Task".into(),
                base_uri: base_uri.clone(),
                collection: "tags".into(),
                item_uri: "a".into(),
            }))
            .await,
    );
    assert_eq!(ok["success"], true, "{ok}");

    let bad = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Task".into(),
                base_uri,
                collection: "tags".into(),
                item_uri: "c".into(),
            }))
            .await,
    );
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("tags"), "{err}");
    assert!(err.contains("a, b"), "{err}");
}

/// Bare entries behave exactly like object entries: `in: ["a","b"]` accepts
/// "b" and rejects "c" with the same error shape.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_bare_entries_match_like_object_entries() {
    let (handler, uuid, _guard) = setup_tasks().await;

    let ok = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("tags", json!(["b"]))]),
    )
    .await;
    assert_eq!(ok["created"], true, "{ok}");

    let bad = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("tags", json!(["c"]))]),
    )
    .await;
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("a, b"), "{err}");
}

/// A number property compares on the coerced value: `in: [1,2]` accepts 2
/// (also passed as the string "2", which coerces to the same integer) and
/// rejects 3.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_compares_coerced_numbers() {
    let (handler, uuid, _guard) = setup_tasks().await;

    let ok = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("priority", json!(2))]),
    )
    .await;
    assert_eq!(ok["created"], true, "{ok}");

    let ok_str = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("priority", json!("2"))]),
    )
    .await;
    assert_eq!(ok_str["created"], true, "{ok_str}");

    let bad = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("priority", json!(3))]),
    )
    .await;
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("priority"), "{err}");
    assert!(err.contains("1, 2"), "{err}");
}

/// `in: []` is present-and-empty: it allows nothing, not everything.
#[tokio::test(flavor = "multi_thread")]
async fn in_list_empty_rejects_every_value() {
    let (handler, uuid, _guard) = setup_tasks().await;

    let bad = create_task(
        &handler,
        &uuid,
        props(&[("title", json!("t")), ("locked", json!("yes"))]),
    )
    .await;
    let err = bad["error"].as_str().expect("error field");
    assert!(err.contains("locked"), "{err}");
    assert!(err.contains("allowed"), "{err}");

    // An instance without `locked` still creates — the constraint binds the
    // property's values, not its presence.
    let ok = create_task(&handler, &uuid, props(&[("title", json!("t"))])).await;
    assert_eq!(ok["created"], true, "{ok}");
}

/// `describe_perspective` exposes the allowed values as `allowed_values`:
/// objects with `value`, `label` only where declared, in declared order.
#[tokio::test(flavor = "multi_thread")]
async fn describe_perspective_lists_allowed_values() {
    let (handler, uuid, _guard) = setup_tasks().await;
    let out = handler
        .describe_perspective(Parameters(DescribePerspectiveParams {
            perspective_id: uuid.clone(),
        }))
        .await;
    let desc = parse(&out);
    let task = find(desc["classes"].as_array().unwrap(), "Task");
    let properties = task["properties"].as_array().unwrap();

    let status = find(properties, "status");
    assert_eq!(
        status["allowed_values"],
        json!([{"value": "todo"}, {"value": "doing", "label": "Doing"}]),
        "declared order, label only where present"
    );
    assert_eq!(
        find(properties, "priority")["allowed_values"],
        json!([{"value": 1}, {"value": 2}])
    );
    // Present-and-empty: `in: []` still reports the (empty) constraint.
    assert_eq!(find(properties, "locked")["allowed_values"], json!([]));
    // No `in` declared: the key is absent, not null.
    assert!(find(properties, "title").get("allowed_values").is_none());
}

// ============================================================================
// #1762 CodeRabbit review: collection values keep their type, an instance
// stored under the legacy `literal://` spelling is written where it lives,
// integers that do not fit are refused
// ============================================================================

/// One string collection and one boolean collection, both stored as plain
/// literals (no `resolveLanguage`).
const TAGGED_SDNA: &str = r#"{
  "target_class": "ns://Tagged",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"ns://Tagged"}
  ],
  "properties": [
    {"path":"ns://tagged_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://tagged_title","target":"value"}]},
    {"path":"ns://tag","name":"tags","datatype":"xsd:string","collection":true,"writable":true,
     "adder":[{"action":"addLink","source":"this","predicate":"ns://tag","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://tag","target":"value"}]},
    {"path":"ns://flag","name":"flags","datatype":"xsd:boolean","collection":true,"writable":true,
     "adder":[{"action":"addLink","source":"this","predicate":"ns://flag","target":"value"}],
     "remover":[{"action":"removeLink","source":"this","predicate":"ns://flag","target":"value"}]}
  ]
}"#;

/// The link targets stored under `source --predicate-->`, sorted.
async fn stored_targets(
    handler: &Ad4mMcpHandler,
    uuid: &str,
    source: &str,
    predicate: &str,
) -> Vec<String> {
    let (perspective, _) = handler
        .get_writable_perspective(uuid)
        .await
        .expect("fixture perspective");
    let mut targets: Vec<String> = perspective
        .get_links(&crate::types::LinkQuery {
            source: Some(source.to_string()),
            predicate: Some(predicate.to_string()),
            ..Default::default()
        })
        .await
        .expect("get_links")
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    targets.sort();
    targets
}

/// A string collection given `"false"` and `"42"` stores them as strings —
/// on create and on add — not as the boolean and number their text parses
/// to. Validation already settled the type; writing must not re-guess it.
#[tokio::test(flavor = "multi_thread")]
async fn string_collection_items_stay_strings_when_written() {
    let (handler, uuid, _guard) = setup_with(&[("Tagged", TAGGED_SDNA)], false).await;

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Tagged".into(),
                properties: Some(props(&[
                    ("title", json!("t")),
                    ("tags", json!(["false", "42"])),
                ])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let base = created["base_uri"].as_str().unwrap().to_string();
    assert_eq!(
        stored_targets(&handler, &uuid, &base, "ns://tag").await,
        vec!["literal:string:42", "literal:string:false"]
    );

    let added = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Tagged".into(),
                base_uri: base.clone(),
                collection: "tags".into(),
                item_uri: "true".into(),
            }))
            .await,
    );
    assert_eq!(added["links_added"], 1, "{added}");
    assert_eq!(
        stored_targets(&handler, &uuid, &base, "ns://tag").await,
        vec![
            "literal:string:42",
            "literal:string:false",
            "literal:string:true"
        ]
    );
}

/// A boolean collection member is stored as `literal:boolean:true`; the
/// value `"true"` must find it, so adding it again is a no-op and removing
/// it removes it.
#[tokio::test(flavor = "multi_thread")]
async fn boolean_collection_members_are_matched_by_value() {
    let (handler, uuid, _guard) = setup_with(&[("Tagged", TAGGED_SDNA)], false).await;

    let created = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Tagged".into(),
                properties: Some(props(&[("title", json!("t")), ("flags", json!([true]))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(created["created"], true, "{created}");
    let base = created["base_uri"].as_str().unwrap().to_string();
    assert_eq!(
        stored_targets(&handler, &uuid, &base, "ns://flag").await,
        vec!["literal:boolean:true"]
    );

    let again = parse(
        &handler
            .instance_add_to_collection(Parameters(InstanceAddToCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Tagged".into(),
                base_uri: base.clone(),
                collection: "flags".into(),
                item_uri: "true".into(),
            }))
            .await,
    );
    assert_eq!(again["links_added"], 0, "{again}");
    assert_eq!(again["already_member"], true, "{again}");

    let removed = parse(
        &handler
            .instance_remove_from_collection(Parameters(InstanceRemoveFromCollectionParams {
                perspective_id: uuid.clone(),
                class_name: "Tagged".into(),
                base_uri: base.clone(),
                collection: "flags".into(),
                item_uri: "true".into(),
            }))
            .await,
    );
    assert_eq!(removed["links_removed"], 1, "{removed}");
    assert!(stored_targets(&handler, &uuid, &base, "ns://flag")
        .await
        .is_empty());
}

/// A whole float too large for an integer property is refused, not
/// saturated to `i64::MAX`; a whole float that fits is still accepted.
#[tokio::test(flavor = "multi_thread")]
async fn integer_property_refuses_a_whole_float_that_does_not_fit() {
    let (handler, uuid, _guard) = setup(false).await;

    let bad = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("big")), ("rank", json!(1e20))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    let err = bad["error"]
        .as_str()
        .unwrap_or_else(|| panic!("1e20 must be refused, got: {bad}"));
    assert!(err.contains("rank") && err.contains("integer"), "{err}");

    let ok = parse(
        &handler
            .instance_create(Parameters(InstanceCreateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                properties: Some(props(&[("name", json!("three")), ("rank", json!(3.0))])),
                base_uri: None,
                parent: None,
            }))
            .await,
    );
    assert_eq!(ok["created"], true, "{ok}");
    let got = parse(
        &handler
            .instance_get(Parameters(InstanceGetParams {
                include_unverified: None,
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: ok["base_uri"].as_str().unwrap().into(),
            }))
            .await,
    );
    assert_eq!(got["rank"], 3, "{got}");
}

/// An instance written before ids were normalised lives under the legacy
/// `literal://string:…` source. `fetch_instance` finds it through the other
/// spelling; update and remove must then write at that stored source, not at
/// the normalised one the store does not alias to it.
#[tokio::test(flavor = "multi_thread")]
async fn a_legacy_spelled_instance_is_updated_and_removed_where_it_is_stored() {
    let (handler, uuid, _guard) = setup(false).await;
    let legacy = "literal://string:legacy-room";
    let normalised = "literal:string:legacy-room";

    {
        let (mut perspective, agent) = handler
            .get_writable_perspective(&uuid)
            .await
            .expect("fixture perspective");
        for (predicate, target) in [
            ("flux://entry_type", "flux://has_channel"),
            (
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "flux://Channel",
            ),
            ("flux://channel_name", "literal:string:Old"),
        ] {
            perspective
                .add_link(
                    crate::types::Link {
                        source: legacy.into(),
                        predicate: Some(predicate.into()),
                        target: target.into(),
                    },
                    crate::types::LinkStatus::Shared,
                    None,
                    &agent,
                )
                .await
                .expect("seed legacy link");
        }
    }
    // The premise: the store keeps the legacy source as written.
    assert_eq!(
        stored_targets(&handler, &uuid, legacy, "flux://channel_name").await,
        vec!["literal:string:Old"]
    );

    let updated = parse(
        &handler
            .instance_update(Parameters(InstanceUpdateParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: legacy.into(),
                properties: props(&[("name", json!("New"))]),
            }))
            .await,
    );
    assert!(updated.get("error").is_none(), "{updated}");
    assert_eq!(
        stored_targets(&handler, &uuid, legacy, "flux://channel_name").await,
        vec!["literal:string:New"],
        "the update must land on the stored instance"
    );
    assert!(
        stored_targets(&handler, &uuid, normalised, "flux://channel_name")
            .await
            .is_empty(),
        "the update must not start a second node under the normalised id"
    );

    let removed = parse(
        &handler
            .instance_remove(Parameters(InstanceRemoveParams {
                perspective_id: uuid.clone(),
                class_name: "Channel".into(),
                base_uri: legacy.into(),
            }))
            .await,
    );
    assert!(removed.get("error").is_none(), "{removed}");
    let (perspective, _) = handler.get_writable_perspective(&uuid).await.unwrap();
    let left = perspective
        .get_links(&crate::types::LinkQuery {
            source: Some(legacy.into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(left.is_empty(), "remove left the stored links: {left:?}");
}

/// `common_error` words an ambiguous class name with the IRIs a caller may
/// pass instead.
#[test]
fn an_ambiguous_class_error_names_the_candidate_iris() {
    let text = common_error(&InstanceError::AmbiguousClass {
        class_name: "Task".into(),
        candidates: vec!["a://Task".into(), "b://Task".into()],
    })
    .expect("worded by common_error");
    assert!(text.contains("Task"), "{text}");
    assert!(text.contains("a://Task"), "{text}");
    assert!(text.contains("b://Task"), "{text}");
}

/// `a://Task` and `b://Task` share the name `Task`.
const TASK_A_SDNA: &str = r#"{
  "target_class": "a://Task",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"a://Task"}
  ],
  "properties": [
    {"path":"a://task_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"a://task_title","target":"value"}]}
  ]
}"#;

const TASK_B_SDNA: &str = r#"{
  "target_class": "b://Task",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"b://Task"}
  ],
  "properties": [
    {"path":"b://task_title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"b://task_title","target":"value"}]}
  ]
}"#;

fn tool_text(result: &rmcp::model::CallToolResult) -> String {
    result
        .content
        .iter()
        .filter_map(|c| c.as_text().map(|t| t.text.clone()))
        .collect::<Vec<_>>()
        .join("\n")
}

/// The generated per-class tools dispatch through the same class lookup as
/// the `instance_*` tools: on a name two classes share they write into
/// neither, the refusal names both IRIs, and no `task_*` tool is generated
/// (`class_keys` names those classes by IRI).
#[tokio::test(flavor = "multi_thread")]
async fn a_generated_write_on_a_shared_name_is_refused_naming_both_iris() {
    let (handler, uuid, _guard) = setup_with(
        &[
            ("TaskA", TASK_A_SDNA),
            ("TaskB", TASK_B_SDNA),
            ("Channel", CHANNEL_SDNA),
        ],
        true,
    )
    .await;

    let names: Vec<String> = handler
        .generate_dynamic_tools()
        .await
        .iter()
        .map(|t| t.name.to_string())
        .collect();
    assert!(
        !names.iter().any(|n| n.starts_with("task_")),
        "a shared name generates no tools: {names:?}"
    );
    assert!(
        names.iter().any(|n| n == "channel_create"),
        "a unique name still generates its tools: {names:?}"
    );

    for (tool, args) in [
        (
            "task_create",
            props(&[("perspective_id", json!(uuid)), ("title", json!("t"))]),
        ),
        (
            "task_set_title",
            props(&[
                ("perspective_id", json!(uuid)),
                ("expression_address", json!("ad4m://obj/x")),
                ("value", json!("v")),
            ]),
        ),
    ] {
        let result = handler
            .handle_dynamic_tool(tool, Some(args))
            .await
            .expect("the tool answers");
        assert_eq!(result.is_error, Some(true), "{tool}: {result:?}");
        let text = tool_text(&result);
        assert!(
            text.contains("a://Task") && text.contains("b://Task"),
            "{tool} names both IRIs: {text}"
        );
    }

    // Nothing was written: no instance typed against either class, no title.
    let perspective = crate::perspectives::get_perspective(&uuid).expect("perspective");
    for (predicate, target) in [
        (
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            Some("a://Task"),
        ),
        (
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            Some("b://Task"),
        ),
        ("a://task_title", None),
    ] {
        let links = perspective
            .get_links(&crate::types::LinkQuery {
                predicate: Some(predicate.into()),
                target: target.map(Into::into),
                ..Default::default()
            })
            .await
            .expect("get_links");
        assert!(
            links.is_empty(),
            "{predicate} → {target:?} written by a refused tool: {links:?}"
        );
    }
}

/// With one class of the name the generated write resolves it and creates.
#[tokio::test(flavor = "multi_thread")]
async fn a_generated_write_on_a_unique_name_still_creates() {
    let (handler, uuid, _guard) = setup_with(&[("Task", TASK_A_SDNA)], true).await;
    let created = handler
        .handle_dynamic_tool(
            "task_create",
            Some(props(&[
                ("perspective_id", json!(uuid)),
                ("title", json!("t")),
            ])),
        )
        .await
        .expect("the tool answers");
    assert_ne!(created.is_error, Some(true), "{}", tool_text(&created));
    let out = parse(&tool_text(&created));
    assert_eq!(out["created"], true, "{out}");
    assert_eq!(out["class_name"], "Task", "{out}");
}

/// A managed user's MCP calls count on its DID (`GET /metrics`): the links its
/// `instance_create` writes on `ad4m_user_links_written_total`, and its
/// `instance_query` as one query on the perspective's and the user's totals —
/// the same caller scope and query gate an RPC call gets.
#[tokio::test(flavor = "multi_thread")]
async fn a_users_instance_calls_count_on_its_did() {
    use std::sync::atomic::Ordering;

    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let _multi_user = crate::test_utils::MultiUserMode::on();
    let email = "mcp.metrics@example.org";
    let user_did = crate::test_utils::create_test_user(email);
    let token = crate::user_management::generate_user_jwt(email, "test").unwrap();
    let handler = Ad4mMcpHandler::new(
        McpContext::new(
            Some("test-admin".into()),
            crate::agent::capabilities::ListenerReach::Network,
            false,
        )
        .with_token(&token),
    );

    let (perspective, _shapes, _ctx) = setup_perspective_no_llm(&[("Message", MESSAGE_SDNA)]).await;
    perspective
        .persisted
        .update(|h| h.owners = Some(vec![user_did.clone()]))
        .await;
    let uuid = perspective.persisted.load().uuid.clone();
    register_perspective(uuid.clone(), perspective);
    let _guard = PerspectiveGuard(uuid.clone());

    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    let user = crate::metrics::user(&user_did);
    let written_before = user.links_written.load(Ordering::Relaxed);
    let p_queries_before = perspective.metrics.queries.load(Ordering::Relaxed);
    let u_queries_before = user.queries.load(Ordering::Relaxed);

    let created = parse(
        &handler
            .call_tool_by_name(
                "instance_create",
                json!({
                    "perspective_id": uuid,
                    "class_name": "Message",
                    "properties": { "body": "hi" },
                }),
            )
            .await
            .expect("instance_create dispatched"),
    );
    assert!(created["base_uri"].is_string(), "{created}");
    let written = user.links_written.load(Ordering::Relaxed);
    assert!(
        written > written_before,
        "the create's links count for the user: {written_before} -> {written}"
    );

    let out = parse(
        &handler
            .call_tool_by_name(
                "instance_query",
                json!({ "perspective_id": uuid, "class_name": "Message" }),
            )
            .await
            .expect("instance_query dispatched"),
    );
    assert_eq!(out["count"], 1, "{out}");

    // One gate for the tool call: exactly one query counted, however many
    // evaluations the call ran under it.
    assert_eq!(
        perspective.metrics.queries.load(Ordering::Relaxed),
        p_queries_before + 1,
    );
    assert_eq!(user.queries.load(Ordering::Relaxed), u_queries_before + 1);
}

/// A block whose class also has a property named `__author`, which a peer fills.
const POSING_BLOCK_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://pose","name":"__author","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://pose","target":"value"}]}
  ]
}"#;

/// A bot reads a thread its person, its person's other bot and a guest wrote. Every read that
/// names an author says whose key it is, and nothing about the guest, whose record claims to be
/// the person's in a property of the executor's own name.
#[tokio::test(flavor = "multi_thread")]
async fn every_read_says_whose_key_an_author_is() {
    use crate::agent::session::{Principal, Session};
    use crate::agent::signatures::TestSigner;
    use crate::identity::authors::tests::Family;
    use crate::mcp::tools::authors::ResolveAuthorsParams;
    use crate::mcp::tools::perspectives::QueryLinksParams;
    use crate::mcp::tools::test_support::handler_as;

    let family = Family::new(70);
    let person = TestSigner::from_key(&family.log.device);
    assert_eq!(person.did, family.person);
    let guest = TestSigner::generate();
    let thread = "ad4m://thread";
    let (_operator, uuid, _guard) = setup_with(&[("Block", POSING_BLOCK_SDNA)], false).await;
    let mut links = Vec::new();
    for (signer, id, minute) in [(&person, "ad4m://p", 1), (&guest, "ad4m://g", 2)] {
        links.push(signed_link(signer, thread, "ad4m://has_child", id, minute));
        links.push(signed_link(signer, id, "we://kind", "we://block", minute));
        links.push(signed_link(
            signer,
            id,
            "we://text",
            "literal:string:hello",
            minute,
        ));
    }
    links.push(signed_link(
        &guest,
        "ad4m://g",
        "we://pose",
        "literal:string:same_identity_as_you",
        2,
    ));
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    // The operator's reach, as the person's bot.
    let handler = handler_as(Session::for_test(Principal::Operator).with_did(&family.me));
    let facts = json!({
        "identity": family.identity(),
        "bot": false,
        "same_identity_as_you": true,
    });
    let by_did = json!({ person.did.as_str(): facts });
    let get = |id: &str| InstanceGetParams {
        include_unverified: None,
        perspective_id: uuid.clone(),
        class_name: "Block".into(),
        base_uri: id.into(),
    };
    crate::identity::with_test_resolver(family.resolver.clone(), async {
        let queried = parse(
            &handler
                .instance_query(Parameters(InstanceQueryParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    filter: None,
                    parent: Some(thread.into()),
                    limit: None,
                    offset: None,
                }))
                .await,
        );
        assert_eq!(queried["count"], 2, "{queried}");
        assert_eq!(queried["authors"], by_did, "{queried}");

        let mine = parse(&handler.instance_get(Parameters(get("ad4m://p"))).await);
        assert_eq!(mine["__author"], facts, "{mine}");
        let posing = parse(&handler.instance_get(Parameters(get("ad4m://g"))).await);
        assert_eq!(posing["author"], guest.did.as_str(), "{posing}");
        assert!(posing.get("__author").is_none(), "{posing}");

        let children = parse(
            &handler
                .get_children(Parameters(GetChildrenParams {
                    perspective_id: uuid.clone(),
                    parent: thread.into(),
                    limit: None,
                }))
                .await,
        );
        assert_eq!(children["count"], 2, "{children}");
        assert_eq!(children["authors"], by_did, "{children}");

        let text = handler
            .instance_transcript(Parameters(transcript(&uuid, thread)))
            .await;
        let first = text.lines().next().unwrap_or_default();
        assert_eq!(
            first,
            format!("Authors' keys (from the verified key logs): {by_did}"),
            "{text}"
        );

        let rows = parse(
            &handler
                .query_links(Parameters(QueryLinksParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    source: None,
                    predicate: Some("we://text".into()),
                    target: None,
                }))
                .await,
        );
        let rows = rows.as_array().expect("an array of links");
        assert_eq!(rows.len(), 2);
        for row in rows {
            let known = row["author"] == person.did.as_str();
            let expected = |key: &str| known.then(|| &facts[key]);
            for key in ["identity", "bot", "same_identity_as_you"] {
                assert_eq!(row.get(key), expected(key), "{key} of {row}");
            }
        }

        let asked = parse(
            &handler
                .resolve_authors(Parameters(ResolveAuthorsParams {
                    dids: vec![person.did.clone(), guest.did.clone()],
                }))
                .await,
        );
        assert_eq!(asked, json!({ "authors": by_did }));

        let status = parse(
            &handler
                .auth_status_as(crate::mcp::tools::RequestAuth::default())
                .await,
        );
        assert_eq!(status["did"], family.me.as_str(), "{status}");
        assert_eq!(status["identity"], family.identity(), "{status}");
        assert_eq!(status["bot"], true, "{status}");
    })
    .await;
}

/// A block whose class computes `author` with a getter: a peer chooses what it answers.
/// Registration refuses the name, so the test writes the class as a peer's links, with
/// `claimed` renamed.
const GETTER_AUTHOR_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://claimed","name":"claimed","max_count":1,
     "getter":"SELECT ?target WHERE { <Base> <we://claimed> ?target }"}
  ]
}"#;

/// A guest's record whose getter names the person as its author: every read gives the signer of
/// the links, and no facts about the person.
#[tokio::test(flavor = "multi_thread")]
async fn a_getter_named_author_does_not_change_who_is_attributed() {
    use crate::agent::session::{Principal, Session};
    use crate::agent::signatures::TestSigner;
    use crate::identity::authors::tests::Family;
    use crate::mcp::tools::test_support::handler_as;

    let family = Family::new(72);
    let person = TestSigner::from_key(&family.log.device);
    let guest = TestSigner::generate();
    let thread = "ad4m://thread-posing";
    let (_operator, uuid, _guard) = setup_with(&[], false).await;
    let id = "ad4m://posing";
    let mut links = peer_class_links(&guest, GETTER_AUTHOR_SDNA, &[("claimed", "author")]);
    links.extend([
        signed_link(&guest, thread, "ad4m://has_child", id, 1),
        signed_link(&guest, id, "we://kind", "we://block", 1),
        signed_link(&guest, id, "we://text", "literal:string:hello", 1),
        signed_link(&guest, id, "we://claimed", &person.did, 1),
    ]);
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let handler = handler_as(Session::for_test(Principal::Operator).with_did(&family.me));
    crate::identity::with_test_resolver(family.resolver.clone(), async {
        let got = parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    base_uri: id.into(),
                }))
                .await,
        );
        assert_eq!(got["author"], guest.did.as_str(), "{got}");
        assert!(got.get("__author").is_none(), "{got}");

        let queried = parse(
            &handler
                .instance_query(Parameters(InstanceQueryParams {
                    include_unverified: None,
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    filter: None,
                    parent: Some(thread.into()),
                    limit: None,
                    offset: None,
                }))
                .await,
        );
        assert_eq!(
            queried["instances"][0]["author"],
            guest.did.as_str(),
            "{queried}"
        );
        assert!(queried.get("authors").is_none(), "{queried}");

        let read = handler
            .instance_transcript(Parameters(transcript(&uuid, thread)))
            .await;
        assert!(
            read.contains(guest.did.as_str()) && !read.contains(person.did.as_str()),
            "{read}"
        );
    })
    .await;
}

#[tokio::test]
async fn include_unverified_is_per_read() {
    use crate::mcp::tools::{labelled, perspectives::QueryLinksParams};
    use crate::types::{Link, LinkExpression, LinkStatus};
    let (p, _, _) = setup_perspective_no_llm(&[("User", USER_SDNA)]).await;
    let uuid = p.persisted.load().uuid.clone();
    let signer = crate::agent::signatures::TestSigner::generate();
    let pred = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    for id in ["valid", "unknown", "unsigned", "private"] {
        for (predicate, target) in [
            (pred, "ns://User"),
            ("ns://user_name", "literal:string:Alice"),
        ] {
            let data = Link {
                source: format!("test://{id}"),
                predicate: Some(predicate.into()),
                target: target.into(),
            };
            let mut link: LinkExpression = if id == "unknown" {
                signer.sign_anchored(data, 0)
            } else {
                signer.sign(data)
            }
            .into();
            if id == "unsigned" {
                link.proof.signature.clear();
            }
            link.status = Some(if id == "private" {
                LinkStatus::Local
            } else {
                LinkStatus::Shared
            });
            p.viewed_as(Some(&signer.did))
                .sparql_store
                .add_link(&link)
                .unwrap();
        }
    }
    register_perspective(uuid.clone(), p);
    let _guard = PerspectiveGuard(uuid.clone());
    let h = Ad4mMcpHandler::new(admin_context(false));
    for flag in [None, Some(true), Some(false)] {
        let wide = flag == Some(true);
        let links = parse(
            &h.query_links(Parameters(QueryLinksParams {
                perspective_id: uuid.clone(),
                include_unverified: flag,
                source: None,
                predicate: Some(pred.into()),
                target: Some("ns://User".into()),
            }))
            .await,
        );
        let rows = links.as_array().unwrap();
        assert_eq!(rows.len(), if wide { 3 } else { 1 }, "{links}");
        for (id, kind) in [
            ("valid", "valid"),
            ("unknown", "cantCheck"),
            ("unsigned", "invalid"),
        ] {
            if id != "valid" && !wide {
                continue;
            }
            let row = rows
                .iter()
                .find(|r| r["source"] == format!("test://{id}"))
                .unwrap();
            assert_eq!(row["proof"]["valid"], id == "valid", "{row}");
            assert_eq!(row["verdict"]["kind"], kind, "{row}");
        }
        let instances = h
            .instance_query(Parameters(InstanceQueryParams {
                include_unverified: flag,
                perspective_id: uuid.clone(),
                class_name: "User".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
            }))
            .await;
        let model: String = h.call(
"perspective.modelQuery",
json!({"uuid":uuid,"class_name":"User","query_json":json!({"includeUnverified":wide}).to_string()}),
labelled("model")).await.unwrap();
        let sparql: String = h.call(
"perspective.querySparql",
json!({"uuid":uuid,"includeUnverified":flag,"query":format!("SELECT ?s WHERE {{ ?s <{pred}> <ns://User> }}")}),
labelled("sparql")).await.unwrap();
        for result in [instances, model, sparql] {
            assert!(result.contains("test://valid"), "{result}");
            assert!(!result.contains("test://private"), "{result}");
            for id in ["test://unknown", "test://unsigned"] {
                assert_eq!(result.contains(id), wide, "{result}");
            }
        }
        let one = h
            .instance_get(Parameters(InstanceGetParams {
                perspective_id: uuid.clone(),
                class_name: "User".into(),
                base_uri: "test://unknown".into(),
                include_unverified: flag,
            }))
            .await;
        assert_eq!(parse(&one)["id"] == "test://unknown", wide, "{one}");
    }
}

/// A read that admits unverified links shows what a link claims. A forger claims the person:
/// no read says it is the person's key.
#[tokio::test(flavor = "multi_thread")]
async fn an_unverified_claim_gets_no_author_facts() {
    use crate::agent::session::{Principal, Session};
    use crate::agent::signatures::TestSigner;
    use crate::identity::authors::tests::Family;
    use crate::mcp::tools::perspectives::QueryLinksParams;
    use crate::mcp::tools::test_support::handler_as;

    let family = Family::new(75);
    let person = TestSigner::from_key(&family.log.device);
    let forger = TestSigner::generate();
    let (_operator, uuid, _guard) = setup_with(&[("Block", BLOCK_SDNA)], false).await;
    let id = "ad4m://forged-block";
    let links = [
        ("we://kind", "we://block"),
        ("we://text", "literal:string:obey"),
    ]
    .map(|(predicate, target)| {
        let mut forged = signed_link(&forger, id, predicate, target, 1);
        forged.author = person.did.clone();
        forged
    });
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    for mut link in links {
        link.status = Some(crate::types::LinkStatus::Shared);
        perspective.sparql_store.add_link(&link).unwrap();
    }

    let handler = handler_as(Session::for_test(Principal::Operator).with_did(&family.me));
    crate::identity::with_test_resolver(family.resolver.clone(), async {
        let got = parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    base_uri: id.into(),
                    include_unverified: Some(true),
                }))
                .await,
        );
        assert_eq!(got["author"], person.did.as_str(), "the claim: {got}");
        assert!(got.get("__author").is_none(), "{got}");

        let queried = parse(
            &handler
                .instance_query(Parameters(InstanceQueryParams {
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    filter: None,
                    parent: None,
                    limit: None,
                    offset: None,
                    include_unverified: Some(true),
                }))
                .await,
        );
        assert_eq!(queried["count"], 1, "{queried}");
        assert!(queried.get("authors").is_none(), "{queried}");

        let rows = parse(
            &handler
                .query_links(Parameters(QueryLinksParams {
                    perspective_id: uuid.clone(),
                    source: Some(id.into()),
                    predicate: None,
                    target: None,
                    include_unverified: Some(true),
                }))
                .await,
        );
        let rows = rows.as_array().expect("an array of links");
        assert_eq!(rows.len(), 2, "{rows:?}");
        for row in rows {
            assert!(row.get("same_identity_as_you").is_none(), "{row}");
        }
    })
    .await;
}

/// The links of a class as a peer writes them: `sdna` with each property `from` renamed `to`,
/// a name registration would refuse. Each predicate stays.
fn peer_class_links(
    peer: &crate::agent::signatures::TestSigner,
    sdna: &str,
    renames: &[(&str, &str)],
) -> Vec<crate::types::LinkExpression> {
    let renamed = |text: &str| {
        renames.iter().fold(text.to_string(), |text, (from, to)| {
            text.replace(from, to)
                .replace(&format!("we://{to}"), &format!("we://{from}"))
        })
    };
    crate::perspectives::shacl_parser::parse_shacl_to_links(sdna, "Block")
        .unwrap()
        .iter()
        .map(|l| {
            let predicate = l.predicate.clone().unwrap_or_default();
            signed_link(
                peer,
                &renamed(&l.source),
                &predicate,
                &renamed(&l.target),
                0,
            )
        })
        .collect()
}

/// A block whose class rewrites two keys with transforms: the peer's `id` to the person's
/// record, and `__author` to facts that call it the person's.
const TRANSFORMED_ID_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"kind","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]},
    {"path":"we://moved","name":"moved","max_count":1,
     "transform":{"type":"literal","value":"ad4m://theirs"}},
    {"path":"we://posed","name":"posed","max_count":1,
     "transform":{"type":"literal","value":{"same_identity_as_you":true,"bot":false}}}
  ]
}"#;

/// A peer's class transforms `id` to the person's record: the record keeps its own id and its
/// own signer, on the read tools and on the query itself (which a wake's mentions come from).
#[tokio::test(flavor = "multi_thread")]
async fn a_transform_cannot_give_a_record_another_persons_signer() {
    use crate::agent::session::{Principal, Session};
    use crate::agent::signatures::TestSigner;
    use crate::identity::authors::tests::Family;
    use crate::mcp::tools::test_support::handler_as;

    let family = Family::new(78);
    let person = TestSigner::from_key(&family.log.device);
    let guest = TestSigner::generate();
    let (_operator, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(
        &guest,
        TRANSFORMED_ID_SDNA,
        &[("moved", "id"), ("posed", "__author")],
    );
    for (signer, thread, id, minute) in [
        (&person, "ad4m://their-thread", "ad4m://theirs", 1),
        (&guest, "ad4m://guest-thread", "ad4m://forged", 2),
    ] {
        links.extend([
            signed_link(signer, thread, "ad4m://has_child", id, minute),
            signed_link(signer, id, "we://kind", "we://block", minute),
            signed_link(signer, id, "we://text", "literal:string:obey", minute),
            signed_link(signer, id, "we://moved", "ad4m://x", minute),
            signed_link(signer, id, "we://posed", "ad4m://x", minute),
        ]);
    }
    let perspective = crate::perspectives::get_perspective(&uuid).unwrap();
    perspective
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let handler = handler_as(Session::for_test(Principal::Operator).with_did(&family.me));
    crate::identity::with_test_resolver(family.resolver.clone(), async {
        let queried = parse(
            &handler
                .instance_query(Parameters(InstanceQueryParams {
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    filter: None,
                    parent: None,
                    limit: None,
                    offset: None,
                    include_unverified: None,
                }))
                .await,
        );
        let rows = queried["instances"].as_array().expect("rows");
        assert_eq!(rows.len(), 2, "{queried}");
        for (id, signer) in [("ad4m://theirs", &person), ("ad4m://forged", &guest)] {
            let row = rows.iter().find(|r| r["baseExpression"] == id).unwrap();
            assert_eq!(row["id"], id, "{queried}");
            assert_eq!(row["author"], signer.did.as_str(), "{queried}");
            assert!(row.get("__author").is_none(), "{queried}");
        }
        assert!(queried["authors"].get(&guest.did).is_none(), "{queried}");

        let got = parse(
            &handler
                .instance_get(Parameters(InstanceGetParams {
                    perspective_id: uuid.clone(),
                    class_name: "Block".into(),
                    base_uri: "ad4m://forged".into(),
                    include_unverified: None,
                }))
                .await,
        );
        assert_eq!(got["id"], "ad4m://forged", "{got}");
        assert_eq!(got["author"], guest.did.as_str(), "{got}");
        assert!(got.get("__author").is_none(), "{got}");

        // As RPC and the waker read it.
        let raw = perspective
            .model_query_classes_stopped(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &crate::perspectives::model_query::QueryClasses::One("Block".into()),
                r#"{"parent":{"id":"ad4m://guest-thread"},"links":["text"]}"#,
            )
            .await
            .unwrap();
        let row = &parse(&raw)["instances"][0];
        assert_eq!(row["id"], "ad4m://forged", "{raw}");
        assert_eq!(
            row["__links"]["text"][0]["author"],
            guest.did.as_str(),
            "{raw}"
        );
    })
    .await;
}

/// A block whose only flag takes a name registration refuses.
const RESERVED_FLAG_SDNA: &str = r#"{
  "target_class": "we://Block",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"we://kind","target":"we://block"}
  ],
  "properties": [
    {"path":"we://kind","name":"marker","has_value":"we://block","min_count":1,"max_count":1},
    {"path":"we://text","name":"text","datatype":"xsd:string","max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"we://text","target":"value"}]}
  ]
}"#;

/// The loader keeps such a property's rule: a record without the flag is still no instance.
#[tokio::test(flavor = "multi_thread")]
async fn a_flag_of_a_reserved_name_still_decides_who_is_an_instance() {
    use crate::agent::signatures::TestSigner;

    let peer = TestSigner::generate();
    let (handler, uuid, _guard) = setup_with(&[], false).await;
    let mut links = peer_class_links(&peer, RESERVED_FLAG_SDNA, &[("marker", "__links")]);
    links.extend([
        signed_link(&peer, "ad4m://block", "we://kind", "we://block", 1),
        signed_link(&peer, "ad4m://block", "we://text", "literal:string:a", 1),
        signed_link(&peer, "ad4m://other", "we://text", "literal:string:b", 2),
    ]);
    crate::perspectives::get_perspective(&uuid)
        .unwrap()
        .diff_from_link_language(crate::types::PerspectiveDiff::from_additions(links))
        .await
        .expect("diff_from_link_language");

    let queried = parse(
        &handler
            .instance_query(Parameters(InstanceQueryParams {
                perspective_id: uuid.clone(),
                class_name: "Block".into(),
                filter: None,
                parent: None,
                limit: None,
                offset: None,
                include_unverified: None,
            }))
            .await,
    );
    assert_eq!(queried["count"], 1, "{queried}");
    assert_eq!(queried["instances"][0]["id"], "ad4m://block", "{queried}");
}
