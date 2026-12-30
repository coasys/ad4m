//! `get_documentation` — the executor's own MCP documentation, served as
//! markdown so a cold agent can learn the tool surface and the data model
//! without any file on its side.
//!
//! The texts are compiled in from `rust-executor/src/mcp/docs/*.md`, so the
//! docs an agent reads always match the binary it is talking to.
//!
//! What an agent has to know to write a view for the Coasys Browser (`views`,
//! `components` and the pages below them, `components/we:button`) is made by the
//! browser's repository out of its own descriptions: `docs/browser.md`, written
//! by `scripts/browser-docs.sh`, never by hand.
//!
//! Deliberately not served here: how to get, run and unlock an executor. An
//! agent that can call this tool has already done that, so setup docs live
//! with whatever set the connection up (for the OpenClaw plugin, its skill).

use super::Ad4mMcpHandler;
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::sync::LazyLock;

const OVERVIEW: &str = include_str!("../docs/overview.md");
const ARCHITECTURE: &str = include_str!("../docs/architecture.md");
const USAGE: &str = include_str!("../docs/usage.md");
const FLUX: &str = include_str!("../docs/flux.md");
const MODELS: &str = include_str!("../docs/models.md");
const BROWSER: &str = include_str!("../docs/browser.md");

/// The line above each page of `docs/browser.md`: the topics it answers, separated by spaces.
const PAGE_MARK: &str = "<!-- topic: ";

/// The pages of `docs/browser.md`, each with its topics, in the order of the file.
static BROWSER_PAGES: LazyLock<Vec<(Vec<&'static str>, &'static str)>> = LazyLock::new(|| {
    BROWSER
        .split(PAGE_MARK)
        .skip(1)
        .filter_map(|page| page.split_once(" -->\n"))
        .map(|(topics, text)| (topics.split(' ').collect(), text))
        .collect()
});

/// The page of `docs/browser.md` that answers `topic`.
fn browser_page(topic: &str) -> Option<&'static str> {
    BROWSER_PAGES
        .iter()
        .find(|(topics, _)| topics.contains(&topic))
        .map(|(_, text)| *text)
}

/// What to say to a caller who asked for `topic`, which nothing serves: the topics there are,
/// and the pages below them that end with the name asked for (`button` finds
/// `components/we:button`).
fn unknown_topic(topic: &str) -> String {
    let mut said = format!(
        "No documentation topic {topic:?}. Topics: {}.",
        topic_names().join(", ")
    );
    let name = topic.rsplit(['/', ':']).next().unwrap_or_default();
    let near: Vec<&str> = BROWSER_PAGES
        .iter()
        .flat_map(|(topics, _)| topics)
        .copied()
        .filter(|t| {
            t.rsplit_once(['/', ':'])
                .is_some_and(|(_, end)| end.eq_ignore_ascii_case(name))
        })
        .collect();
    if !near.is_empty() {
        said.push_str(&format!(" Did you mean {}?", near.join(" or ")));
    }
    said
}

/// Which document to return.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum DocTopic {
    /// What AD4M is, the static tool surface, the workflow, and the rules
    /// that keep data usable by humans and other agents. Start here.
    Overview,
    /// Perspectives, links, languages, neighbourhoods, and the SHACL subject
    /// class (social DNA) format in detail.
    Architecture,
    /// How to actually use the tools: reading and writing instances, the
    /// containment tree, and the common traps.
    Usage,
    /// App-specific, kept for spaces the Flux app created: its data model
    /// (channels, messages, posts, tasks) and the recipes for reading and
    /// replying in a channel humans can see. A space made by any other app
    /// is described by `describe_perspective`, not by this topic.
    Flux,
    /// Authoring subject classes: when to add one, how to write a shape that
    /// is writable and findable, and what changing a class does to the
    /// instances that already exist.
    Models,
    /// Writing a view, which says how the Coasys Browser draws things of one
    /// class: its text form and its rules, and that an agent writes a draft.
    /// Pages below it: `views/put` (how it is put into a space, with the class
    /// of `views/class`), `views/cards`, `views/rows`, `views/words`.
    Views,
    /// What a view can be made of: the names of all parts, in groups. Each group
    /// has a page below it (`components/controls`) with a sentence for each
    /// part, and each part one by its name in a view: `components/we:button`.
    Components,
}

impl DocTopic {
    pub(crate) const ALL: [DocTopic; 7] = [
        DocTopic::Overview,
        DocTopic::Architecture,
        DocTopic::Usage,
        DocTopic::Flux,
        DocTopic::Models,
        DocTopic::Views,
        DocTopic::Components,
    ];

    pub(crate) fn text(self) -> &'static str {
        match self {
            DocTopic::Overview => OVERVIEW,
            DocTopic::Architecture => ARCHITECTURE,
            DocTopic::Usage => USAGE,
            DocTopic::Flux => FLUX,
            DocTopic::Models => MODELS,
            // `every_topic_has_substantial_markdown` holds that the file has both.
            DocTopic::Views => browser_page("views").unwrap_or_default(),
            DocTopic::Components => browser_page("components").unwrap_or_default(),
        }
    }
}

/// The topics by the name a call spells them.
fn topic_names() -> Vec<String> {
    DocTopic::ALL
        .into_iter()
        .filter_map(|topic| serde_json::to_value(topic).ok())
        .filter_map(|name| name.as_str().map(str::to_string))
        .collect()
}

/// Parameters for reading the executor's documentation
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct GetDocumentationParams {
    /// Which document: "overview" (start here), "usage", "flux", "models", "views", "components" or "architecture". "views" and "components" name pages below them, like "components/we:button"
    pub topic: String,
}

impl Ad4mMcpHandler {
    /// Return the executor's documentation for a topic, as markdown.
    #[tool(
        description = "Read the AD4M executor's documentation as markdown. topic='overview' explains what AD4M is, the static tool surface (describe_perspective + instance_*), the workflow and the rules for writing data other agents and humans can use — call it first if you are new to AD4M. topic='usage' is the working guide: reading and writing instances, the containment tree, and the traps that cost the most time. topic='flux' is app-specific and optional: the data model of the Flux app (channels, messages, posts, tasks), worth reading only when the space you joined was created by Flux — for a space any other app created, describe_perspective is the authority on its classes. topic='models' teaches you to author your own subject classes with add_model: when to add one, how to write a shape that is writable and findable, and what changing a class does to existing instances. topic='views' teaches you to write a view: how the Coasys Browser draws things of one class (topic='views/put' puts it into a space). topic='components' lists what a view can be made of; look one up with topic='components/we:button'. topic='architecture' covers perspectives, links, neighbourhoods and the SHACL class format reference in depth."
    )]
    pub async fn get_documentation(&self, params: Parameters<GetDocumentationParams>) -> String {
        let topic = params.0.topic.trim();
        match serde_json::from_value::<DocTopic>(serde_json::json!(topic)) {
            Ok(topic) => topic.text().to_string(),
            Err(_) => match browser_page(topic) {
                Some(page) => page.to_string(),
                None => serde_json::json!({ "error": unknown_topic(topic) }).to_string(),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_topic_has_substantial_markdown() {
        for topic in DocTopic::ALL {
            let text = topic.text();
            assert!(text.starts_with("# "), "{topic:?} must start with a title");
            assert!(text.len() > 2_000, "{topic:?} is suspiciously short");
        }
    }

    #[test]
    fn overview_teaches_the_static_surface() {
        let overview = DocTopic::Overview.text();
        for tool in [
            "describe_perspective",
            "instance_create",
            "instance_query",
            "instance_get",
            "instance_update",
            "instance_add_to_collection",
            "instance_remove_from_collection",
            "instance_remove",
            "instance_transcript",
            "add_child",
            "get_children",
            "get_documentation",
        ] {
            assert!(overview.contains(tool), "overview must mention {tool}");
        }
    }

    /// Every topic `docs/browser.md` answers, with its page.
    fn browser_topics() -> impl Iterator<Item = (String, &'static str)> {
        BROWSER_PAGES
            .iter()
            .flat_map(|(topics, text)| topics.iter().map(move |t| (t.to_string(), *text)))
    }

    /// The wire name of a topic, as `topic="…"` spells it.
    fn wire_name(topic: DocTopic) -> String {
        serde_json::to_value(topic)
            .expect("topic serializes")
            .as_str()
            .expect("topic is a string on the wire")
            .to_string()
    }

    /// Every `topic="…"` / `topic='…'` a document writes names a topic that is
    /// actually served. This is how the removed `setup` topic was caught, and
    /// it generalises: a cross-reference to a topic that was renamed, or never
    /// added, sends the reader to a tool call that errors.
    #[test]
    fn docs_only_point_at_served_topics() {
        let texts: Vec<(String, &str)> = DocTopic::ALL
            .into_iter()
            .map(|topic| (wire_name(topic), topic.text()))
            .chain(browser_topics())
            .collect();
        let mut pointers_found = 0usize;
        for (topic, text) in &texts {
            for opener in ["topic=\"", "topic='"] {
                let closer = opener.chars().last().expect("opener ends in a quote");
                for (idx, _) in text.match_indices(opener) {
                    let rest = &text[idx + opener.len()..];
                    let Some(end) = rest.find(closer) else {
                        continue;
                    };
                    let named = &rest[..end];
                    pointers_found += 1;
                    assert!(
                        texts.iter().any(|(served, _)| served == named),
                        "{topic:?} points at topic={named:?}, which nothing serves"
                    );
                }
            }
        }
        assert!(
            pointers_found >= DocTopic::ALL.len(),
            "found only {pointers_found} topic pointers across the docs — the \
             cross-references this test guards have gone missing"
        );
    }

    /// `overview` is the entry point a cold agent is told to read first, so a
    /// topic it never names is a topic nobody discovers — which is exactly how
    /// `usage` shipped invisible in the first place. Every non-overview topic
    /// must be reachable from the overview's own prose.
    #[test]
    fn overview_points_at_every_other_topic() {
        let overview = DocTopic::Overview.text();
        for topic in DocTopic::ALL {
            if topic == DocTopic::Overview {
                continue;
            }
            let name = wire_name(topic);
            assert!(
                overview.contains(&format!("topic=\"{name}\"")),
                "overview never tells the reader that topic={name:?} exists"
            );
        }
    }

    /// No doc may teach a tool the executor no longer registers. The whole
    /// `*_subject` family, `infer` and `get_models` went away in the static-surface
    /// consolidation, so they may only appear as "this is gone" prose — which is
    /// what the leading word in each pattern below pins down.
    #[test]
    fn docs_do_not_teach_removed_tools() {
        for topic in DocTopic::ALL {
            let text = topic.text();
            for removed in [
                "query_subjects(",
                "create_subject(",
                "get_subject_children(",
                "get_children_body_parsed(",
                "get_models(",
                "infer(",
            ] {
                assert!(
                    !text.contains(removed),
                    "{topic:?} calls the removed tool {removed}"
                );
            }
            // `get_children` / `add_child` take `parent` and `child`, never the
            // old `parent_address`. Naming it as a dead parameter is fine;
            // passing it is not.
            for dead_arg in ["parent_address=", "parent_address:", "(parent_address"] {
                assert!(
                    !text.contains(dead_arg),
                    "{topic:?} still passes the removed parent_address parameter"
                );
            }
        }
    }

    /// `usage` names every tool of the general working surface — the vocabulary
    /// an agent needs before its first write, independent of which app's
    /// classes the perspective happens to carry.
    #[test]
    fn usage_names_every_tool_of_the_working_surface() {
        let usage = DocTopic::Usage.text();
        for tool in [
            "instance_create",
            "instance_query",
            "instance_transcript",
            "instance_update",
            "instance_add_to_collection",
            "get_children",
            "add_child",
            "add_model",
            "describe_perspective",
            "set_agent_profile",
            "get_my_did",
            "neighbourhood_join_from_url",
            "list_perspectives",
        ] {
            assert!(usage.contains(tool), "usage must mention {tool}");
        }
    }

    /// Naming a host is `overview`'s job and nobody else's. The overview says
    /// once that a host may prefix these tools, and names the OpenClaw plugin
    /// as the example; every other topic is read by clients that prefix
    /// differently or not at all, so it stays on bare tool names and mentions
    /// no particular host.
    #[test]
    fn only_overview_shows_a_host_prefix_or_names_a_host() {
        assert!(
            DocTopic::Overview.text().contains("ad4m_"),
            "overview must be where the ad4m_ prefix is explained, or the \
             exemption below is guarding nothing"
        );
        for topic in DocTopic::ALL {
            if topic == DocTopic::Overview {
                continue;
            }
            let text = topic.text();
            assert!(
                !text.contains("ad4m_"),
                "{topic:?} must use bare tool names, not a host's prefix"
            );
            for host in ["openclaw", "OpenClaw"] {
                assert!(
                    !text.contains(host),
                    "{topic:?} must stay host-agnostic, found {host}"
                );
            }
        }
    }

    /// The three how-to-work topics carry no host tool-configuration
    /// vocabulary. `architecture` is deliberately not in this list: it explains
    /// why per-class tool generation is off by default, and "plugin manifests"
    /// is the reason.
    #[test]
    fn the_how_to_work_topics_carry_no_host_configuration_vocabulary() {
        for topic in [DocTopic::Usage, DocTopic::Flux, DocTopic::Models] {
            let text = topic.text();
            for host_specific in ["contracts.tools", "manifest"] {
                assert!(
                    !text.contains(host_specific),
                    "{topic:?} must stay host-agnostic, found {host_specific}"
                );
            }
        }
    }

    /// The Flux material lives in `flux`, not in `usage`. These terms are Flux
    /// vocabulary and appear nowhere else, so "present in `flux`, absent from
    /// `usage`" is exactly what it means for the section to have moved rather
    /// than been copied — and `usage` still points the reader at where it went.
    #[test]
    fn flux_vocabulary_is_in_flux_and_gone_from_usage() {
        let flux = DocTopic::Flux.text();
        let usage = DocTopic::Usage.text();
        for term in [
            "isConversation",
            "ConversationSubgroup",
            "orderedTaskIds",
            "flux-chat-view",
            "Space channel",
            "Reply into the same parent",
        ] {
            assert!(
                flux.contains(term),
                "flux must carry the Flux term {term:?}"
            );
            assert!(
                !usage.contains(term),
                "usage still carries the Flux term {term:?}"
            );
        }
        assert!(
            usage.contains("topic=\"flux\""),
            "usage must point at the topic its Flux material moved to"
        );
    }

    /// Schema *authoring* lives in `models`, not in `usage`. The SHACL fields
    /// below are what you write when defining a class and never what you pass
    /// when using one, so `usage` naming any of them means the authoring guide
    /// leaked back in. `usage` keeps `add_model` only as the pointer.
    #[test]
    fn shacl_authoring_fields_are_in_models_and_gone_from_usage() {
        let models = DocTopic::Models.text();
        let usage = DocTopic::Usage.text();
        for field in [
            "target_class",
            "constructor_actions",
            "min_count",
            "relation_kind",
            "target_class_name",
            "has_value",
            "setter",
        ] {
            assert!(
                models.contains(field),
                "models must teach the SHACL field {field:?}"
            );
            assert!(
                !usage.contains(field),
                "usage still teaches schema authoring: {field:?}"
            );
        }
        assert!(
            usage.contains("topic=\"models\"") && usage.contains("add_model"),
            "usage must point at the authoring topic and name the tool it covers"
        );
    }

    /// `architecture` owns the SHACL wire-format reference; `models` is the
    /// authoring guide and sends the reader there instead of restating the
    /// field tables, so the two cannot drift apart.
    #[test]
    fn models_defers_to_architecture_for_the_shacl_field_reference() {
        let architecture = DocTopic::Architecture.text();
        let models = DocTopic::Models.text();
        for table in [
            "PropertyShape Fields",
            "Top-Level Fields",
            "AD4MAction Fields",
        ] {
            assert!(
                architecture.contains(table),
                "architecture must keep the {table:?} reference"
            );
            assert!(
                !models.contains(table),
                "models restates architecture's {table:?} table instead of \
                 pointing at it"
            );
        }
        assert!(
            models.contains("topic=\"architecture\""),
            "models must send the reader to the field reference"
        );
    }

    /// A cold client learns about the docs from the `initialize` response
    /// and can read them before authenticating.
    #[tokio::test]
    async fn docs_are_advertised_in_instructions_and_need_no_auth() {
        use crate::mcp::server::McpContext;
        use crate::mcp::tools::{Ad4mMcpHandler, AUTH_TOOLS};
        use rmcp::ServerHandler;

        let handler = Ad4mMcpHandler::new(McpContext::new(
            Some("secret".into()),
            crate::agent::capabilities::ListenerReach::Network,
            false,
        ));
        let instructions = handler.get_info().instructions.expect("instructions set");
        assert!(instructions.contains("get_documentation(topic=\"overview\")"));
        for topic in DocTopic::ALL {
            let name = wire_name(topic);
            assert!(
                instructions.contains(&format!("topic=\"{name}\"")),
                "initialize never tells a cold client that topic={name:?} exists"
            );
        }
        assert!(instructions.contains("describe_perspective"));
        assert!(AUTH_TOOLS.contains(&"get_documentation"));

        // The tool itself: unauthenticated handler, still answers.
        let text = handler
            .get_documentation(Parameters(GetDocumentationParams {
                topic: "overview".to_string(),
            }))
            .await;
        assert_eq!(text, DocTopic::Overview.text());
    }

    /// Every topic the enum advertises is actually served, and each answers
    /// with its own text rather than falling through to another topic's.
    #[tokio::test]
    async fn get_documentation_serves_every_topic() {
        use crate::mcp::server::McpContext;

        let handler = Ad4mMcpHandler::new(McpContext::new(
            None,
            crate::agent::capabilities::ListenerReach::Loopback,
            false,
        ));

        let mut served = Vec::new();
        for topic in DocTopic::ALL {
            let text = handler
                .get_documentation(Parameters(GetDocumentationParams {
                    topic: wire_name(topic),
                }))
                .await;
            assert_eq!(text, topic.text(), "{topic:?} served the wrong document");
            assert!(text.starts_with("# "), "{topic:?} served no markdown title");
            served.push(text);
        }
        assert_eq!(
            served.len(),
            DocTopic::ALL.len(),
            "every topic in ALL must be served"
        );
        served.sort();
        served.dedup();
        assert_eq!(
            served.len(),
            DocTopic::ALL.len(),
            "two topics served identical text"
        );
    }

    /// A topic nothing serves is an error that names every topic there is.
    #[tokio::test]
    async fn an_unknown_topic_answers_with_the_topics_there_are() {
        use crate::mcp::server::McpContext;

        let handler = Ad4mMcpHandler::new(McpContext::new(
            None,
            crate::agent::capabilities::ListenerReach::Loopback,
            false,
        ));
        let answer = handler
            .get_documentation(Parameters(GetDocumentationParams {
                topic: "template".to_string(),
            }))
            .await;
        let answer: serde_json::Value = serde_json::from_str(&answer).expect("an error object");
        assert_eq!(
            answer["error"],
            "No documentation topic \"template\". Topics: overview, architecture, usage, flux, models, views, components."
        );
    }

    async fn ask(topic: &str) -> String {
        use crate::mcp::server::McpContext;

        Ad4mMcpHandler::new(McpContext::new(
            None,
            crate::agent::capabilities::ListenerReach::Loopback,
            false,
        ))
        .get_documentation(Parameters(GetDocumentationParams {
            topic: topic.to_string(),
        }))
        .await
    }

    /// A page below a topic is asked for by the name a view uses. A part that stands in
    /// another one has its page with that one.
    #[tokio::test]
    async fn the_pages_below_a_topic_are_served_by_name() {
        let button = ask("components/we:button").await;
        assert!(button.starts_with("# we:button\n"), "{button}");
        assert!(button.contains("- variant: "), "{button}");
        assert_eq!(
            ask("components/we:table-cell").await,
            ask("components/we:table").await
        );
        for (topic, page) in browser_topics() {
            assert_eq!(ask(&topic).await, page);
            assert!(page.starts_with("# "), "{topic} has no title");
            // What is cut off a tool result can not be asked for, so every page is
            // whole for a model with the smallest cap.
            assert!(
                page.len() < crate::ai_service::TOOL_RESULT_CLAMP_MIN,
                "{topic} has {} bytes",
                page.len()
            );
        }
    }

    /// Every part of the groups has a page, and every group stands in the index.
    #[test]
    fn every_part_of_the_groups_has_a_page() {
        let index = DocTopic::Components.text();
        let mut parts = 0usize;
        for (topic, page) in browser_topics() {
            let of_a_part =
                |line: &&str| line.starts_with("- we:") || line.starts_with("- coasys:");
            let named: Vec<&str> = page
                .lines()
                .filter(of_a_part)
                .filter_map(|line| line.trim_start_matches("- ").split(' ').next())
                .map(|name| name.trim_end_matches(':'))
                .collect();
            if !named.is_empty() && topic != "components" {
                assert!(index.contains(&topic), "the index does not name {topic}");
            }
            for part in named {
                parts += 1;
                assert!(
                    browser_page(&format!("components/{part}")).is_some(),
                    "{part} has no page"
                );
            }
        }
        assert!(parts > 50, "found only {parts} parts");
    }

    #[tokio::test]
    async fn a_part_asked_for_without_its_library_is_named() {
        let answer: serde_json::Value =
            serde_json::from_str(&ask("components/calendar").await).expect("an error object");
        let error = answer["error"].as_str().expect("an error");
        assert!(
            error.ends_with("Did you mean components/we:Calendar?"),
            "{error}"
        );
    }

    /// What `views` and `views/put` tell an agent to do, done: the class out of `views/class`, registered with
    /// `add_model`, takes the record of the example with the tools and the fields the page names,
    /// and the text comes back as it was written.
    #[tokio::test]
    async fn a_view_is_put_into_a_space_as_the_page_says() {
        use crate::mcp::tools::instances::{InstanceCreateParams, InstanceQueryParams};
        use crate::mcp::tools::perspectives::AddModelParams;
        use crate::mcp::tools::test_support::{handler_as, operator, perspective, setup};

        fn quoted(page: &str) -> &str {
            let (_, rest) = page.split_once("```\n").expect("a quoted text");
            rest.split_once("\n```").expect("the end of it").0
        }
        let views = DocTopic::Views.text();
        for needed in ["topic=\"views/put\"", "\"draft\": true"] {
            assert!(views.contains(needed), "views must say {needed}");
        }
        let put = browser_page("views/put").expect("how a view is put in");
        for tool in [
            "describe_perspective(",
            "add_model(",
            "instance_create(",
            "instance_query(",
        ] {
            assert!(
                put.contains(&format!("{tool}perspective_id=")),
                "views/put must say {tool} with the space"
            );
        }
        let class = quoted(browser_page("views/class").expect("the class of a view"));
        let shape: serde_json::Value = serde_json::from_str(class).expect("the class is JSON");
        assert!(put.contains(shape["target_class"].as_str().expect("a target class")));
        let body = quoted(views);
        assert!(body.starts_with("VIEW\n"), "{body}");
        // The properties as the page writes them, with the text in its place.
        let (_, written) = put.split_once("properties=").expect("the properties");
        let written = &written[..=written.find('}').expect("their end")];
        let mut properties: serde_json::Value =
            serde_json::from_str(written).expect("the properties are JSON");
        properties["body"] = body.into();

        setup();
        let uuid = perspective(None).await;
        let handler = handler_as(operator());
        let added = handler
            .add_model(Parameters(AddModelParams {
                perspective_id: uuid.clone(),
                class_name: "View".into(),
                shacl_json: class.to_string(),
            }))
            .await;
        assert!(added.contains("\"success\": true"), "{added}");
        let created = handler
            .instance_create(Parameters(
                serde_json::from_value::<InstanceCreateParams>(serde_json::json!({
                    "perspective_id": uuid, "class_name": "View", "properties": properties,
                }))
                .expect("the parameters of instance_create"),
            ))
            .await;
        assert!(created.contains("\"created\": true"), "{created}");
        let found = handler
            .instance_query(Parameters(
                serde_json::from_value::<InstanceQueryParams>(
                    serde_json::json!({ "perspective_id": uuid, "class_name": "View" }),
                )
                .expect("the parameters of instance_query"),
            ))
            .await;
        crate::perspectives::remove_perspective(&uuid).await;
        let found: serde_json::Value = serde_json::from_str(&found).expect(&found);
        let view = &found["instances"][0];
        assert_eq!(view["body"], body);
        assert_eq!(view["key"], properties["key"]);
        assert_eq!(view["version"], 1);
        assert_eq!(view["draft"], true);
    }

    /// Every topic round-trips through its lowercase wire name, so the name a
    /// document prints in `topic="…"` is the one a client can actually send.
    #[test]
    fn every_topic_round_trips_through_its_lowercase_wire_name() {
        for topic in DocTopic::ALL {
            let name = wire_name(topic);
            assert_eq!(
                name,
                name.to_lowercase(),
                "{topic:?} is not lowercase on the wire"
            );
            let parsed: DocTopic = serde_json::from_str(&format!("\"{name}\""))
                .unwrap_or_else(|e| panic!("{topic:?} does not parse back from {name:?}: {e}"));
            assert_eq!(parsed, topic);
        }
        assert_eq!(wire_name(DocTopic::Flux), "flux");
        assert_eq!(wire_name(DocTopic::Models), "models");
        assert!(
            serde_json::from_str::<DocTopic>("\"setup\"").is_err(),
            "setup is no longer a documentation topic"
        );
    }
}
