use serde_json::Value;

use super::message::{message_link, message_of, messages_of, signed_perspective};
use super::*;
use crate::types::{ExpressionProofInput, LinkExpressionInput, LinkInput};

fn setup() -> AgentContext {
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    AgentContext::main_agent()
}

fn perspective(text: &str) -> PerspectiveInput {
    PerspectiveInput {
        links: vec![LinkExpressionInput {
            author: "did:test".into(),
            timestamp: "2026-12-18T00:00:00.000Z".into(),
            data: LinkInput {
                source: "ad4m://self".into(),
                predicate: Some("ad4m://says".into()),
                target: format!("literal:string:{text}"),
            },
            proof: ExpressionProofInput {
                key: Some("key".into()),
                signature: Some("sig".into()),
                ..Default::default()
            },
            status: None,
        }],
    }
}

const RECIPIENT: &str = "did:key:z6Mkon3Necd6NkkyfoGoHxid2znGc59LU3K7mubaRcFbLfLX";

fn link_json(text: &str, agent: &AgentContext) -> (PerspectiveExpression, Value) {
    let message = signed_perspective(perspective(text), agent).unwrap();
    let link = message_link(RECIPIENT, &message, agent).unwrap();
    (message, serde_json::to_value(link).unwrap())
}

#[test]
fn a_message_link_carries_the_signed_message_to_its_recipient() {
    let agent = setup();
    let (message, link) = link_json("hello", &agent);

    assert_eq!(link["data"]["source"], RECIPIENT);
    assert_eq!(link["data"]["predicate"], "ad4m://message");
    assert!(link["data"]["target"]
        .as_str()
        .unwrap()
        .starts_with("literal:json:"));
    assert_eq!(link["author"], message.author);

    let read = messages_of(&[link], RECIPIENT);
    assert_eq!(read.len(), 1);
    assert_eq!(read[0].proof.signature, message.proof.signature);
    assert_eq!(read[0].proof.valid, Some(true));
    assert_eq!(read[0].data.links[0].data.target, "literal:string:hello");
}

#[test]
fn a_link_to_another_recipient_carries_no_message() {
    let agent = setup();
    let (_, link) = link_json("hello", &agent);
    assert!(message_of(&link, "did:key:z6MkSomeoneElse").is_err());
    assert!(messages_of(&[link], "did:key:z6MkSomeoneElse").is_empty());
}

#[test]
fn a_link_from_someone_other_than_the_author_carries_no_message() {
    let agent = setup();
    let (_, mut link) = link_json("hello", &agent);
    link["author"] = Value::String("did:key:z6MkForger".into());
    assert!(message_of(&link, RECIPIENT).is_err());
}

#[test]
fn a_message_whose_signature_fails_is_left_out() {
    let agent = setup();
    let (mut message, _) = link_json("hello", &agent);
    // The sealed box authenticates no one: a box can hold any author's name.
    message.data.links[0].data.target = "literal:string:changed".into();
    let link = message_link(RECIPIENT, &message, &agent).unwrap();
    assert!(messages_of(&[serde_json::to_value(link).unwrap()], RECIPIENT).is_empty());
}

#[test]
fn a_message_signalled_and_left_in_the_inbox_reads_once() {
    let agent = setup();
    let (_, first) = link_json("first", &agent);
    let (_, second) = link_json("second", &agent);
    let read = messages_of(&[second.clone(), first.clone(), second], RECIPIENT);
    let mut texts: Vec<_> = read
        .iter()
        .map(|m| m.data.links[0].data.target.clone())
        .collect();
    texts.sort();
    assert_eq!(texts, ["literal:string:first", "literal:string:second"]);
}

#[test]
fn a_direct_message_event_goes_to_its_recipient_alone() {
    let agent = setup();
    let (message, _) = link_json("hello", &agent);
    let event = direct_message_event(RECIPIENT, message);
    assert_eq!(event.topic, Topic::DirectMessage);
    assert!(
        matches!(&event.audience, Audience::Dids(dids) if dids == &vec![RECIPIENT.to_string()])
    );
    assert_eq!(event.payload["recipient"], RECIPIENT);
}

#[test]
fn a_signal_from_a_language_that_is_no_local_inbox_is_not_a_direct_message() {
    let agent = setup();
    let (message, _) = link_json("hello", &agent);
    let main = crate::agent::did();
    assert!(!received(&message, "QmNotAnInbox", Some(&main)));
    assert!(!received(&message, "QmNotAnInbox", None));
    // A DID this executor does not host.
    assert!(!received(&message, "QmNotAnInbox", Some(RECIPIENT)));
}

#[test]
fn the_inbox_a_profile_names_is_its_agents_inbox() {
    let agent = setup();
    let main = crate::agent::did();
    let inbox = format!("QmInbox{}", uuid::Uuid::new_v4().simple());
    name_in_profile(&agent, &inbox).unwrap();
    assert_eq!(
        profile_inbox(&agent).unwrap().as_deref(),
        Some(inbox.as_str())
    );
    assert!(inbox_owner(&inbox, &main));
    assert!(!inbox_owner(&inbox, RECIPIENT));
}

#[test]
fn a_message_sent_to_an_agent_hosted_here_is_announced_to_it_at_once() {
    let agent = setup();
    let main = crate::agent::did();
    let inbox = format!("QmInbox{}", uuid::Uuid::new_v4().simple());
    name_in_profile(&agent, &inbox).unwrap();
    let message = signed_perspective(perspective("hello"), &agent).unwrap();
    let link = serde_json::to_value(message_link(&main, &message, &agent).unwrap()).unwrap();

    let event = local_delivery(&inbox, &main, &link).expect("a local recipient is told");
    assert_eq!(event.topic, Topic::DirectMessage);
    assert!(matches!(&event.audience, Audience::Dids(dids) if dids == &vec![main.clone()]));
    assert_eq!(
        event.payload["message"]["proof"]["signature"],
        serde_json::to_value(&message.proof.signature).unwrap()
    );

    // Not this executor's agent, or not that agent's inbox: left to the network.
    assert!(local_delivery(&inbox, RECIPIENT, &link).is_none());
    assert!(local_delivery("QmNotAnInbox", &main, &link).is_none());
}

#[test]
fn a_seed_without_a_direct_message_template_refuses_direct_messages() {
    assert!(seed_template(None).is_err());
    assert!(seed_template(Some(String::new())).is_err());
    assert_eq!(
        seed_template(Some("QmTemplate".into())).unwrap(),
        "QmTemplate"
    );
}
