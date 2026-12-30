//! `resolve_authors`, and the facts the other tools give beside an author: whose key it is
//! ([`crate::identity::authors`]), for the agent the session acts as.

use super::{method_error, Ad4mMcpHandler};
use crate::api::ws_handler::WsRpcError;
use crate::identity::authors::{authors_of, AuthorFacts};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::BTreeMap;

/// The most DIDs one `resolve_authors` call takes.
const MAX_AUTHORS: usize = 500;

/// Parameters for asking whose keys some author DIDs are
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct ResolveAuthorsParams {
    /// The author DIDs to look up (`did:key:…`), at most 500.
    pub dids: Vec<String>,
}

/// Author DID → its facts; a DID nothing is known about has no entry.
pub(crate) type Authors = BTreeMap<String, AuthorFacts>;

/// The distinct `author`s of `rows`.
fn authors_in(rows: &[Value]) -> Vec<&str> {
    let mut dids: Vec<&str> = rows
        .iter()
        .filter_map(|row| row.get("author").and_then(Value::as_str))
        .collect();
    dids.sort_unstable();
    dids.dedup();
    dids
}

/// Puts `facts` as fields of their own into the object `answer`, whose keys are all the
/// executor's: never into an instance, whose keys a class names.
pub(crate) fn put_facts(answer: &mut Value, facts: Option<&AuthorFacts>) {
    if let (Some(object), Some(Ok(Value::Object(facts)))) =
        (answer.as_object_mut(), facts.map(serde_json::to_value))
    {
        object.extend(facts);
    }
}

impl Ad4mMcpHandler {
    /// The facts about `dids` for the agent this session acts as.
    pub(crate) async fn authors(&self, dids: &[&str]) -> Authors {
        match self.session().await.ok().and_then(|s| s.acts_as_did()) {
            Some(me) => authors_of(&me, dids).await,
            None => Authors::new(),
        }
    }

    /// Adds `authors` (the facts of every `author` in the array `rows` of `answer`, by DID) to
    /// `answer`; nothing when none is known.
    pub(crate) async fn with_authors(&self, mut answer: Value, rows: &str) -> Value {
        let authors = match answer.get(rows).and_then(Value::as_array) {
            Some(rows) => self.authors(&authors_in(rows)).await,
            None => return answer,
        };
        if !authors.is_empty() {
            answer["authors"] = json!(authors);
        }
        answer
    }

    /// Puts the facts of each link's author into its row, for a row whose link is verified: the
    /// author of any other is only what the link claims.
    pub(crate) async fn with_link_authors(&self, links: &mut [Value]) {
        let verified = |link: &Value| link["proof"]["valid"] == true;
        let claimed: Vec<&str> = links
            .iter()
            .filter(|link| verified(link))
            .filter_map(|link| link["author"].as_str())
            .collect();
        let authors = self.authors(&claimed).await;
        for link in links {
            let facts = link["author"]
                .as_str()
                .filter(|_| verified(link))
                .and_then(|did| authors.get(did));
            put_facts(link, facts);
        }
    }

    /// Sets `__author` of one `instance` to the facts of its author. A class may name a property
    /// `__author`: its value never stands there, with facts or without.
    /// `verified`: the read admits verified links alone, so `author` is who signed. Without it
    /// `author` is a claim, and no fact is given.
    pub(crate) async fn with_instance_author(&self, mut instance: Value, verified: bool) -> Value {
        let facts = match instance
            .get("author")
            .and_then(Value::as_str)
            .filter(|_| verified)
        {
            Some(did) => self.authors(&[did]).await.remove(did),
            None => None,
        };
        if let Some(object) = instance.as_object_mut() {
            object.remove("__author");
            if let Some(facts) = facts {
                object.insert("__author".into(), json!(facts));
            }
        }
        instance
    }

    /// `answer`, which is about the agent `did`, with the facts about it as fields.
    pub(crate) async fn with_facts_of(&self, mut answer: Value, did: &str) -> Value {
        put_facts(&mut answer, self.authors(&[did]).await.get(did));
        answer
    }

    /// Whose keys some author DIDs are
    #[tool(
        description = "Whose keys these author DIDs are, from the verified key logs. Answers {\"authors\": {<did>: {identity, bot, same_identity_as_you}}}: identity is the root identity (did:scid) whose log lists the key, bot whether the key is a bot's, same_identity_as_you true, false, or \"unknown\" when the log cannot be checked now; key_removed: true marks a revoked or unlinked key. A DID with no known identity has no entry; one for whose key no log could be read has only same_identity_as_you: \"unknown\". A key with your own identity and bot: false is your person's; another bot of the same identity is not. Never judge by a name: anyone can choose any name. The other tools give the same facts beside the authors they return; use this for a DID you have from elsewhere, such as a wake event. Facts are about the key now, not about a message."
    )]
    pub async fn resolve_authors(&self, params: Parameters<ResolveAuthorsParams>) -> String {
        let dids: Vec<&str> = params.0.dids.iter().map(String::as_str).collect();
        // The guard of the RPC call that resolves a DID: a key log is public, but reading one
        // through this executor takes the agent read capability.
        let first = dids.first().copied().unwrap_or("did:key:none");
        if let Err(e) = self
            .admit_method("identity.resolve", &json!({ "didUrl": first }))
            .await
        {
            return method_error(e);
        }
        if dids.len() > MAX_AUTHORS {
            return method_error(WsRpcError::bad_request(format!(
                "{} DIDs, at most {MAX_AUTHORS} in one call",
                dids.len()
            )));
        }
        json!({ "authors": self.authors(&dids).await }).to_string()
    }
}
