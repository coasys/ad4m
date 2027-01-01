//! `resolve_authors`, and the `authors` map the other tools give beside the authors they name:
//! whose key each is ([`crate::identity::authors`]), for the agent the session acts as.

use super::{method_error, Ad4mMcpHandler};
use crate::api::ws_handler::WsRpcError;
use crate::identity::authors::{authors_of, AuthorFacts};
use crate::identity::resolver::DISCOVERY_PER_BATCH;
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use std::collections::BTreeMap;

/// The most DIDs one `resolve_authors` call takes: as many keys as one answer may look up for
/// the first time ([`DISCOVERY_PER_BATCH`]), so none is `"unknown"` for want of a turn.
const MAX_AUTHORS: usize = DISCOVERY_PER_BATCH;

/// Parameters for asking whose keys some author DIDs are
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct ResolveAuthorsParams {
    /// The author DIDs to look up (`did:key:…`), at most 64.
    pub dids: Vec<String>,
}

/// Author DID → its facts; a DID nothing is known about has no entry.
pub(crate) type Authors = BTreeMap<String, AuthorFacts>;

/// The distinct `author`s of `rows`.
pub(crate) fn authors_in(rows: &[Value]) -> Vec<&str> {
    let mut dids: Vec<&str> = rows
        .iter()
        .filter_map(|row| row.get("author").and_then(Value::as_str))
        .collect();
    dids.sort_unstable();
    dids.dedup();
    dids
}

impl Ad4mMcpHandler {
    /// The facts about `dids` for the agent this session acts as.
    pub(crate) async fn authors(&self, dids: &[&str]) -> Authors {
        match self.session().await.ok().and_then(|s| s.acts_as_did()) {
            Some(me) => authors_of(&me, dids).await,
            None => Authors::new(),
        }
    }

    /// `answer` with `authors`: the facts about `dids`, by DID; no `authors` when none is known.
    /// Give it only the authors of verified links: the author of any other is only what the link
    /// claims. `answer` is an object whose keys are all the executor's, never an instance, whose
    /// keys a class names.
    pub(crate) async fn with_authors(&self, mut answer: Value, dids: &[&str]) -> Value {
        let authors = self.authors(dids).await;
        if let (false, Some(object)) = (authors.is_empty(), answer.as_object_mut()) {
            object.insert("authors".into(), json!(authors));
        }
        answer
    }

    /// Whose keys some author DIDs are
    #[tool(
        description = "Whose keys these author DIDs are, from the verified key logs, at most 64 DIDs in one call (as many keys as one answer looks up for the first time). Answers {\"authors\": {<did>: {identity, bot, same_identity_as_you}}}: identity is the root identity (did:scid) whose log lists the key, bot whether the key is a bot's, same_identity_as_you true, false, or \"unknown\"; key_removed: true marks a revoked or unlinked key. A DID with no known identity has no entry; one for whose key no log could be read yet has only same_identity_as_you: \"unknown\". true holds by the rule a link is admitted by: your key log was read from the store less than 60 s ago, so for up to 60 s after a revocation a key can still read as true; for a key in your own log, \"unknown\" when that read is older (the store did not answer since) or a fork of your log is recorded; a key in another identity's log is false even then. A key with your own identity and bot: false is your person's; another bot of the same identity is not. Never judge by a name: anyone can choose any name. instance_query, get_children, auth_status and the profile reads give the same map, under authors, for the authors they name; use this for a DID you have from elsewhere, such as a wake event, a link from query_links or an instance from instance_get. Facts are about the key now, not about a message."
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
