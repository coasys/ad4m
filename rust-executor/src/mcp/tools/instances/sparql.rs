//! `sparql_query`: raw read-only SPARQL on the dataset the caller reads.
//!
//! The same path as the `perspective.querySparql` RPC: the caller's perspective, its query
//! gate, and the store's read-only check.

use super::{error_json, Ad4mMcpHandler};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Parameters of a raw SPARQL query
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct SparqlQueryParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// One SPARQL 1.2 SELECT, ASK, CONSTRUCT or DESCRIBE query. The prefixes that
    /// describe_perspective lists under `prefixes` are declared already.
    pub query: String,
}

impl Ad4mMcpHandler {
    #[tool(
        description = "Run one read-only SPARQL 1.2 query on the links of a perspective that you may read. For questions instance_query cannot express: joins across classes, paths, aggregates. A link is the triple <source> <predicate> <target> in the default graph. SELECT returns a JSON array of rows, each binding a term {type: uri|literal|bnode|triple, value, datatype?, 'xml:lang'?}; ASK returns true or false; CONSTRUCT and DESCRIBE return a JSON array of {subject, predicate, object}, each such a term. The prefixes describe_perspective lists are declared already. Updates (INSERT, DELETE, ...) are refused: write with the instance_* tools or add_link."
    )]
    pub async fn sparql_query(&self, params: Parameters<SparqlQueryParams>) -> String {
        let p = params.0;
        let (perspective, gate) = match self.gated_readable_perspective(&p.perspective_id).await {
            Ok(admitted) => admitted,
            Err(e) => return e,
        };
        match perspective
            .sparql_query_cancellable(gate.stop(), p.query)
            .await
        {
            Ok(json) => json,
            Err(e) => error_json(format!("{e:#}")),
        }
    }
}
