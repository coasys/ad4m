//! Structured model queries over the AD4M perspective graph.
//!
//! This module implements the Rust-side query engine for AD4M's `@Subject`-class
//! model system.  TypeScript client code declares model classes with decorators
//! (`@Property`, `@HasMany`, `@Flag`, etc.) that map to RDF triples stored in an
//! Oxigraph SPARQL 1.2 store.  When a client calls `Model.query(&crate::perspectives::sparql_store::EvalStop::none(),...)`, the
//! request is serialised as a [`ModelQueryInput`] and executed here.
//!
//! # Query pipeline
//!
//! [`query::execute_model_query`] orchestrates the full pipeline:
//!
//! ```text
//! ┌─────────────┐     ┌──────────────────┐     ┌────────────┐
//! │  1. Shape    │────▶│  2. SPARQL build  │────▶│  3. Store  │
//! │  resolution  │     │  (conformance +   │     │  execution │
//! │  (shape.rs)  │     │   where clauses)  │     │            │
//! └─────────────┘     │  (sparql_builder)  │     └─────┬──────┘
//!                      └──────────────────┘           │
//!                              ┌──────────────────────┘
//!                              ▼
//! ┌─────────────┐     ┌──────────────────┐     ┌────────────────┐
//! │ 4. Hydration │────▶│  5. Filtering &  │────▶│  6. Getters &  │
//! │  (raw rows → │     │     sorting      │     │    relations   │
//! │   instances) │     │  (filtering.rs)  │     │  (getters.rs,  │
//! │ (hydration)  │     └──────────────────┘     │  relations.rs) │
//! └─────────────┘                               └───────┬────────┘
//!                                                       │
//!                              ┌────────────────────────┘
//!                              ▼
//!                      ┌──────────────────┐
//!                      │  7. Projections   │
//!                      │  (projection.rs)  │
//!                      └──────────────────┘
//! ```
//!
//! 1. **Shape resolution** ([`shape`]) — Load the model's SHACL shape from
//!    the store, or parse the JSON metadata sent by the TS client.  The shape
//!    describes properties, predicates, relations, flags, and getters.
//!
//! 2. **SPARQL construction** ([`sparql_builder`]) — Build conformance patterns
//!    (which triples make an instance "conform" to the model class) and
//!    where-clause filters.  Supports a two-phase pagination plan for large
//!    result sets.
//!
//! 3. **Store execution** — The generated SPARQL is run against the Oxigraph
//!    [`SparqlStore`](crate::perspectives::sparql_store::SparqlStore), returning
//!    `?source ?predicate ?target ?author ?timestamp` rows.
//!
//! 4. **Hydration** ([`hydration`]) — Raw SPARQL rows are grouped by `?source`
//!    (instance ID) and assembled into JSON objects with typed property values
//!    (using `literal:` URI parsing), collection arrays, timestamps, and author.
//!
//! 5. **Filtering & sorting** ([`filtering`]) — Where-clause conditions that
//!    could not be pushed into SPARQL (e.g. complex `Ops` on getter-computed
//!    properties) are evaluated in Rust.  Instances are then sorted according
//!    to the query's `order` specification.
//!
//! 6. **Getters & relations** ([`getters`], [`relations`]) — SPARQL getter
//!    expressions (`ASK` / `SELECT`) defined on properties or relations are
//!    evaluated in batched `VALUES` queries.  Reverse relations
//!    (`@BelongsTo`) and recursive eager-loading (`include`) are resolved.
//!
//! 7. **Projections** ([`projection`]) — Lightweight aggregations (count or
//!    list) over relation edges, computed with a single grouped SPARQL per
//!    projection key.
//!
//! # Sub-modules
//!
//! | Module | Responsibility |
//! |--------|---------------|
//! | [`types`] | All data structures: query DSL input types, shape metadata, internal query plans |
//! | [`utils`] | SPARQL injection prevention, `literal:` URI parsing, IRI validation |
//! | [`shape`] | Loading model shapes from the SHACL store or from client-provided JSON |
//! | [`sparql_builder`] | Generating SPARQL query strings (conformance, where-clauses, pagination) |
//! | [`hydration`] | Converting raw SPARQL result rows into hydrated JSON instances |
//! | [`filtering`] | Post-hydration where-clause matching and multi-key sorting |
//! | [`link_author`] | `where` `author`: nested per link (`{ p: { eq, author } }`), bare per instance, side by side both |
//! | [`getters`] | Evaluating `ASK`/`SELECT` getter expressions in batched queries |
//! | [`relations`] | Resolving reverse relations and recursive `include` eager-loading |
//! | [`projection`] | Computing projection aggregations (counts and filtered lists) |
//! | [`links`] | Per-link rows on request (`links` → `__links`), including undeclared predicates |
//! | [`query`] | Top-level orchestrator that wires the whole pipeline together |
//! | [`index_path`] | The ids of the newest (or oldest) page of a class or an abstract class, from the scope index |
//! | [`union`] | One query over several classes: per-class rows, one classification, one sort and page over the union |
//! | [`cursor`] | Keyset cursors (`after` / `nextCursor`) for the timestamp order |
//! | [`abstract_classes`] | Abstract classes: the concrete classes one reads, and the views it reads them through |
//! | [`builtin_classes`] | Built-in abstract classes (`ad4m://TextContent`, `ad4m://Container`), addressed by URI and never stored |
//! | [`containment`] | Containment through `Container`: the edge set, and the patterns and rows that read it |

pub(crate) mod abstract_classes;
pub(crate) mod builtin_classes;
#[cfg(test)]
mod collection_provenance_tests;
pub(crate) mod construct;
pub(crate) mod containment;
#[cfg(test)]
mod current_value_tests;
mod cursor;
mod eval_transform;
mod filtering;
mod getters;
mod hydration;
#[cfg(test)]
mod id_list_plan_tests;
#[cfg(test)]
mod include_limit_tests;
#[cfg(test)]
mod index_measure_tests;
#[cfg(test)]
mod index_membership_tests;
pub(crate) mod index_path;
#[cfg(test)]
mod index_path_tests;
#[cfg(test)]
mod integration_tests;
mod link_author;
#[cfg(test)]
mod link_author_tests;
#[cfg(test)]
mod link_status_relation_tests;
#[cfg(test)]
mod link_status_tests;
mod links;
#[cfg(test)]
mod page_before_resolve_tests;
#[cfg(test)]
mod per_anchor_tests;
#[cfg(test)]
mod polymorphic_default_tests;
mod projection;
#[cfg(test)]
mod proof_valid_tests;
mod query;
mod relations;
#[cfg(test)]
mod resolve_selection_tests;
#[cfg(test)]
mod round_trip_tests;
#[cfg(test)]
mod selection_guard_tests;
pub(crate) mod shape;
pub(crate) mod sparql_builder;
#[cfg(test)]
mod sparql_mapper_golden_tests;
#[cfg(test)]
mod test_helpers;
#[cfg(test)]
mod timestamp_probe_tests;
pub(crate) mod types;
mod union;
pub(crate) mod utils;

pub use construct::{construct_roots, read_roots};
pub(crate) use cursor::{refuse_unsupported_cursor, KeysetCursor};
/// The per-value condition evaluator, shared with the flow engine so a
/// `fromRole` rule's `author` condition means the same thing whether it is
/// applied to a grant row here or to a revocation tombstone there.
pub(crate) use filtering::matches_condition;
pub(crate) use getters::conformance_predicates;
pub use getters::evaluate_getters_batch;
pub(crate) use links::{links_rows, links_trigger_predicates};
pub use query::{execute_model_query, execute_model_query_stopped};
pub use relations::resolve_reverse_relations;
pub(crate) use shape::{load_shape_from_store, MissingShape};
pub(crate) use sparql_builder::existence_predicates;
pub use types::{
    constrain_ids, take_produced_by_flow, IncludeValue, ModelQueryInput, ModelQueryResult,
    ModelShape, OrderDirection, ProducedByFlowFilter, ProjectionInput, Scope, ShapeResolver,
    WhereCondition, WhereOps,
};
pub(crate) use union::refuse_union_reads;
pub use union::{execute_union_query, execute_union_query_with_views, QueryClasses};
/// Re-export the shared IRI-safety predicate so write-side callers
/// (e.g. `perspective_instance::resolve_property_value`,
/// `mcp::tools::create_property_expression`) can gate raw-`NamedNode`
/// storage on the same rule the SPARQL query builder uses.  See
/// [`utils::is_safe_iri_target`] for the full contract.
pub use utils::is_safe_iri_target;
