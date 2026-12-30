//! Structured model queries over the AD4M perspective graph.
//!
//! This module implements the Rust-side query engine for AD4M's `@Subject`-class
//! model system.  TypeScript client code declares model classes with decorators
//! (`@Property`, `@HasMany`, `@Flag`, etc.) that map to RDF triples stored in an
//! Oxigraph SPARQL 1.2 store.  When a client calls `Model.query(...)`, the
//! request is serialised as a [`ModelQueryInput`] and executed here.
//!
//! # Query pipeline
//!
//! [`read::read_model`] reads one class, [`union::read_union`] several:
//!
//! ```text
//! ModelQueryInput + ModelShape
//!   -> lower    the read (ir.rs), over the fields of each shape (read_shape.rs)
//!   -> compile  one SPARQL query: the page as a sub-select, a LATERAL branch per field, and
//!               inside the branch of a relation its includes, to any depth
//!   -> rows     instances, their includes and counts
//! ```
//!
//! [`read`] runs more queries only for what one query cannot give: the total of a full page, a
//! walk that is bounded at each depth, an include with its own link options, and `links`.
//!
//! The store filters, orders and pages. [`late`] does it in Rust only for values that the store
//! does not hold: those a Language resolves.
//!
//! # Sub-modules
//!
//! | Module | Responsibility |
//! |--------|---------------|
//! | [`types`] | The query input types and the shape metadata |
//! | [`utils`] | SPARQL injection prevention, `literal:` URI parsing, IRI validation |
//! | [`shape`] | Loading model shapes from the SHACL store or from client-provided JSON |
//! | [`ir`] | The read: filter, sort, page, includes, counts |
//! | [`read_shape`] | The fields of a class as the compiler reads them |
//! | [`lower`] | From the query input to the read; what is refused is refused here |
//! | [`compile`] | From the read to SPARQL |
//! | [`rows`] | From the rows of the query to instances |
//! | [`read`] | The entry point: runs the queries and puts the answers together |
//! | [`union`] | One query over several classes |
//! | `own_options` | An include with its own `linkStatus`, read on its own |
//! | [`late`] | `where`, `order` and the page for values that a Language resolves |
//! | [`getter_query`] | The SPARQL of a getter, and the predicates a getter reads |
//! | [`construct`] | A `CONSTRUCT` over the answer of a model query |
//! | [`links`] | Per-link rows on request (`links` → `__links`), including undeclared predicates |
//! | [`abstract_classes`] | Abstract classes: the concrete classes one reads, and the views it reads them through |
//! | [`builtin_classes`] | Built-in abstract classes (`ad4m://TextContent`, `ad4m://Container`), addressed by URI and never stored |
//! | [`containment`] | Containment through `Container`: the edge set, and the patterns and rows that read it |
//! | [`membership`] | A class test as patterns over the links: the class's flags and required properties |

pub(crate) mod abstract_classes;
pub(crate) mod builtin_classes;
#[cfg(test)]
mod collection_provenance_tests;
pub(crate) mod compile;
pub(crate) mod construct;
pub(crate) mod containment;
#[cfg(test)]
mod creation_order_tests;
#[cfg(test)]
mod current_value_tests;
mod eval_transform;
mod getter_query;
#[cfg(test)]
mod getter_query_tests;
#[cfg(test)]
mod id_list_plan_tests;
#[cfg(test)]
mod include_limit_tests;
#[cfg(test)]
mod integration_tests;
pub(crate) mod ir;
mod late;
#[cfg(test)]
mod lateral_tests;
#[cfg(test)]
mod link_author_tests;
#[cfg(test)]
mod link_status_relation_tests;
#[cfg(test)]
mod link_status_tests;
mod links;
pub(crate) mod lower;
pub(crate) mod membership;
#[cfg(test)]
mod membership_tests;
#[cfg(test)]
mod ordered_compiled_tests;
#[cfg(test)]
mod ordered_index_tests;
mod own_options;
#[cfg(test)]
mod own_options_tests;
#[cfg(test)]
mod page_before_resolve_tests;
#[cfg(test)]
mod polymorphic_default_tests;
#[cfg(test)]
mod proof_valid_tests;
pub(crate) mod read;
pub(crate) mod read_shape;
#[cfg(test)]
mod resolve_selection_tests;
#[cfg(test)]
mod round_trip_tests;
pub(crate) mod rows;
#[cfg(test)]
mod rows_tests;
#[cfg(test)]
mod selection_guard_tests;
pub(crate) mod shape;
#[cfg(test)]
pub(crate) mod test_helpers;
pub(crate) mod types;
mod union;
pub(crate) mod utils;
#[cfg(test)]
pub(super) mod vectors_tests;

pub use construct::{construct_roots, read_roots};
pub(crate) use getter_query::conformance_predicates;
/// The per-value condition evaluator, shared with the flow engine so a
/// `fromRole` rule's `author` condition means the same thing whether it is
/// applied to a grant row here or to a revocation tombstone there.
pub(crate) use late::matches_condition;
pub(crate) use links::{links_rows, links_trigger_predicates};
pub use read::read_model;
pub(crate) use shape::{existence_predicates, load_shape_from_store, MissingShape};
pub use types::{
    constrain_ids, take_produced_by_flow, ContainedScope, IncludeValue, ModelQueryInput,
    ModelQueryResult, ModelShape, OrderDirection, ProducedByFlowFilter, ProjectionInput, Scope,
    ShapeResolver, WhereCondition, WhereOps,
};
pub(crate) use union::refuse_union_reads;
pub use union::{read_union, QueryClasses};
/// Re-export the shared IRI-safety predicate so write-side callers
/// (e.g. `perspective_instance::resolve_property_value`,
/// `mcp::tools::create_property_expression`) can gate raw-`NamedNode`
/// storage on the same rule the SPARQL query builder uses.  See
/// [`utils::is_safe_iri_target`] for the full contract.
pub use utils::is_safe_iri_target;
