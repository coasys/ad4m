//! The query object the compiler reads ([`super::compile::compile`]).
//!
//! A comparison asks about the values a field has. An absent value (no link, or an empty string)
//! matches no comparison; `exists` is the one operator that asks about absence.

use serde::Deserialize;
use serde_json::Value;
use std::collections::BTreeMap;

/// A comparison operator.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum Op {
    Eq,
    Ne,
    Lt,
    Lte,
    Gt,
    Gte,
    In,
    Nin,
    Contains,
    StartsWith,
    EndsWith,
    Exists,
}

/// Who wrote a link: the author is one of `in`, none of `not_in`, and contains `contains`.
#[derive(Debug, Clone, Default, PartialEq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct AuthorTest {
    #[serde(default, rename = "in")]
    pub any_of: Option<Vec<String>>,
    #[serde(default)]
    pub not_in: Option<Vec<String>>,
    #[serde(default)]
    pub contains: Option<String>,
    /// The test comes from an `author` beside the conditions in one `where` object, not from one
    /// nested under this condition. It then applies only where there is a link: a getter has none.
    #[serde(default)]
    pub beside: bool,
}

/// A test of the link that a projection follows from an instance to a member. One link must pass
/// both parts.
#[derive(Debug, Clone, Default, Deserialize)]
pub struct LinkTest {
    #[serde(default)]
    pub author: Option<AuthorTest>,
    /// Tests of the time of the link: leaves of `timestamp`, or an `and` of them.
    #[serde(default)]
    pub at: Option<Box<Filter>>,
}

/// The quantifier of a [`Filter::Rel`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum Quantifier {
    Exists,
    Some,
    None,
}

/// A boolean expression over the instances of a class.
#[derive(Debug, Clone, Deserialize)]
#[serde(untagged)]
pub enum Filter {
    Leaf {
        field: String,
        op: Op,
        /// A scalar, `null`, or a list of scalars.
        #[serde(default)]
        value: Value,
        #[serde(default, rename = "caseSensitive")]
        case_sensitive: Option<bool>,
        #[serde(default)]
        author: Option<AuthorTest>,
    },
    And {
        and: Vec<Filter>,
    },
    Or {
        or: Vec<Filter>,
    },
    Not {
        not: Box<Filter>,
    },
    /// Leaves of one field that one of its links must pass together: the operators of one
    /// condition, such as the two bounds of `between`.
    OneLink {
        #[serde(rename = "oneLink")]
        one_link: Vec<Filter>,
    },
    /// A question about the members of a relation. Its `author` restricts the links of the
    /// relation.
    Rel {
        rel: String,
        op: Quantifier,
        #[serde(default, rename = "where")]
        where_filter: Option<Box<Filter>>,
        #[serde(default)]
        author: Option<AuthorTest>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum Dir {
    Asc,
    Desc,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum Nulls {
    First,
    Last,
}

#[derive(Debug, Clone, Deserialize)]
pub struct SortKey {
    /// A field, `id`, an aggregate alias, or a dotted path through to-one relations.
    pub by: String,
    pub dir: Dir,
    #[serde(default)]
    pub nulls: Option<Nulls>,
}

#[derive(Debug, Clone, Default, Deserialize)]
pub struct Page {
    #[serde(default)]
    pub limit: Option<usize>,
    #[serde(default)]
    pub offset: Option<usize>,
}

pub type IncludeMap = BTreeMap<String, IncludeSpec>;

/// One include: the members of a relation read as records, ids or one record.
#[derive(Debug, Clone, Default, Deserialize)]
#[serde(from = "RawInclude")]
pub struct IncludeSpec {
    /// The relation, when the key of the include is an alias and not the relation.
    pub over: Option<String>,
    pub filter: Option<Filter>,
    pub sort: Vec<SortKey>,
    pub page: Option<Page>,
    pub select: Option<Vec<String>>,
    pub include: IncludeMap,
    pub aggregate: Vec<Aggregation>,
    /// Give one record or `null`, not a list.
    pub first: bool,
    /// Give each member as its id, not as a record.
    pub ids: bool,
    /// Read each member as its most specific class by the membership rule.
    pub polymorphic: Option<bool>,
    /// Class IRIs that come first when a member is of more than one class.
    pub prefer_classes: Vec<String>,
    /// Read every member the relation reaches, at any depth.
    pub transitive: bool,
    /// Keep the members whose link passes.
    pub linked: Option<LinkTest>,
    /// The class of the members, when the relation names none.
    pub target: Option<String>,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum RawInclude {
    /// `true` and `false` both name the include with its defaults.
    Flag(#[allow(dead_code)] bool),
    Spec(Box<RawSpec>),
}

#[derive(Default, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
struct RawSpec {
    #[serde(default)]
    over: Option<String>,
    #[serde(default)]
    filter: Option<Filter>,
    #[serde(default)]
    sort: Vec<SortKey>,
    #[serde(default)]
    page: Option<Page>,
    #[serde(default)]
    select: Option<Vec<String>>,
    #[serde(default)]
    include: IncludeMap,
    #[serde(default)]
    aggregate: Vec<Aggregation>,
    #[serde(default)]
    first: bool,
    #[serde(default)]
    ids: bool,
    #[serde(default)]
    polymorphic: Option<bool>,
    #[serde(default)]
    prefer_classes: Vec<String>,
    #[serde(default)]
    transitive: bool,
    #[serde(default)]
    linked: Option<LinkTest>,
    #[serde(default)]
    target: Option<String>,
}

impl From<RawInclude> for IncludeSpec {
    fn from(raw: RawInclude) -> Self {
        let spec = match raw {
            RawInclude::Flag(_) => RawSpec::default(),
            RawInclude::Spec(spec) => *spec,
        };
        IncludeSpec {
            over: spec.over,
            filter: spec.filter,
            sort: spec.sort,
            page: spec.page,
            select: spec.select,
            include: spec.include,
            aggregate: spec.aggregate,
            first: spec.first,
            ids: spec.ids,
            polymorphic: spec.polymorphic,
            prefer_classes: spec.prefer_classes,
            transitive: spec.transitive,
            linked: spec.linked,
            target: spec.target,
        }
    }
}

/// `count` of the members of a relation. The other aggregates of WE are not answered.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Aggregation {
    /// The field of each row that holds the result. A sort key can name it.
    pub r#as: String,
    /// The relation to count.
    pub over: String,
    #[serde(default)]
    pub filter: Option<Filter>,
    /// Count everything the relation reaches, at any depth.
    #[serde(default)]
    pub transitive: bool,
    /// The class of the members that the filter reads, when the relation names none.
    #[serde(default)]
    pub target: Option<String>,
    /// Count the members whose link passes.
    #[serde(default)]
    pub linked: Option<LinkTest>,
}

/// One way a node holds another: a link of `predicate`, from an instance of the class of
/// `holder` if set ([`super::membership::holder_test`]).
#[derive(Debug, Clone, Deserialize)]
pub struct Edge {
    pub predicate: String,
    #[serde(skip)]
    pub holder: Option<std::sync::Arc<super::types::ModelShape>>,
}

/// A walk from anchors to the instances: `anchor --edge--> instance`, or the other way when
/// `inbound`.
#[derive(Debug, Clone, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct Walk {
    pub ids: Vec<String>,
    pub edges: Vec<Edge>,
    #[serde(default)]
    pub inbound: bool,
    #[serde(default)]
    pub transitive: bool,
    #[serde(default)]
    pub max_depth: Option<usize>,
    /// One step that keeps this number of instances for each anchor.
    #[serde(default)]
    pub limit_per_anchor: Option<usize>,
    /// One step for each number: how many instances each node of that depth keeps.
    #[serde(default)]
    pub levels: Option<Vec<usize>>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum LinkStatusOnly {
    Shared,
    Local,
}

/// A read of the instances of one or more classes.
#[derive(Debug, Clone, Default, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ReadQuery {
    #[serde(default)]
    pub filter: Option<Filter>,
    #[serde(default)]
    pub sort: Vec<SortKey>,
    #[serde(default)]
    pub limit: Option<usize>,
    #[serde(default)]
    pub offset: Option<usize>,
    #[serde(default)]
    pub select: Option<Vec<String>>,
    #[serde(default)]
    pub include: IncludeMap,
    #[serde(default)]
    pub aggregate: Vec<Aggregation>,
    #[serde(default)]
    pub walk: Option<Walk>,
    /// Read only these instances.
    #[serde(default)]
    pub ids: Option<Vec<String>>,
    #[serde(default)]
    pub link_status: Option<LinkStatusOnly>,
    /// The read is over a union or the classes of an abstract class: an order on the time of
    /// creation takes the first link of each instance, which is the time that its row carries.
    #[serde(default)]
    pub union: bool,
    /// Class IRIs that come first when an instance of a read of several classes is of more than one.
    #[serde(default)]
    pub prefer_classes: Vec<String>,
    /// Give the number of instances before `limit` and `offset`.
    #[serde(default)]
    pub count: bool,
}
