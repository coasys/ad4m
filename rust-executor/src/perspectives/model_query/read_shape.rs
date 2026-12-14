//! What the compiler knows about one class: its class IRI and how each field is stored.

use super::types::ModelShape;
use std::collections::HashMap;
use std::sync::Arc;

/// One field of a class.
#[derive(Debug, Clone, Default)]
pub struct ReadField {
    pub name: String,
    /// The link predicate. Empty for a field that only a getter fills.
    pub predicate: String,
    pub relation: bool,
    /// Holds a list.
    pub collection: bool,
    /// Read from the other end: `value --predicate--> instance`.
    pub reverse: bool,
    /// The class marker, which each instance has.
    /// The store keeps the winning value of this field in the current-value graph.
    pub current: bool,
    /// The ordering strategy of a list that has a stored order (`ad4m://collection_order`).
    pub ordering: Option<String>,
    /// The relation declares that its members can be of more than one class.
    pub polymorphic: bool,
    /// The relation names no class for its members.
    pub untyped: bool,
    /// The class IRI that the relation declares. Members that are not of it are not read.
    pub target: Option<String>,
    /// The language that holds the content: the link target is an address.
    pub resolve_language: bool,
    /// A list of plain values, not of instances.
    pub scalar: bool,
    /// SPARQL that computes the value, with `<Base>` for the instance.
    pub getter: Option<String>,
    /// Read from Local links only.
    pub local: bool,
    /// The test that a member read through the getter must meet.
    pub target_where: Option<Arc<TargetWhere>>,
}

/// The `where` that a relation declares for its members, over the values of their properties.
#[derive(Debug, Clone)]
pub struct TargetWhere {
    /// A class of the properties that the test names, each read as a value.
    pub shape: ReadShape,
    /// `None` for a test that cannot be expressed: it holds for no member.
    pub filter: Option<super::ir::Filter>,
}

impl ReadField {
    /// A projection counts or lists the values of any field with a predicate, a relation or not.
    pub fn projectable(&self) -> bool {
        self.relation || !self.predicate.is_empty() || self.getter.is_some()
    }
}

/// How an id is known to be an instance of a class.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Membership {
    /// The class has a flag or a required property: the type index holds its instances.
    Type,
    /// The class has an initial value and no rule: an instance has a link of this predicate.
    Link(String),
    /// The class has no rule: an instance has a link of one of these predicates.
    Any(Vec<String>),
    /// The class has required triples but the type index is out of date (a bulk import or a
    /// shape change is under way, or the class has no rule): an instance has every one of these
    /// links, with this value when there is one.
    Structural(Vec<(String, Option<String>)>),
    /// The class has required triples that no query can write: nothing is an instance.
    Never,
}

impl Membership {
    /// Whether a test of the class is a pattern on the class's required links, or on the type
    /// index, rather than on one link of an instance.
    pub fn tests_class(&self) -> bool {
        matches!(
            self,
            Membership::Type | Membership::Structural(_) | Membership::Never
        )
    }
}

/// A class, as the compiler reads it.
#[derive(Debug, Clone)]
pub struct ReadShape {
    pub name: String,
    pub class_iri: String,
    pub is_abstract: bool,
    /// The number of fields an instance must have.
    pub required: usize,
    pub member: Membership,
    /// The class marker with its constant IRI value: the ordered index orders by its link.
    pub flag: Option<(String, Option<String>)>,
    /// The first required field when the class has no flag.
    pub probe: Option<String>,
    pub fields: Vec<ReadField>,
    /// The class as its shape declares it, for the reads that follow the store query.
    pub model: Option<Arc<ModelShape>>,
}

impl ReadShape {
    pub fn field(&self, name: &str) -> Option<&ReadField> {
        self.fields.iter().find(|f| f.name == name)
    }

    /// The predicates whose links give an instance its times and author: those of its own data. A
    /// relation to the instances of a class does not change the instance.
    pub fn timed_predicates(&self, shapes: &Shapes) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        for f in &self.fields {
            let linked = f.relation && shapes.member_class(f).is_some();
            if !f.reverse
                && f.getter.is_none()
                && !f.predicate.is_empty()
                && !linked
                && !out.contains(&f.predicate)
            {
                out.push(f.predicate.clone());
            }
        }
        out
    }
}

/// The classes of a perspective, by class IRI.
#[derive(Debug, Clone, Default)]
pub struct Shapes {
    by_iri: HashMap<String, Arc<ReadShape>>,
}

impl Shapes {
    pub fn new(shapes: impl IntoIterator<Item = Arc<ReadShape>>) -> Self {
        Shapes {
            by_iri: shapes
                .into_iter()
                .map(|s| (s.class_iri.clone(), s))
                .collect(),
        }
    }

    pub fn get(&self, class_iri: &str) -> Option<&Arc<ReadShape>> {
        self.by_iri.get(class_iri)
    }

    /// The class that a query names by its class name or by its IRI.
    pub fn named(&self, name: &str) -> Option<&Arc<ReadShape>> {
        self.all().find(|s| {
            s.name == name
                || s.class_iri == name
                || crate::perspectives::shacl_parser::class_name_of(&s.class_iri) == name
        })
    }

    pub fn all(&self) -> impl Iterator<Item = &Arc<ReadShape>> {
        self.by_iri.values()
    }

    /// The class IRI each member of a relation must have: none when the relation declares no
    /// class, or a class that neither the type index nor its required links identify.
    pub fn member_class<'a>(&self, field: &'a ReadField) -> Option<&'a str> {
        let target = field.target.as_deref()?;
        let shape = self.get(target)?;
        shape.member.tests_class().then_some(target)
    }
}
