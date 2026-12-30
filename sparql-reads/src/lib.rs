//! Read patterns of SPARQL queries.
//!
//! The *read set* of a query is a set of quad patterns. A changed quad can
//! change the result of the query only when it matches one of them, so a
//! live query runs again only for those quads.
//!
//! [`extract`] derives the templates of a parsed query from its algebra.
//! A [`ReadTemplate`] position is a constant, a wildcard, or a *scope
//! variable*: a variable the caller may bind to a term before it runs the
//! query. [`ReadTemplate::resolve`] turns a template into a [`ReadPattern`].
//!
//! # Guards
//!
//! A wildcard position can carry [`Guard`]s: conditions the term of a quad
//! must meet before the quad can join the rest of the query. In
//! `<urn:channel> <urn:has> ?m . ?m <urn:body> ?b` the `urn:body` pattern
//! reads only subjects that `urn:channel` has, so a body written in another
//! channel does not match. [`Facts`] answers the guards from the dataset.
//!
//! A guard comes from a part of the query the guarded pattern is joined
//! with. The parts are taken in one order, and a pattern is guarded only by
//! parts earlier in it. So when a write removes what a guard needs, that
//! removal itself matches an earlier pattern.
//!
//! # Open read sets
//!
//! A query that can read any quad has the pattern with every position open:
//! `DESCRIBE`, `SERVICE`, `FROM`, `GRAPH ?g` and a negated property set. A
//! variable predicate whose subject and object are neither constant nor
//! guarded reads every triple of its graph.

mod extract;
mod index;

pub use extract::{extract, extract_with, Extracted};
pub use index::ReadIndex;

use oxrdf::{GraphName, NamedNode, Quad, Term, Variable};
use std::collections::hash_map::DefaultHasher;
use std::collections::{BTreeSet, HashSet};
use std::hash::{BuildHasherDefault, Hash, Hasher};
use std::sync::Arc;

/// One position of a pattern in a template.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Slot<T> {
    /// A constant.
    Is(T),
    /// A scope variable. It becomes the binding in the scope when there is
    /// one, and a wildcard when there is none.
    Var(Variable),
    /// A wildcard.
    Any,
}

/// A position of a triple.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Position {
    Subject,
    Predicate,
    Object,
}

/// A condition on the term of one position.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Guard {
    /// The term is one of these, written as N-Triples writes them (`VALUES`, or a
    /// `FILTER` such as `sameTerm(?v, <c>)`).
    OneOf(Arc<BTreeSet<String>>),
    /// The dataset links the term over `predicate`: `term predicate other`
    /// when `outgoing`, `other predicate term` otherwise.
    Linked {
        predicate: NamedNode,
        outgoing: bool,
        graph: GraphName,
        other: Neighbour,
    },
    /// All guards of at least one of the branches hold (`UNION`).
    Any(Arc<[Arc<[Guard]>]>),
}

/// The other end of a [`Guard::Linked`].
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Neighbour {
    Is(Term),
    /// A term that meets all of these.
    Where(Arc<[Guard]>),
}

/// What the dataset holds, for the guards.
pub trait Facts {
    /// The terms linked to `term` over `predicate` in `graph`: the objects
    /// of `term` when `outgoing`, the subjects that point at it otherwise.
    /// `None` when the answer is not known or too long. A guard that gets
    /// `None` holds.
    fn neighbours(
        &self,
        term: &Term,
        predicate: &NamedNode,
        outgoing: bool,
        graph: &GraphName,
    ) -> Option<Vec<Term>>;
}

impl Guard {
    /// Returns `true` when `term` meets the guard.
    pub fn holds(&self, term: &Term, facts: &dyn Facts) -> bool {
        match self {
            Guard::OneOf(terms) => terms.contains(&term.to_string()),
            Guard::Linked {
                predicate,
                outgoing,
                graph,
                other,
            } => match facts.neighbours(term, predicate, *outgoing, graph) {
                None => true,
                Some(found) => found.iter().any(|n| match other {
                    Neighbour::Is(t) => t == n,
                    Neighbour::Where(guards) => guards.iter().all(|g| g.holds(n, facts)),
                }),
            },
            Guard::Any(branches) => branches
                .iter()
                .any(|all| all.iter().all(|g| g.holds(term, facts))),
        }
    }
}

/// The triple pattern inside a quoted triple in the object position.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct QuotedTemplate {
    pub s: Slot<Term>,
    pub p: Slot<Term>,
    pub o: Slot<Term>,
    pub guards: Vec<(Position, Guard)>,
}

/// A read pattern of a query, before the scope is known.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReadTemplate {
    pub s: Slot<Term>,
    pub p: Slot<Term>,
    pub o: Slot<Term>,
    pub g: Slot<GraphName>,
    /// When the subject is a variable or blank node: the constant predicates
    /// the query requires that node to have, this one among them.
    pub subject_requires: BTreeSet<NamedNode>,
    /// The pattern of the object when it is a quoted triple.
    pub quoted: Option<Box<QuotedTemplate>>,
    pub guards: Vec<(Position, Guard)>,
}

impl ReadTemplate {
    /// The pattern under `scope`. The last binding of a variable wins.
    pub fn resolve(&self, scope: &[(Variable, Term)]) -> ReadPattern {
        let bound = |v: &Variable| {
            scope
                .iter()
                .rev()
                .find(|(n, _)| n == v)
                .map(|(_, t)| t.clone())
        };
        let term = |slot: &Slot<Term>| match slot {
            Slot::Is(t) => Some(t.clone()),
            Slot::Var(v) => bound(v),
            Slot::Any => None,
        };
        // A subject or predicate position cannot hold a literal. A pinned
        // literal there matches nothing; a wildcard is the safe choice.
        let s = term(&self.s).filter(|t| !matches!(t, Term::Literal(_)));
        let p = match term(&self.p) {
            Some(Term::NamedNode(n)) => Some(n),
            _ => None,
        };
        let o = term(&self.o);
        let g = match &self.g {
            Slot::Is(g) => Some(g.clone()),
            Slot::Var(v) => match bound(v) {
                Some(Term::NamedNode(n)) => Some(GraphName::NamedNode(n)),
                _ => None,
            },
            Slot::Any => None,
        };
        let guards = self
            .guards
            .iter()
            .filter(|(position, _)| match position {
                Position::Subject => s.is_none(),
                Position::Predicate => p.is_none(),
                Position::Object => o.is_none(),
            })
            .cloned()
            .collect();
        ReadPattern { s, p, o, g, guards }
    }
}

/// A quad pattern: each position is a term or a wildcard (`None`).
#[derive(Clone, Debug, Default, PartialEq, Eq, Hash)]
pub struct ReadPattern {
    pub s: Option<Term>,
    pub p: Option<NamedNode>,
    pub o: Option<Term>,
    pub g: Option<GraphName>,
    /// Conditions on the wildcard positions.
    pub guards: Vec<(Position, Guard)>,
}

impl ReadPattern {
    /// The pattern that every quad matches.
    pub fn open() -> Self {
        ReadPattern::default()
    }

    /// Returns `true` when `quad` lies in the pattern, guards aside.
    pub fn matches(&self, quad: &Quad) -> bool {
        self.p.as_ref().is_none_or(|p| *p == quad.predicate)
            && self
                .s
                .as_ref()
                .is_none_or(|s| *s == Term::from(quad.subject.clone()))
            && self.o.as_ref().is_none_or(|o| *o == quad.object)
            && self.g.as_ref().is_none_or(|g| *g == quad.graph_name)
    }

    /// Returns `true` when the terms of `quad` meet the guards.
    pub fn admits(&self, quad: &Quad, facts: &dyn Facts) -> bool {
        self.guards.iter().all(|(position, guard)| {
            let term = match position {
                Position::Subject => Term::from(quad.subject.clone()),
                Position::Predicate => Term::from(quad.predicate.clone()),
                Position::Object => quad.object.clone(),
            };
            guard.holds(&term, facts)
        })
    }
}

/// A read pattern that is shared and carries its hash, computed once. Two
/// patterns with the same content are equal also when made apart.
#[derive(Clone, Debug)]
pub(crate) struct Shared {
    hash: u64,
    pattern: Arc<ReadPattern>,
}

impl Shared {
    pub(crate) fn new(pattern: ReadPattern) -> Self {
        let mut hasher = DefaultHasher::new();
        pattern.hash(&mut hasher);
        Shared {
            hash: hasher.finish(),
            pattern: Arc::new(pattern),
        }
    }
}

impl std::ops::Deref for Shared {
    type Target = ReadPattern;

    fn deref(&self) -> &ReadPattern {
        &self.pattern
    }
}

impl PartialEq for Shared {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.pattern, &other.pattern)
            || (self.hash == other.hash && self.pattern == other.pattern)
    }
}

impl Eq for Shared {}

impl Hash for Shared {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_u64(self.hash);
    }
}

/// A hasher for keys that hash to one `u64` that is already a hash.
#[derive(Default)]
pub(crate) struct Prehashed(u64);

impl Hasher for Prehashed {
    fn write(&mut self, bytes: &[u8]) {
        for b in bytes {
            self.0 = self.0.rotate_left(8) ^ u64::from(*b);
        }
    }

    fn write_u64(&mut self, n: u64) {
        self.0 = n;
    }

    fn finish(&self) -> u64 {
        self.0
    }
}

pub(crate) type ByHash = BuildHasherDefault<Prehashed>;

/// A set of read patterns: what one query reads.
#[derive(Clone, Debug, Default)]
pub struct ReadSet {
    pub(crate) patterns: HashSet<Shared, ByHash>,
}

impl ReadSet {
    pub fn insert(&mut self, pattern: ReadPattern) {
        self.patterns.insert(Shared::new(pattern));
    }

    pub fn extend(&mut self, other: &ReadSet) {
        self.patterns.extend(other.patterns.iter().cloned());
    }

    pub fn iter(&self) -> impl Iterator<Item = &ReadPattern> {
        self.patterns.iter().map(|p| &*p.pattern)
    }

    pub fn len(&self) -> usize {
        self.patterns.len()
    }

    pub fn is_empty(&self) -> bool {
        self.patterns.is_empty()
    }

    /// Returns `true` when `quad` matches a pattern of the set and meets its
    /// guards.
    pub fn matches(&self, quad: &Quad, facts: &dyn Facts) -> bool {
        self.iter()
            .any(|p| p.matches(quad) && p.admits(quad, facts))
    }
}
