//! The read templates of a parsed query.
//!
//! The walk takes the query one *group* at a time: the parts that are joined
//! and that every solution of the group must satisfy. It takes the parts of a
//! group in one order. A part that ties a variable down (`VALUES`, a
//! `FILTER(sameTerm(?v, <c>))`, a triple
//! with a constant end, a link from a variable already tied down) gives that
//! variable a [`Guard`] for the parts after it. `OPTIONAL`, `MINUS` and
//! `EXISTS` come last and take all guards of their group; their own guards
//! stay inside them.
//!
//! A sub-select without `LIMIT` or `OFFSET` joins its rows to the group on the
//! variables it projects, so a row the group's guards rule out cannot change
//! the result: those guards hold inside it, and its links are followed from
//! them.

use crate::{Guard, Neighbour, Position, QuotedTemplate, ReadTemplate, Slot};
use oxrdf::vocab::rdf;
use oxrdf::{GraphName, NamedNode, Term, Variable};
use spargebra::algebra::{
    AggregateExpression, Expression, GraphPattern, OrderExpression, PropertyPathExpression,
};
use spargebra::term::{GroundTerm, NamedNodePattern, TermPattern, TriplePattern};
use spargebra::Query;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::Arc;

/// The longest chain of links a guard follows.
const GUARD_DEPTH: usize = 3;

/// What [`extract`] found.
#[derive(Debug, Default)]
pub struct Extracted {
    pub templates: Vec<ReadTemplate>,
}

/// The read templates of a query. Every link of the query can guard.
pub fn extract(query: &Query) -> Extracted {
    extract_with(query, &|_, _| true)
}

/// The read templates of a query. `may_guard(predicate, graph)` says whether
/// the [`crate::Facts`] of the caller can answer a link over `predicate` in
/// `graph`, so that a guard may use it.
pub fn extract_with(
    query: &Query,
    may_guard: &dyn Fn(&NamedNode, &GraphName) -> bool,
) -> Extracted {
    let (pattern, dataset, describe) = match query {
        Query::Select {
            pattern, dataset, ..
        }
        | Query::Ask {
            pattern, dataset, ..
        }
        | Query::Construct {
            pattern, dataset, ..
        } => (pattern, dataset, false),
        Query::Describe {
            pattern, dataset, ..
        } => (pattern, dataset, true),
    };
    let mut walk = Walk {
        may_guard,
        templates: Vec::new(),
    };
    // A `DESCRIBE` reads whatever the store says of its resources, and a
    // `FROM` clause changes what the default graph is.
    if describe || dataset.is_some() {
        walk.open();
    } else {
        walk.top(pattern);
    }
    Extracted {
        templates: walk.templates,
    }
}

/// The scope variables that a position may pin. `None` means every variable.
#[derive(Clone)]
struct Pins(Option<HashSet<Variable>>);

impl Pins {
    fn none() -> Pins {
        Pins(Some(HashSet::new()))
    }

    fn has(&self, v: &Variable) -> bool {
        self.0.as_ref().is_none_or(|s| s.contains(v))
    }

    /// Only the variables of `keep` stay pinned.
    fn only(&self, keep: &HashSet<Variable>) -> Pins {
        Pins(Some(match &self.0 {
            None => keep.clone(),
            Some(s) => s.intersection(keep).cloned().collect(),
        }))
    }
}

/// The guards of one variable or blank node.
#[derive(Clone, Default)]
struct Held {
    guards: Vec<Guard>,
    /// Set when one of them ties the variable to constants of the query.
    strong: bool,
    /// Set when they come from the group around a sub-select. A link from
    /// such a variable is followed before a constant inside the sub-select.
    outer: bool,
    depth: usize,
    /// The predicates the query requires the node to have as a subject.
    requires: BTreeSet<NamedNode>,
}

/// The guards of the variables of a group, by name.
type Guards = HashMap<String, Held>;

/// One part of a group.
enum Item<'q> {
    Triple(&'q TriplePattern, GraphName, Pins),
    Path {
        subject: &'q TermPattern,
        path: &'q PropertyPathExpression,
        object: &'q TermPattern,
        graph: GraphName,
    },
    Values(&'q [Variable], &'q [Vec<Option<GroundTerm>>]),
    Union(&'q GraphPattern, &'q GraphPattern, GraphName, Pins),
    /// A sub-select, or any nested query form. It is evaluated on its own.
    SubSelect(&'q GraphPattern, GraphName, Pins),
    /// The right side of a lateral join. It sees the bindings of the left.
    Lateral(&'q GraphPattern, GraphName, Pins),
    /// The right side of an `OPTIONAL` or a `MINUS`.
    Absent(&'q GraphPattern, GraphName, Pins),
    Expr(&'q Expression, GraphName, Pins),
    /// A `FILTER` of the group: every solution of the group satisfies it.
    Filter(&'q Expression, GraphName, Pins),
}

struct Walk<'a> {
    may_guard: &'a dyn Fn(&NamedNode, &GraphName) -> bool,
    templates: Vec<ReadTemplate>,
}

impl Walk<'_> {
    /// A read of anything.
    fn open(&mut self) {
        self.templates.push(ReadTemplate {
            s: Slot::Any,
            p: Slot::Any,
            o: Slot::Any,
            g: Slot::Any,
            subject_requires: BTreeSet::new(),
            quoted: None,
            guards: Vec::new(),
        });
    }

    /// The solution modifiers of the query itself. A scope binds through them.
    fn top(&mut self, mut pattern: &GraphPattern) {
        let all = Pins(None);
        let mut items = Vec::new();
        let mut top = true;
        loop {
            match pattern {
                GraphPattern::Project { inner, .. } if top => {
                    top = false;
                    pattern = inner;
                }
                GraphPattern::Distinct { inner }
                | GraphPattern::Reduced { inner }
                | GraphPattern::Slice { inner, .. } => pattern = inner,
                GraphPattern::OrderBy { inner, expression } => {
                    let pins = all.only(&certain(inner));
                    for e in expression {
                        let (OrderExpression::Asc(e) | OrderExpression::Desc(e)) = e;
                        items.push(Item::Expr(e, GraphName::DefaultGraph, pins.clone()));
                    }
                    top = false;
                    pattern = inner;
                }
                GraphPattern::Group {
                    inner, aggregates, ..
                } => {
                    push_aggregates(aggregates, GraphName::DefaultGraph, &mut items);
                    top = false;
                    pattern = inner;
                }
                GraphPattern::Filter { expr, inner } => {
                    items.push(Item::Filter(
                        expr,
                        GraphName::DefaultGraph,
                        all.only(&certain(inner)),
                    ));
                    top = false;
                    pattern = inner;
                }
                GraphPattern::Extend {
                    inner, expression, ..
                } => {
                    items.push(Item::Expr(
                        expression,
                        GraphName::DefaultGraph,
                        all.only(&certain(inner)),
                    ));
                    top = false;
                    pattern = inner;
                }
                _ => break,
            }
        }
        self.flatten(pattern, &GraphName::DefaultGraph, &all, &mut items);
        self.group(items, Guards::new());
    }

    fn flatten<'q>(
        &mut self,
        pattern: &'q GraphPattern,
        graph: &GraphName,
        pins: &Pins,
        items: &mut Vec<Item<'q>>,
    ) {
        match pattern {
            GraphPattern::Bgp { patterns } => items.extend(
                patterns
                    .iter()
                    .map(|t| Item::Triple(t, graph.clone(), pins.clone())),
            ),
            GraphPattern::Path {
                subject,
                path,
                object,
            } => items.push(Item::Path {
                subject,
                path,
                object,
                graph: graph.clone(),
            }),
            GraphPattern::Join { left, right } => {
                self.flatten(left, graph, pins, items);
                self.flatten(right, graph, pins, items);
            }
            GraphPattern::Lateral { left, right } => {
                self.flatten(left, graph, pins, items);
                items.push(Item::Lateral(
                    right,
                    graph.clone(),
                    pins.only(&certain(left)),
                ));
            }
            GraphPattern::Minus { left, right } => {
                self.flatten(left, graph, pins, items);
                items.push(Item::Absent(
                    right,
                    graph.clone(),
                    pins.only(&certain(left)),
                ));
            }
            GraphPattern::LeftJoin {
                left,
                right,
                expression,
            } => {
                let right_pins = pins.only(&certain(left));
                self.flatten(left, graph, pins, items);
                if let Some(e) = expression {
                    items.push(Item::Expr(e, graph.clone(), right_pins.clone()));
                }
                items.push(Item::Absent(right, graph.clone(), right_pins));
            }
            GraphPattern::Filter { expr, inner } => {
                items.push(Item::Filter(
                    expr,
                    graph.clone(),
                    pins.only(&certain(inner)),
                ));
                self.flatten(inner, graph, pins, items);
            }
            GraphPattern::Extend {
                inner, expression, ..
            } => {
                items.push(Item::Expr(
                    expression,
                    graph.clone(),
                    pins.only(&certain(inner)),
                ));
                self.flatten(inner, graph, pins, items);
            }
            GraphPattern::Graph { name, inner } => match name {
                NamedNodePattern::NamedNode(n) => {
                    self.flatten(inner, &GraphName::NamedNode(n.clone()), pins, items)
                }
                // Which graphs there are depends on every quad.
                NamedNodePattern::Variable(_) => self.open(),
            },
            GraphPattern::Union { left, right } => {
                items.push(Item::Union(left, right, graph.clone(), pins.clone()))
            }
            GraphPattern::Values {
                variables,
                bindings,
            } => items.push(Item::Values(variables, bindings)),
            // What a remote endpoint answers can change without a write here.
            GraphPattern::Service { .. } => self.open(),
            GraphPattern::OrderBy { .. }
            | GraphPattern::Project { .. }
            | GraphPattern::Distinct { .. }
            | GraphPattern::Reduced { .. }
            | GraphPattern::Slice { .. }
            | GraphPattern::Group { .. } => {
                items.push(Item::SubSelect(pattern, graph.clone(), pins.clone()))
            }
        }
    }

    /// Emits the templates of a group whose variables already hold
    /// `inherited`, and returns the guards the group itself gives.
    fn group(&mut self, items: Vec<Item<'_>>, inherited: Guards) -> Guards {
        let mut guards = inherited;
        let mut added = Guards::new();
        let mut done = vec![false; items.len()];
        for item in &items {
            let found = match item {
                Item::Triple(triple, _, _) => triple_requirement(triple),
                Item::Union(left, right, _, _) => both(required(left), required(right)),
                Item::SubSelect(pattern, _, _) | Item::Lateral(pattern, _, _) => required(pattern),
                _ => continue,
            };
            for (name, predicates) in found {
                guards.entry(name).or_default().requires.extend(predicates);
            }
        }

        for (i, item) in items.iter().enumerate() {
            let Item::Values(variables, bindings) = item else {
                continue;
            };
            done[i] = true;
            for (column, variable) in variables.iter().enumerate() {
                let terms: Option<BTreeSet<String>> = bindings
                    .iter()
                    .map(|row| row[column].as_ref().map(ground_text))
                    .collect();
                if let Some(terms) = terms {
                    let held = Held {
                        guards: vec![Guard::OneOf(Arc::new(terms))],
                        strong: true,
                        outer: false,
                        depth: 0,
                        requires: BTreeSet::new(),
                    };
                    give(&mut guards, &mut added, variable_name(variable), held);
                }
            }
        }

        // A filter that ties a variable to one term guards it as a one-row
        // `VALUES` does; the filter is still read as an expression below.
        for item in &items {
            let Item::Filter(expr, _, _) = item else {
                continue;
            };
            let mut tied = Vec::new();
            ties(expr, &mut tied);
            for (variable, term) in tied {
                let held = Held {
                    guards: vec![Guard::OneOf(Arc::new(BTreeSet::from([term])))],
                    strong: true,
                    outer: false,
                    depth: 0,
                    requires: BTreeSet::new(),
                };
                give(&mut guards, &mut added, variable_name(&variable), held);
            }
        }

        while let Some(step) = self.next_step(&items, &done, &guards) {
            done[step.item] = true;
            match &items[step.item] {
                Item::Triple(triple, graph, pins) => {
                    self.triple(triple, graph, pins, &guards);
                }
                _ => self.templates.extend(step.templates),
            }
            for (name, held) in step.gives {
                give(&mut guards, &mut added, name, held);
            }
        }

        let bound = group_variables(&items, &guards);
        for (i, item) in items.iter().enumerate() {
            if done[i] {
                continue;
            }
            match item {
                Item::Triple(triple, graph, pins) => self.triple(triple, graph, pins, &guards),
                Item::Path {
                    subject,
                    path,
                    object,
                    graph,
                } => self.path(subject, path, object, graph, &bound),
                Item::Union(left, right, graph, pins) => {
                    for branch in [left, right] {
                        self.nested(branch, graph, pins, guards.clone());
                    }
                }
                Item::SubSelect(pattern, graph, pins) => {
                    self.sub_select(pattern, graph, pins, joined_guards(pattern, &guards));
                }
                Item::Lateral(pattern, graph, pins) => {
                    self.lateral(pattern, graph, pins, &guards);
                }
                Item::Absent(pattern, graph, pins) => {
                    self.nested(pattern, graph, pins, guards.clone());
                }
                Item::Expr(expr, graph, pins) | Item::Filter(expr, graph, pins) => {
                    self.expr(expr, graph, pins, &guards)
                }
                Item::Values(..) => {}
            }
        }
        added
    }

    /// A group inside the current one.
    fn nested(
        &mut self,
        pattern: &GraphPattern,
        graph: &GraphName,
        pins: &Pins,
        inherited: Guards,
    ) -> Guards {
        let mut items = Vec::new();
        self.flatten(pattern, graph, pins, &mut items);
        self.group(items, inherited)
    }

    /// A nested query form. It exports the guards of the variables it
    /// projects, and of a grouped query only those it groups by.
    fn sub_select(
        &mut self,
        mut pattern: &GraphPattern,
        graph: &GraphName,
        pins: &Pins,
        mut inherited: Guards,
    ) -> Guards {
        let mut pins = pins.clone();
        let mut kept: Option<HashSet<Variable>> = None;
        let mut items = Vec::new();
        let keep = |kept: &mut Option<HashSet<Variable>>, variables: &[Variable]| {
            let variables: HashSet<Variable> = variables.iter().cloned().collect();
            *kept = Some(match kept.take() {
                None => variables,
                Some(k) => k.intersection(&variables).cloned().collect(),
            });
        };
        loop {
            match pattern {
                GraphPattern::Project { inner, variables } => {
                    keep(&mut kept, variables);
                    pins = pins.only(&variables.iter().cloned().collect());
                    let names: HashSet<String> = variables.iter().map(variable_name).collect();
                    inherited.retain(|name, _| names.contains(name));
                    pattern = inner;
                }
                GraphPattern::Group {
                    inner,
                    variables,
                    aggregates,
                } => {
                    keep(&mut kept, variables);
                    let names: HashSet<String> = variables.iter().map(variable_name).collect();
                    inherited.retain(|name, _| names.contains(name));
                    pins = pins.only(&variables.iter().cloned().collect());
                    push_aggregates(aggregates, graph.clone(), &mut items);
                    pattern = inner;
                }
                GraphPattern::Distinct { inner }
                | GraphPattern::Reduced { inner }
                | GraphPattern::Slice { inner, .. } => pattern = inner,
                GraphPattern::OrderBy { inner, expression } => {
                    let ordered = pins.only(&certain(inner));
                    for e in expression {
                        let (OrderExpression::Asc(e) | OrderExpression::Desc(e)) = e;
                        items.push(Item::Expr(e, graph.clone(), ordered.clone()));
                    }
                    pattern = inner;
                }
                GraphPattern::Filter { expr, inner } => {
                    items.push(Item::Filter(
                        expr,
                        graph.clone(),
                        pins.only(&certain(inner)),
                    ));
                    pattern = inner;
                }
                GraphPattern::Extend {
                    inner, expression, ..
                } => {
                    items.push(Item::Expr(
                        expression,
                        graph.clone(),
                        pins.only(&certain(inner)),
                    ));
                    pattern = inner;
                }
                _ => break,
            }
        }
        self.flatten(pattern, graph, &pins, &mut items);
        let mut given = self.group(items, inherited);
        if let Some(kept) = kept {
            let names: HashSet<String> = kept.iter().map(variable_name).collect();
            given.retain(|name, _| names.contains(name));
        }
        given
    }

    fn lateral(
        &mut self,
        pattern: &GraphPattern,
        graph: &GraphName,
        pins: &Pins,
        guards: &Guards,
    ) -> Guards {
        match pattern {
            GraphPattern::Project { .. }
            | GraphPattern::Distinct { .. }
            | GraphPattern::Reduced { .. }
            | GraphPattern::Slice { .. }
            | GraphPattern::OrderBy { .. }
            | GraphPattern::Group { .. } => self.sub_select(pattern, graph, pins, guards.clone()),
            _ => self.nested(pattern, graph, pins, guards.clone()),
        }
    }

    /// The part of the group to take next: the best one that ties down a
    /// variable.
    fn next_step(&mut self, items: &[Item<'_>], done: &[bool], guards: &Guards) -> Option<Step> {
        let mut best: Option<Step> = None;
        for (i, item) in items.iter().enumerate() {
            if done[i] {
                continue;
            }
            let found = match item {
                Item::Triple(triple, graph, _) => self.link_step(i, triple, graph, guards),
                // The group's own constants go first, so that the sub-select
                // reads under them.
                Item::SubSelect(pattern, ..) if waits_for_group(pattern, items, done) => None,
                Item::Union(..) | Item::SubSelect(..) | Item::Lateral(..) => {
                    self.nested_step(i, item, guards)
                }
                _ => None,
            };
            if let Some(found) = found {
                if best.as_ref().is_none_or(|b| found.rank < b.rank) {
                    best = Some(found);
                }
            }
        }
        best
    }

    fn link_step(
        &self,
        item: usize,
        triple: &TriplePattern,
        graph: &GraphName,
        guards: &Guards,
    ) -> Option<Step> {
        let NamedNodePattern::NamedNode(predicate) = &triple.predicate else {
            return None;
        };
        if !(self.may_guard)(predicate, graph) {
            return None;
        }
        let strong = |name: &str| guards.get(name).is_some_and(|h| h.strong);
        let link = |outgoing: bool, other: Neighbour| Guard::Linked {
            predicate: predicate.clone(),
            outgoing,
            graph: graph.clone(),
            other,
        };
        let step = |rank: u8, target: String, held: Held| {
            Some(Step {
                item,
                rank,
                templates: Vec::new(),
                gives: vec![(target, held)],
            })
        };
        let held_by = |guard: Guard, strong: bool, depth: usize, outer: bool| Held {
            guards: vec![guard],
            strong,
            outer,
            depth,
            requires: BTreeSet::new(),
        };
        let subject = node_name(&triple.subject);
        let object = node_name(&triple.object);
        match (subject, object) {
            (None, Some(object)) => {
                let TermPattern::NamedNode(s) = &triple.subject else {
                    return None;
                };
                let guard = link(false, Neighbour::Is(s.clone().into()));
                step(0, object, held_by(guard, true, 1, false))
            }
            (Some(subject), None) => {
                let (other, rank, is_strong) = match &triple.object {
                    TermPattern::NamedNode(n) if predicate.as_ref() != rdf::TYPE => {
                        (Term::from(n.clone()), 1, true)
                    }
                    TermPattern::NamedNode(n) => (Term::from(n.clone()), 5, false),
                    TermPattern::Literal(l) => (Term::from(l.clone()), 4, false),
                    _ => return None,
                };
                let guard = link(true, Neighbour::Is(other));
                step(rank, subject, held_by(guard, is_strong, 1, false))
            }
            (Some(subject), Some(object)) => {
                let (from, to, outgoing) = if strong(&subject) && !strong(&object) {
                    (subject, object, false)
                } else if strong(&object) && !strong(&subject) {
                    (object, subject, true)
                } else {
                    return None;
                };
                let held = guards.get(&from)?;
                if held.depth >= GUARD_DEPTH {
                    return None;
                }
                let guard = link(outgoing, Neighbour::Where(held.guards.clone().into()));
                let rank = if held.outer { 0 } else { 3 };
                step(rank, to, held_by(guard, true, held.depth + 1, held.outer))
            }
            (None, None) => None,
        }
    }

    /// A nested part that ties variables of this group down.
    fn nested_step(&mut self, item: usize, part: &Item<'_>, guards: &Guards) -> Option<Step> {
        let before = std::mem::take(&mut self.templates);
        let given = match part {
            Item::Union(left, right, graph, pins) => {
                let left = self.nested(left, graph, pins, guards.clone());
                let right = self.nested(right, graph, pins, guards.clone());
                either(left, right)
            }
            Item::SubSelect(pattern, graph, pins) => {
                self.sub_select(pattern, graph, pins, joined_guards(pattern, guards))
            }
            Item::Lateral(pattern, graph, pins) => self.lateral(pattern, graph, pins, guards),
            _ => Guards::new(),
        };
        let templates = std::mem::replace(&mut self.templates, before);
        let (strong, weak): (Vec<_>, Vec<_>) = given.into_iter().partition(|(_, held)| held.strong);
        let mut gives: Vec<(String, Held)> = strong
            .into_iter()
            .filter(|(name, _)| !guards.get(name).is_some_and(|h| h.strong))
            .collect();
        let mut rank = 2;
        if gives.is_empty() {
            // A type alone (`?s a <Post> UNION ?s a <Note>`) ties a variable
            // down too, after everything that ties it harder.
            gives = weak
                .into_iter()
                .filter(|(name, _)| guards.get(name).is_none_or(|h| h.guards.is_empty()))
                .collect();
            rank = 5;
        }
        // The right side of a lateral join reads under the left side, so it
        // goes after every other part.
        if matches!(part, Item::Lateral(..)) {
            rank = 6;
        }
        (!gives.is_empty()).then_some(Step {
            item,
            rank,
            templates,
            gives,
        })
    }

    fn triple(&mut self, triple: &TriplePattern, graph: &GraphName, pins: &Pins, guards: &Guards) {
        let (s, p, o, positions) = triple_slots(triple, pins, guards);
        let quoted = match &triple.object {
            TermPattern::Triple(inner) => {
                let (s, p, o, guards) = triple_slots(inner, pins, guards);
                Some(Box::new(QuotedTemplate { s, p, o, guards }))
            }
            _ => None,
        };
        self.templates.push(ReadTemplate {
            s,
            p,
            o,
            g: Slot::Is(graph.clone()),
            subject_requires: node_name(&triple.subject)
                .and_then(|name| guards.get(&name))
                .map(|held| held.requires.clone())
                .unwrap_or_default(),
            quoted,
            guards: positions,
        });
    }

    /// A property path reads its predicates anywhere along the way.
    fn path(
        &mut self,
        subject: &TermPattern,
        path: &PropertyPathExpression,
        object: &TermPattern,
        graph: &GraphName,
        bound: &HashSet<String>,
    ) {
        let mut predicates = Vec::new();
        let mut negated = false;
        path_predicates(path, &mut predicates, &mut negated);
        // A path of length zero holds for every node of the graph. Unless
        // something else names the node, any quad can add one.
        let free = |t: &TermPattern| node_name(t).is_some_and(|n| !bound.contains(&n));
        if negated || (nullable(path) && free(subject) && free(object)) {
            self.open();
            return;
        }
        for predicate in predicates {
            self.templates.push(ReadTemplate {
                s: Slot::Any,
                p: Slot::Is(predicate.into()),
                o: Slot::Any,
                g: Slot::Is(graph.clone()),
                subject_requires: BTreeSet::new(),
                quoted: None,
                guards: Vec::new(),
            });
        }
    }

    /// The patterns of each `EXISTS` inside `expr`.
    fn expr(&mut self, expr: &Expression, graph: &GraphName, pins: &Pins, guards: &Guards) {
        match expr {
            Expression::Exists(p) => {
                self.nested(p, graph, pins, guards.clone());
            }
            Expression::Or(a, b)
            | Expression::And(a, b)
            | Expression::Equal(a, b)
            | Expression::SameTerm(a, b)
            | Expression::Greater(a, b)
            | Expression::GreaterOrEqual(a, b)
            | Expression::Less(a, b)
            | Expression::LessOrEqual(a, b)
            | Expression::Add(a, b)
            | Expression::Subtract(a, b)
            | Expression::Multiply(a, b)
            | Expression::Divide(a, b) => {
                self.expr(a, graph, pins, guards);
                self.expr(b, graph, pins, guards);
            }
            Expression::In(a, list) => {
                self.expr(a, graph, pins, guards);
                for e in list {
                    self.expr(e, graph, pins, guards);
                }
            }
            Expression::UnaryPlus(e) | Expression::UnaryMinus(e) | Expression::Not(e) => {
                self.expr(e, graph, pins, guards)
            }
            Expression::If(a, b, c) => {
                self.expr(a, graph, pins, guards);
                self.expr(b, graph, pins, guards);
                self.expr(c, graph, pins, guards);
            }
            Expression::Coalesce(list) | Expression::FunctionCall(_, list) => {
                for e in list {
                    self.expr(e, graph, pins, guards);
                }
            }
            Expression::Variable(_)
            | Expression::Bound(_)
            | Expression::NamedNode(_)
            | Expression::Literal(_) => {}
        }
    }
}

/// The variables a sub-select joins its rows to the group on: those it
/// projects, and of a grouped query only those it groups by. `None` when it
/// has `LIMIT` or `OFFSET`: then every row it has can push another one out.
fn joined_variables(mut pattern: &GraphPattern) -> Option<HashSet<String>> {
    let mut joined: Option<HashSet<String>> = None;
    let mut keep = |variables: &[Variable]| {
        let names: HashSet<String> = variables.iter().map(variable_name).collect();
        joined = Some(match joined.take() {
            None => names,
            Some(j) => j.intersection(&names).cloned().collect(),
        });
    };
    loop {
        match pattern {
            GraphPattern::Project { inner, variables }
            | GraphPattern::Group {
                inner, variables, ..
            } => {
                keep(variables);
                pattern = inner;
            }
            GraphPattern::Slice { .. } => return None,
            GraphPattern::Distinct { inner }
            | GraphPattern::Reduced { inner }
            | GraphPattern::OrderBy { inner, .. }
            | GraphPattern::Filter { inner, .. }
            | GraphPattern::Extend { inner, .. } => pattern = inner,
            _ => return joined,
        }
    }
}

/// The guards of the group that hold inside the sub-select `pattern`.
fn joined_guards(pattern: &GraphPattern, guards: &Guards) -> Guards {
    let Some(joined) = joined_variables(pattern) else {
        return Guards::new();
    };
    joined
        .into_iter()
        .filter_map(|name| {
            let held = guards.get(&name).filter(|h| !h.guards.is_empty())?;
            let held = Held {
                strong: true,
                outer: true,
                ..held.clone()
            };
            Some((name, held))
        })
        .collect()
}

/// Whether a triple of the group, not yet taken, ties a variable the
/// sub-select `pattern` joins on to a constant.
fn waits_for_group(pattern: &GraphPattern, items: &[Item<'_>], done: &[bool]) -> bool {
    let Some(joined) = joined_variables(pattern) else {
        return false;
    };
    items.iter().zip(done).any(|(item, done)| {
        let Item::Triple(triple, ..) = item else {
            return false;
        };
        !done
            && matches!(
                triple.object,
                TermPattern::NamedNode(_) | TermPattern::Literal(_)
            )
            && node_name(&triple.subject).is_some_and(|name| joined.contains(&name))
    })
}

/// A part of a group that ties variables down.
struct Step {
    item: usize,
    /// Smaller is taken first.
    rank: u8,
    /// The templates of a nested part. A triple makes its own.
    templates: Vec<ReadTemplate>,
    gives: Vec<(String, Held)>,
}

fn give(guards: &mut Guards, added: &mut Guards, name: String, held: Held) {
    for map in [guards, added] {
        let entry = map.entry(name.clone()).or_default();
        entry.guards.extend(held.guards.iter().cloned());
        entry.strong |= held.strong;
        entry.outer |= held.outer;
        entry.depth = entry.depth.max(held.depth);
    }
}

/// What holds of a variable after a `UNION`: what the one branch or the other
/// gives it. A variable that only one branch ties down stays free.
fn either(left: Guards, mut right: Guards) -> Guards {
    left.into_iter()
        .filter_map(|(name, a)| {
            let b = right.remove(&name)?;
            if a.guards.is_empty() || b.guards.is_empty() {
                return None;
            }
            let guard = Guard::Any(Arc::from([a.guards.into(), b.guards.into()]));
            Some((
                name,
                Held {
                    guards: vec![guard],
                    strong: a.strong && b.strong,
                    outer: a.outer && b.outer,
                    depth: a.depth.max(b.depth),
                    requires: BTreeSet::new(),
                },
            ))
        })
        .collect()
}

type Slots = (Slot<Term>, Slot<Term>, Slot<Term>, Vec<(Position, Guard)>);

fn triple_slots(triple: &TriplePattern, pins: &Pins, guards: &Guards) -> Slots {
    let mut positions = Vec::new();
    let mut guard = |position: Position, name: Option<String>| {
        for g in name
            .and_then(|n| guards.get(&n))
            .into_iter()
            .flat_map(|h| &h.guards)
        {
            positions.push((position, g.clone()));
        }
    };
    guard(Position::Subject, node_name(&triple.subject));
    guard(Position::Object, node_name(&triple.object));
    let p = match &triple.predicate {
        NamedNodePattern::NamedNode(n) => Slot::Is(Term::from(n.clone())),
        NamedNodePattern::Variable(v) => {
            guard(Position::Predicate, Some(variable_name(v)));
            var_slot(v, pins)
        }
    };
    (
        term_slot(&triple.subject, pins),
        p,
        term_slot(&triple.object, pins),
        positions,
    )
}

fn term_slot(pattern: &TermPattern, pins: &Pins) -> Slot<Term> {
    match pattern {
        TermPattern::NamedNode(n) => Slot::Is(n.clone().into()),
        TermPattern::Literal(l) => Slot::Is(l.clone().into()),
        // A blank node in a query is an anonymous variable.
        TermPattern::BlankNode(_) | TermPattern::Triple(_) => Slot::Any,
        TermPattern::Variable(v) => var_slot(v, pins),
    }
}

fn var_slot(v: &Variable, pins: &Pins) -> Slot<Term> {
    if pins.has(v) {
        Slot::Var(v.clone())
    } else {
        Slot::Any
    }
}

fn variable_name(v: &Variable) -> String {
    format!("?{}", v.as_str())
}

/// The name of a variable or blank node.
fn node_name(pattern: &TermPattern) -> Option<String> {
    match pattern {
        TermPattern::Variable(v) => Some(variable_name(v)),
        TermPattern::BlankNode(b) => Some(format!("_:{}", b.as_str())),
        _ => None,
    }
}

fn ground_text(term: &GroundTerm) -> String {
    Term::from(term.clone()).to_string()
}

/// The variables that `expr`, as a filter, ties to one term each:
/// `sameTerm(?v, c)`, `?v = <iri>`, and these joined by `&&`. `=` compares
/// literals by value, so it ties a variable only to an IRI.
fn ties(expr: &Expression, out: &mut Vec<(Variable, String)>) {
    let (a, b, literal) = match expr {
        Expression::And(a, b) => {
            ties(a, out);
            ties(b, out);
            return;
        }
        Expression::SameTerm(a, b) => (a, b, true),
        Expression::Equal(a, b) => (a, b, false),
        _ => return,
    };
    let term = |e: &Expression| match e {
        Expression::NamedNode(n) => Some(Term::from(n.clone()).to_string()),
        Expression::Literal(l) if literal => Some(Term::from(l.clone()).to_string()),
        _ => None,
    };
    match (a.as_ref(), b.as_ref()) {
        (Expression::Variable(v), other) | (other, Expression::Variable(v)) => {
            if let Some(t) = term(other) {
                out.push((v.clone(), t));
            }
        }
        _ => {}
    }
}

/// The names that the triples and `VALUES` of a group, or a guard, bind.
fn group_variables(items: &[Item<'_>], guards: &Guards) -> HashSet<String> {
    let mut names: HashSet<String> = guards.keys().cloned().collect();
    for item in items {
        match item {
            Item::Triple(t, _, _) => {
                names.extend(node_name(&t.subject));
                names.extend(node_name(&t.object));
            }
            Item::Values(variables, _) => names.extend(variables.iter().map(variable_name)),
            _ => {}
        }
    }
    names
}

fn push_aggregates<'q>(
    aggregates: &'q [(Variable, AggregateExpression)],
    graph: GraphName,
    items: &mut Vec<Item<'q>>,
) {
    // Aggregate arguments see the rows of the group, not the scope.
    for (_, aggregate) in aggregates {
        if let AggregateExpression::FunctionCall { expr, .. } = aggregate {
            items.push(Item::Expr(expr, graph.clone(), Pins::none()));
        }
    }
}

/// The named predicates of a path. `negated` is set when the path holds a
/// negated property set, which can read any predicate.
fn path_predicates(path: &PropertyPathExpression, out: &mut Vec<NamedNode>, negated: &mut bool) {
    match path {
        PropertyPathExpression::NamedNode(n) => out.push(n.clone()),
        PropertyPathExpression::Reverse(p)
        | PropertyPathExpression::ZeroOrMore(p)
        | PropertyPathExpression::OneOrMore(p)
        | PropertyPathExpression::ZeroOrOne(p) => path_predicates(p, out, negated),
        PropertyPathExpression::Sequence(a, b) | PropertyPathExpression::Alternative(a, b) => {
            path_predicates(a, out, negated);
            path_predicates(b, out, negated);
        }
        PropertyPathExpression::NegatedPropertySet(_) => *negated = true,
    }
}

/// Returns `true` when the path can hold between a node and itself in no step.
fn nullable(path: &PropertyPathExpression) -> bool {
    match path {
        PropertyPathExpression::ZeroOrMore(_) | PropertyPathExpression::ZeroOrOne(_) => true,
        PropertyPathExpression::Reverse(p) | PropertyPathExpression::OneOrMore(p) => nullable(p),
        PropertyPathExpression::Sequence(a, b) => nullable(a) && nullable(b),
        PropertyPathExpression::Alternative(a, b) => nullable(a) || nullable(b),
        PropertyPathExpression::NamedNode(_) | PropertyPathExpression::NegatedPropertySet(_) => {
            false
        }
    }
}

/// The constant predicates every solution requires of each subject node.
type Required = HashMap<String, BTreeSet<NamedNode>>;

fn triple_requirement(triple: &TriplePattern) -> Required {
    match (node_name(&triple.subject), &triple.predicate) {
        (Some(name), NamedNodePattern::NamedNode(p)) => {
            Required::from([(name, BTreeSet::from([p.clone()]))])
        }
        _ => Required::new(),
    }
}

/// What two alternatives both require.
fn both(left: Required, mut right: Required) -> Required {
    left.into_iter()
        .filter_map(|(name, a)| {
            let b = right.remove(&name)?;
            Some((name, a.intersection(&b).cloned().collect()))
        })
        .collect()
}

fn add(into: &mut Required, from: Required) {
    for (name, predicates) in from {
        into.entry(name).or_default().extend(predicates);
    }
}

fn required(pattern: &GraphPattern) -> Required {
    let mut out = Required::new();
    match pattern {
        GraphPattern::Bgp { patterns } => {
            for triple in patterns {
                add(&mut out, triple_requirement(triple));
            }
        }
        GraphPattern::Join { left, right } | GraphPattern::Lateral { left, right } => {
            out = required(left);
            add(&mut out, required(right));
        }
        GraphPattern::Union { left, right } => out = both(required(left), required(right)),
        GraphPattern::LeftJoin { left, .. } | GraphPattern::Minus { left, .. } => {
            out = required(left)
        }
        GraphPattern::Filter { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::Distinct { inner }
        | GraphPattern::Reduced { inner }
        | GraphPattern::Slice { inner, .. }
        | GraphPattern::OrderBy { inner, .. }
        | GraphPattern::Graph { inner, .. } => out = required(inner),
        GraphPattern::Project { inner, variables }
        | GraphPattern::Group {
            inner, variables, ..
        } => {
            let names: HashSet<String> = variables.iter().map(variable_name).collect();
            out = required(inner);
            out.retain(|name, _| names.contains(name));
        }
        GraphPattern::Path { .. } | GraphPattern::Values { .. } | GraphPattern::Service { .. } => {}
    }
    out
}

/// The variables that every solution of `pattern` binds.
fn certain(pattern: &GraphPattern) -> HashSet<Variable> {
    let mut out = HashSet::new();
    match pattern {
        GraphPattern::Bgp { patterns } => {
            for t in patterns {
                if let TermPattern::Variable(v) = &t.subject {
                    out.insert(v.clone());
                }
                if let NamedNodePattern::Variable(v) = &t.predicate {
                    out.insert(v.clone());
                }
                if let TermPattern::Variable(v) = &t.object {
                    out.insert(v.clone());
                }
            }
        }
        GraphPattern::Path {
            subject, object, ..
        } => {
            for t in [subject, object] {
                if let TermPattern::Variable(v) = t {
                    out.insert(v.clone());
                }
            }
        }
        GraphPattern::Join { left, right } | GraphPattern::Lateral { left, right } => {
            out = certain(left);
            out.extend(certain(right));
        }
        GraphPattern::Union { left, right } => {
            let right = certain(right);
            out = certain(left).intersection(&right).cloned().collect();
        }
        GraphPattern::LeftJoin { left, .. } | GraphPattern::Minus { left, .. } => {
            out = certain(left)
        }
        GraphPattern::Filter { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::Distinct { inner }
        | GraphPattern::Reduced { inner }
        | GraphPattern::Slice { inner, .. }
        | GraphPattern::OrderBy { inner, .. } => out = certain(inner),
        GraphPattern::Graph { name, inner } => {
            out = certain(inner);
            if let NamedNodePattern::Variable(v) = name {
                out.insert(v.clone());
            }
        }
        GraphPattern::Project { inner, variables }
        | GraphPattern::Group {
            inner, variables, ..
        } => {
            out = certain(inner)
                .into_iter()
                .filter(|v| variables.contains(v))
                .collect();
        }
        GraphPattern::Values {
            variables,
            bindings,
        } => {
            for (i, v) in variables.iter().enumerate() {
                if bindings.iter().all(|row| row[i].is_some()) {
                    out.insert(v.clone());
                }
            }
        }
        GraphPattern::Service { .. } => {}
    }
    out
}

#[cfg(test)]
mod tests;
