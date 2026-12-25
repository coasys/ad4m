//! Lowers what the executor knows to what the compiler reads: a [`ModelShape`] to a
//! [`ReadShape`], a [`ModelQueryInput`] to a [`ReadQuery`].

use super::abstract_classes::AbstractIndex;
use super::builtin_classes::builtin;
use super::compile::refuse;
use super::containment::ContainmentEdge;
use super::ir::*;
use super::read_shape::{Membership, ReadField, ReadShape, Shapes, TargetWhere};
use super::shape::existence_predicates;
use super::types::{
    IncludeValue, ModelQueryInput, ModelShape, OrderDirection, ProjectionInput, Scope,
    ScopeDirection, ShapeProperty, ShapeResolver, WhereCondition, WhereOps,
};
use crate::perspectives::sparql_store::target_to_storage_term;
use crate::perspectives::subject_classes_of::{
    membership_triples, required_triples, single_valued,
};
use crate::types::LinkStatus;
use anyhow::Error;
use serde::Deserialize;
use serde_json::{json, Value};
use std::collections::{BTreeMap, HashMap};
use std::sync::Arc;

/// The shapes of `roots` and of every class their relations name, as the compiler reads them.
/// `abstracts` says which classes are abstract. `registered` names classes to read besides: the
/// classes that a polymorphic relation can hold.
pub fn read_shapes(
    roots: &[Arc<ModelShape>],
    resolver: &dyn ShapeResolver,
    abstracts: Option<&AbstractIndex>,
    registered: &[String],
) -> Shapes {
    let mut found: Vec<Arc<ModelShape>> = Vec::new();
    let mut by_name: HashMap<String, Arc<ModelShape>> = HashMap::new();
    // The roots come last, so they are read as they are given: a view is not what the resolver
    // answers for its class.
    let mut pending: Vec<Arc<ModelShape>> = registered
        .iter()
        .filter_map(|name| resolver.get_shape(name).ok())
        .collect();
    pending.extend(roots.iter().cloned());
    while let Some(shape) = pending.pop() {
        if found.iter().any(|s| s.target_class == shape.target_class) {
            continue;
        }
        for relation in &shape.include_relations {
            let name = relation.target();
            if name.is_empty() || by_name.contains_key(name) {
                continue;
            }
            if let Ok(target) = resolver.get_shape(name) {
                by_name.insert(name.to_string(), target.clone());
                pending.push(target);
            }
        }
        found.push(shape);
    }
    Shapes::new(found.iter().map(|s| {
        let mut read = read_shape(
            s,
            &by_name,
            abstracts,
            resolver.has_type_rule(&s.target_class),
        );
        read.model = Some(s.clone());
        Arc::new(read)
    }))
}

/// The `where` of a relation over its members, as the compiler reads it: a condition names a
/// property of the member, which the relation maps to a predicate. A condition with no predicate
/// is not applied.
fn target_where(p: &ShapeProperty) -> Option<Arc<TargetWhere>> {
    let (clause, predicates) = p.where_filter.as_ref().zip(p.where_predicates.as_ref())?;
    let mut fields: Vec<ReadField> = predicates
        .iter()
        .filter(|(_, predicate)| super::utils::emittable_iri(predicate))
        .map(|(name, predicate)| ReadField {
            name: name.clone(),
            predicate: predicate.clone(),
            resolve_language: true,
            ..ReadField::default()
        })
        .collect();
    fields.sort_by(|a, b| a.name.cmp(&b.name));
    let applicable: BTreeMap<String, WhereCondition> = clause
        .iter()
        .filter(|(name, _)| fields.iter().any(|f| &f.name == *name))
        .map(|(name, condition)| (name.clone(), condition.clone()))
        .collect();
    if applicable.is_empty() {
        return None;
    }
    Some(Arc::new(TargetWhere {
        shape: ReadShape {
            name: String::new(),
            class_iri: String::new(),
            is_abstract: false,
            required: 0,
            member: Membership::Any(Vec::new()),
            flag: None,
            probe: None,
            fields,
            model: None,
        },
        filter: filter_of(&applicable).ok(),
    }))
}

/// One class as the compiler reads it. `named` resolves the names that relations give to classes.
/// `indexed` says that the type index holds the class's instances: when it does not (the index
/// is out of date, or the class has no rule), membership is tested on the class's required links.
pub fn read_shape(
    shape: &ModelShape,
    named: &HashMap<String, Arc<ModelShape>>,
    abstracts: Option<&AbstractIndex>,
    indexed: bool,
) -> ReadShape {
    let singles = single_valued(shape);
    // A built-in's own rows are the nodes no stored class describes: the type index never holds
    // them, so an instance is a node with a link of the built-in's relation.
    let own_rows = builtin(&shape.target_class).and_then(|b| b.member.as_ref());
    let triples = match own_rows {
        Some(_) => Vec::new(),
        None => membership_triples(shape),
    };
    let many = |p: &ShapeProperty| p.is_collection && !p.is_scalar_relation;
    let mut fields: Vec<ReadField> = Vec::new();
    for p in &shape.properties {
        let relation = shape.include_relations.iter().find(|r| r.name == p.name);
        let reverse = p.direction.as_deref() == Some("reverse")
            || relation.is_some_and(|r| r.direction == "reverse");
        let target = relation
            .map(|r| r.target())
            .filter(|t| !t.is_empty())
            .and_then(|t| named.get(t))
            .map(|t| t.target_class.clone());
        let is_relation = relation.is_some() || p.is_collection;
        // A class that no link identifies has no members in the index, hence no current values.
        let current = !triples.is_empty()
            && !is_relation
            && !many(p)
            && !p.is_flag
            && !p.local
            && !reverse
            && p.getter.is_none()
            && singles
                .iter()
                .any(|s| s.predicate == p.predicate && s.local == p.local);
        fields.push(ReadField {
            name: p.name.clone(),
            predicate: p.predicate.clone(),
            relation: is_relation,
            collection: many(p),
            reverse,
            current,
            ordering: if many(p) { p.ordering.clone() } else { None },
            polymorphic: relation.is_some_and(|r| r.polymorphic),
            untyped: relation.is_some_and(|r| r.target().is_empty()),
            target,
            resolve_language: p.resolve_language.is_some(),
            scalar: p.datatype.is_some(),
            getter: p.getter.clone(),
            local: p.local && !reverse,
            target_where: target_where(p),
        });
    }
    let member = if let Some(p) = own_rows.and_then(|m| m.properties.first()) {
        Membership::Link(p.predicate.clone())
    } else if !triples.is_empty() && indexed {
        Membership::Type
    } else if !triples.is_empty() {
        log::debug!(
            "No usable membership rule for {}; testing links directly",
            shape.target_class
        );
        // A triple that cannot be written as an IRI makes the whole class unmatchable, rather
        // than easier to match with the property left out.
        match required_triples(shape) {
            Some(t)
                if t.iter().all(|(p, v)| {
                    super::utils::emittable_iri(p) && v.as_deref().is_none_or(structural_value_ok)
                }) =>
            {
                Membership::Structural(t)
            }
            _ => Membership::Never,
        }
    } else {
        // A class the type index has no rule for: what the write path reads to say that an
        // instance of it is there.
        Membership::Any(existence_predicates(shape))
    };
    let flag = shape
        .properties
        .iter()
        .find(|p| p.is_flag && p.initial_value.is_some())
        .map(|p| {
            let constant = p
                .initial_value
                .clone()
                .filter(|v| v.contains(':') && !v.starts_with("literal:"));
            (p.predicate.clone(), constant)
        });
    let probe = if flag.is_none() {
        shape
            .properties
            .iter()
            .find(|p| p.is_required && !p.is_flag && p.getter.is_none())
            .map(|p| p.predicate.clone())
    } else {
        None
    };
    ReadShape {
        name: shape
            .properties
            .first()
            .map(|_| shape.shape_uri.clone())
            .unwrap_or_default(),
        class_iri: shape.target_class.clone(),
        is_abstract: abstracts.is_some_and(|a| a.is_abstract(&shape.target_class)),
        required: triples.len(),
        member,
        flag,
        probe,
        fields,
        model: None,
    }
}

/// Whether the value of a required triple can be written into a query: a value that is an IRI
/// must be one a query can carry.
fn structural_value_ok(value: &str) -> bool {
    match target_to_storage_term(value) {
        oxigraph::model::Term::NamedNode(n) => super::utils::emittable_iri(n.as_str()),
        _ => true,
    }
}

/// What the lowering of a query reads besides the query.
pub struct Lowering<'a> {
    /// The classes that the query reads.
    pub classes: &'a [Arc<ReadShape>],
    pub shapes: &'a Shapes,
    /// The edges that a containment scope follows.
    pub containment: &'a [ContainmentEdge],
}

impl<'a> Lowering<'a> {
    pub fn query(&self, input: &ModelQueryInput) -> Result<ReadQuery, Error> {
        let (include, aggregate) = self.includes(
            self.classes,
            input.include.as_ref(),
            input.projections.as_ref(),
        )?;
        Ok(ReadQuery {
            filter: input.where_clause.as_ref().map(filter_of).transpose()?,
            sort: sort_of(input.order.as_deref()),
            limit: input.limit,
            offset: input.offset,
            select: input.properties.clone(),
            include,
            aggregate,
            walk: input.parent.as_ref().map(|p| self.walk(p)).transpose()?,
            ids: None,
            link_status: input.link_status.as_ref().map(|s| match s {
                LinkStatus::Shared => LinkStatusOnly::Shared,
                LinkStatus::Local => LinkStatusOnly::Local,
            }),
            union: false,
            prefer_classes: self.class_iris(input.prefer_classes.as_deref()),
            count: input.count.unwrap_or(false),
        })
    }

    /// The IRI of each class that a query names by its class name or by its IRI.
    fn class_iris(&self, names: Option<&[String]>) -> Vec<String> {
        names
            .unwrap_or(&[])
            .iter()
            .map(|n| {
                self.shapes
                    .named(n)
                    .map_or_else(|| n.clone(), |s| s.class_iri.clone())
            })
            .collect()
    }

    fn relation_of<'s>(classes: &'s [Arc<ReadShape>], name: &str) -> Option<&'s ReadField> {
        classes
            .iter()
            .find_map(|c| c.field(name).filter(|f| f.relation))
    }

    fn includes(
        &self,
        holders: &[Arc<ReadShape>],
        include: Option<&BTreeMap<String, IncludeValue>>,
        projections: Option<&BTreeMap<String, ProjectionInput>>,
    ) -> Result<(IncludeMap, Vec<Aggregation>), Error> {
        let mut map = IncludeMap::new();
        let mut aggregate = Vec::new();
        for (key, p) in projections.into_iter().flatten() {
            let (linked, filter) = projection_where(key, p.where_clause.as_ref())?;
            // A walk of several links has no one link to test, and an answer without the test
            // would be an answer to another question.
            if p.transitive && linked.is_some() {
                log::warn!(
                    "IncludeProjection '{key}': a transitive projection cannot filter on the \
                     author or the timestamp of a link. Skipping."
                );
                continue;
            }
            let target = p.target_class_name.as_deref().filter(|n| !n.is_empty());
            if p.count {
                aggregate.push(Aggregation {
                    r#as: key.clone(),
                    over: p.from.clone(),
                    filter,
                    transitive: p.transitive,
                    target: target.map(|n| self.class_iris(Some(&[n.to_string()])).remove(0)),
                    linked,
                });
                continue;
            }
            // A list projection gives records only when it names a class of the perspective.
            let target = target
                .and_then(|n| self.shapes.named(n))
                .map(|s| s.class_iri.clone());
            map.insert(
                key.clone(),
                IncludeSpec {
                    over: Some(p.from.clone()),
                    filter,
                    sort: sort_of(p.order.as_deref()),
                    page: p.limit.map(|l| Page {
                        limit: Some(l),
                        offset: None,
                    }),
                    first: p.limit == Some(1),
                    transitive: p.transitive,
                    ids: target.is_none(),
                    target,
                    linked,
                    ..IncludeSpec::default()
                },
            );
        }
        for (key, value) in include.into_iter().flatten() {
            match value {
                IncludeValue::Bool(false) => {}
                IncludeValue::Bool(true) => {
                    Self::check_include(key, &self.declared(holders, key), None, false)?;
                    map.insert(key.clone(), IncludeSpec::default());
                }
                IncludeValue::SubQuery(sub) => {
                    Self::check_include(
                        key,
                        &self.declared(holders, key),
                        sub.polymorphic,
                        sub.limit.is_some() || sub.offset.is_some(),
                    )?;
                    let target: Vec<Arc<ReadShape>> = Self::relation_of(holders, key)
                        .and_then(|f| f.target.as_deref())
                        .and_then(|t| self.shapes.get(t))
                        .cloned()
                        .into_iter()
                        .collect();
                    let (nested, counts) =
                        self.includes(&target, sub.include.as_ref(), sub.projections.as_ref())?;
                    map.insert(
                        key.clone(),
                        IncludeSpec {
                            filter: sub.where_clause.as_ref().map(filter_of).transpose()?,
                            sort: sort_of(sub.order.as_deref()),
                            page: (sub.limit.is_some() || sub.offset.is_some()).then_some(Page {
                                limit: sub.limit,
                                offset: sub.offset,
                            }),
                            select: sub.properties.clone(),
                            include: nested,
                            aggregate: counts,
                            polymorphic: sub.polymorphic,
                            prefer_classes: self.class_iris(sub.prefer_classes.as_deref()),
                            ..IncludeSpec::default()
                        },
                    );
                }
            }
        }
        Ok((map, aggregate))
    }

    /// The declarations of the relation `name` that an include on it can meet: that of the first
    /// of `holders` with it. Below a relation that names no class there is no holder, and any
    /// class of the perspective can be one.
    fn declared<'s>(&'s self, holders: &'s [Arc<ReadShape>], name: &str) -> Vec<&'s ReadField> {
        if holders.is_empty() {
            self.shapes
                .all()
                .filter_map(|c| c.field(name).filter(|f| f.relation))
                .collect()
        } else {
            Self::relation_of(holders, name).into_iter().collect()
        }
    }

    /// Refuse the includes that cannot be answered, whatever the data: a limit on members of
    /// several classes (it would apply to each class on its own), and members of a relation that
    /// names no class, read as no class in particular. Each holds when it does so for every
    /// declaration of the relation.
    fn check_include(
        key: &str,
        declared: &[&ReadField],
        polymorphic: Option<bool>,
        paged: bool,
    ) -> Result<(), Error> {
        let each = |test: &dyn Fn(&ReadField) -> bool| {
            !declared.is_empty() && declared.iter().all(|r| test(r))
        };
        let reads_each_class = |r: &ReadField| polymorphic.unwrap_or(r.polymorphic);
        if paged && (polymorphic == Some(true) || each(&reads_each_class)) {
            return refuse(format!(
                "include on relation '{key}': `limit`/`offset` are not supported on a polymorphic \
                 include, because a limit would apply to each class of the members on its own. \
                 Drop them and the relation's own link order decides what survives, or read one \
                 class at a time."
            ));
        }
        if each(&|r| r.untyped && !reads_each_class(r)) {
            return refuse(format!(
                "include on relation '{key}': the relation declares no target class, so its \
                 targets cannot be hydrated. Either give it a target, or read it with \
                 `polymorphic: true` to hydrate each target as the class it actually is."
            ));
        }
        Ok(())
    }

    fn containment_edges(&self) -> Vec<Edge> {
        self.containment
            .iter()
            .map(|e| Edge {
                predicate: e.predicate.clone(),
                holder: e.holder.as_ref().map(|h| h.class.clone()),
            })
            .collect()
    }

    fn walk(&self, scope: &Scope) -> Result<Walk, Error> {
        let one = |ids: Vec<String>, edges: Vec<Edge>| Walk {
            ids,
            edges,
            inbound: false,
            transitive: false,
            max_depth: None,
            limit_per_anchor: None,
            levels: None,
        };
        let by = |predicate: &str| {
            vec![Edge {
                predicate: predicate.to_string(),
                holder: None,
            }]
        };
        Ok(match scope {
            Scope::Raw { id, predicate } => one(vec![id.clone()], by(predicate)),
            Scope::Model {
                id, field: Some(f), ..
            } => one(vec![id.clone()], by(f)),
            Scope::Model {
                id,
                model,
                field: None,
            } => {
                // The predicate that the model names: one that ends with `/<model>` or `#<model>`.
                let mut edges: Vec<Edge> = Vec::new();
                for shape in self.shapes.all() {
                    for f in shape.fields.iter().filter(|f| f.relation && !f.reverse) {
                        let named = f.predicate.ends_with(&format!("/{model}"))
                            || f.predicate.ends_with(&format!("#{model}"));
                        if named && !edges.iter().any(|e| e.predicate == f.predicate) {
                            edges.push(Edge {
                                predicate: f.predicate.clone(),
                                holder: None,
                            });
                        }
                    }
                }
                // No relation is named so: no anchor holds anything under it.
                let anchors = if edges.is_empty() {
                    Vec::new()
                } else {
                    vec![id.clone()]
                };
                one(anchors, edges)
            }
            Scope::Contained(c) => one(vec![c.id.clone()], self.containment_edges()),
            Scope::Traverse {
                ids,
                predicate,
                transitive,
                direction,
                limit_per_anchor,
                levels,
                max_depth,
            } => Walk {
                ids: ids.clone(),
                edges: match predicate {
                    Some(p) => by(p),
                    None => self.containment_edges(),
                },
                inbound: *direction == ScopeDirection::In,
                transitive: *transitive,
                max_depth: *max_depth,
                limit_per_anchor: *limit_per_anchor,
                levels: levels.clone(),
            },
        })
    }
}

/// `timestamp` is the name that a query can also use for the time of creation.
fn field_name(name: &str) -> String {
    if name == "timestamp" {
        "createdAt".to_string()
    } else {
        name.to_string()
    }
}

/// The `where` of the projection `key`. `author` and `timestamp` there test the link that the
/// projection follows, `base` is another name of `id`, and the rest tests the member.
fn projection_where(
    key: &str,
    clause: Option<&BTreeMap<String, WhereCondition>>,
) -> Result<(Option<LinkTest>, Option<Filter>), Error> {
    let Some(clause) = clause else {
        return Ok((None, None));
    };
    // A condition on the author of a member's own link has no reading here.
    if clause
        .values()
        .any(|c| matches!(c, WhereCondition::Ops(o) if o.author.is_some()))
    {
        return refuse(format!(
            "IncludeProjection '{key}': a nested `author` is not supported in a projection's \
             `where`; use its top-level `author` for the projected link's author"
        ));
    }
    let mut member = clause.clone();
    let author = member.remove("author");
    let at = member.remove("timestamp");
    if let Some(base) = member.remove("base") {
        member.insert("id".to_string(), base);
    }
    let linked = (author.is_some() || at.is_some())
        .then(|| {
            Ok::<_, Error>(LinkTest {
                author: author.as_ref().map(author_test).transpose()?,
                at: at
                    .map(|c| condition("timestamp", &c).map(Box::new))
                    .transpose()?,
            })
        })
        .transpose()?;
    let filter = (!member.is_empty())
        .then(|| filter_of(&member))
        .transpose()?;
    Ok((linked, filter))
}

fn sort_of(order: Option<&[(String, OrderDirection)]>) -> Vec<SortKey> {
    order
        .unwrap_or(&[])
        .iter()
        .map(|(key, direction)| {
            let by = field_name(key);
            let timed = matches!(by.as_str(), "createdAt" | "updatedAt");
            SortKey {
                dir: match direction {
                    OrderDirection::ASC => Dir::Asc,
                    OrderDirection::DESC => Dir::Desc,
                },
                // An instance with no value comes last, in each direction.
                nulls: (!timed).then_some(Nulls::Last),
                by,
            }
        })
        .collect()
}

fn list(value: &Value) -> Vec<String> {
    match value {
        Value::Array(items) => items
            .iter()
            .filter_map(|v| v.as_str().map(str::to_string))
            .collect(),
        Value::String(s) => vec![s.clone()],
        _ => Vec::new(),
    }
}

fn author_test(author: &WhereCondition) -> Result<AuthorTest, Error> {
    const MALFORMED: &str =
        "`author` must be a DID, an array of DIDs, `{ not: did | [dids] }` or `{ contains: text }`";
    Ok(match author {
        WhereCondition::String(s) => AuthorTest {
            any_of: Some(vec![s.clone()]),
            ..AuthorTest::default()
        },
        WhereCondition::StringArray(l) => AuthorTest {
            any_of: Some(l.clone()),
            ..AuthorTest::default()
        },
        WhereCondition::Ops(o) => {
            let other = o.between.is_some()
                || o.lt.is_some()
                || o.lte.is_some()
                || o.gt.is_some()
                || o.gte.is_some()
                || o.some.is_some()
                || o.none.is_some()
                || o.eq.is_some()
                || o.author.is_some();
            if other || (o.not.is_none() && o.contains.is_none()) {
                return refuse(MALFORMED);
            }
            let not_in = match &o.not {
                None => None,
                Some(Value::String(did)) => Some(vec![did.clone()]),
                Some(Value::Array(items))
                    if !items.is_empty() && items.iter().all(Value::is_string) =>
                {
                    Some(list(&Value::Array(items.clone())))
                }
                Some(_) => return refuse(MALFORMED),
            };
            let contains = match &o.contains {
                None => None,
                Some(Value::String(needle)) => Some(needle.clone()),
                Some(_) => return refuse(MALFORMED),
            };
            AuthorTest {
                not_in,
                contains,
                ..AuthorTest::default()
            }
        }
        _ => return refuse(MALFORMED),
    })
}

fn both_authors(a: &AuthorTest, b: &AuthorTest) -> Result<AuthorTest, Error> {
    if let (Some(x), Some(y)) = (&a.contains, &b.contains) {
        if x != y {
            return refuse("two `contains` conditions on the author of one link");
        }
    }
    let any_of = match (&a.any_of, &b.any_of) {
        (Some(x), Some(y)) => Some(x.iter().filter(|d| y.contains(d)).cloned().collect()),
        (x, y) => x.clone().or_else(|| y.clone()),
    };
    let mut barred: Vec<String> = a.not_in.clone().unwrap_or_default();
    barred.extend(b.not_in.clone().unwrap_or_default());
    Ok(AuthorTest {
        any_of,
        not_in: (!barred.is_empty()).then_some(barred),
        contains: a.contains.clone().or_else(|| b.contains.clone()),
        beside: a.beside && b.beside,
    })
}

/// `filter`, with `author` as one more condition on the author of the link that each test reads.
/// `none` stays as it is: "this agent linked none" holds for more instances than "there is none".
fn written_by(filter: Filter, author: &AuthorTest) -> Result<Filter, Error> {
    Ok(match filter {
        Filter::And { and } => Filter::And {
            and: and
                .into_iter()
                .map(|f| written_by(f, author))
                .collect::<Result<_, _>>()?,
        },
        Filter::Leaf {
            field,
            op,
            value,
            case_sensitive,
            author: held,
        } => Filter::Leaf {
            field,
            op,
            value,
            case_sensitive,
            author: Some(match &held {
                Some(h) => both_authors(h, author)?,
                None => author.clone(),
            }),
        },
        Filter::Rel {
            rel,
            op,
            where_filter,
            author: held,
        } if op != Quantifier::None => Filter::Rel {
            rel,
            op,
            where_filter,
            author: Some(match &held {
                Some(h) => both_authors(h, author)?,
                None => author.clone(),
            }),
        },
        other => other,
    })
}

fn scalar(c: &WhereCondition) -> Option<Value> {
    match c {
        WhereCondition::Bool(b) => Some(json!(b)),
        WhereCondition::Number(n) => Some(number(*n)),
        WhereCondition::String(s) => Some(json!(s)),
        WhereCondition::StringArray(l) => Some(json!(l)),
        WhereCondition::NumberArray(l) => {
            Some(Value::Array(l.iter().map(|n| number(*n)).collect()))
        }
        _ => None,
    }
}

fn number(n: f64) -> Value {
    if n.fract() == 0.0 && n.abs() < 9.0e15 {
        json!(n as i64)
    } else {
        json!(n)
    }
}

fn leaf(field: &str, op: Op, value: Value, author: Option<AuthorTest>) -> Filter {
    Filter::Leaf {
        field: field.to_string(),
        op,
        value,
        case_sensitive: None,
        author,
    }
}

/// What is wrong with an object or a list of clauses under the field `field`.
fn not_operators(field: &str, cond: &WhereCondition) -> String {
    let why = match cond {
        WhereCondition::SubClause(map) => serde_json::to_value(map)
            .and_then(WhereOps::deserialize)
            .err()
            .map(|e| format!(": {e}")),
        _ => None,
    };
    format!(
        "a nested clause as the condition on {field}{}",
        why.unwrap_or_default()
    )
}

/// The test of one field.
fn condition(field: &str, cond: &WhereCondition) -> Result<Filter, Error> {
    let ops: &WhereOps = match cond {
        WhereCondition::Ops(o) => o,
        WhereCondition::StringArray(_) | WhereCondition::NumberArray(_) => {
            return Ok(leaf(
                field,
                Op::In,
                scalar(cond).unwrap_or(Value::Null),
                None,
            ))
        }
        WhereCondition::SubClauses(_) | WhereCondition::SubClause(_) => {
            return refuse(not_operators(field, cond))
        }
        scalar_condition => {
            return Ok(leaf(
                field,
                Op::Eq,
                scalar(scalar_condition).unwrap_or(Value::Null),
                None,
            ))
        }
    };
    if let Some(eq) = ops.eq.as_deref() {
        let combined = ops.not.is_some()
            || ops.between.is_some()
            || ops.lt.is_some()
            || ops.lte.is_some()
            || ops.gt.is_some()
            || ops.gte.is_some()
            || ops.contains.is_some()
            || ops.some.is_some()
            || ops.none.is_some();
        if combined {
            return refuse("`eq` cannot be combined with another value operator; use one of them");
        }
        if scalar(eq).is_none() {
            return refuse("`eq` takes a value or an array of values");
        }
    }
    let author = ops.author.as_deref().map(author_test).transpose()?;
    let some_or_none = ops.some.is_some() || ops.none.is_some();
    if some_or_none {
        let mut tests: Vec<Filter> = Vec::new();
        for (op, map) in [(Quantifier::Some, &ops.some), (Quantifier::None, &ops.none)] {
            if let Some(map) = map {
                tests.push(Filter::Rel {
                    rel: field.to_string(),
                    op,
                    where_filter: if map.is_empty() {
                        None
                    } else {
                        Some(Box::new(filter_of(map)?))
                    },
                    author: author.clone(),
                });
            }
        }
        return Ok(if tests.len() == 1 {
            tests.remove(0)
        } else {
            Filter::And { and: tests }
        });
    }
    let mut tests: Vec<Filter> = Vec::new();
    if let Some(eq) = ops.eq.as_deref() {
        let value = scalar(eq).unwrap_or(Value::Null);
        let op = if value.is_array() { Op::In } else { Op::Eq };
        tests.push(leaf(field, op, value, author.clone()));
    }
    if let Some(not) = &ops.not {
        let op = if not.is_array() { Op::Nin } else { Op::Ne };
        tests.push(leaf(field, op, not.clone(), author.clone()));
    }
    if let Some((low, high)) = ops.between {
        tests.push(leaf(field, Op::Gte, number(low), author.clone()));
        tests.push(leaf(field, Op::Lte, number(high), author.clone()));
    }
    for (op, bound) in [
        (Op::Lt, ops.lt),
        (Op::Lte, ops.lte),
        (Op::Gt, ops.gt),
        (Op::Gte, ops.gte),
    ] {
        if let Some(b) = bound {
            tests.push(leaf(field, op, number(b), author.clone()));
        }
    }
    if let Some(c) = &ops.contains {
        tests.push(Filter::Leaf {
            field: field.to_string(),
            op: Op::Contains,
            value: c.clone(),
            case_sensitive: None,
            author: author.clone(),
        });
    }
    if tests.is_empty() {
        return Ok(if author.is_none() {
            Filter::And { and: Vec::new() }
        } else {
            leaf(field, Op::Exists, json!(true), author)
        });
    }
    Ok(if tests.len() == 1 {
        tests.remove(0)
    } else {
        Filter::And { and: tests }
    })
}

/// The keys of a `where` object that are not a field of the class.
const NOT_A_FIELD: [&str; 7] = ["id", "author", "createdAt", "updatedAt", "OR", "AND", "NOT"];

/// Whether the operator object holds `author` and nothing else.
fn is_author_alone(o: &WhereOps) -> bool {
    o.author.is_some()
        && o.eq.is_none()
        && o.not.is_none()
        && o.between.is_none()
        && o.lt.is_none()
        && o.lte.is_none()
        && o.gt.is_none()
        && o.gte.is_none()
        && o.contains.is_none()
        && o.some.is_none()
        && o.none.is_none()
}

/// The filter of a `where` object.
///
/// # `author`: per instance, or per link
///
/// An instance has one `author`, the author of its earliest link. A role query
/// `{ agent: <candidate>, author: <admin> }` that asked only that field would accept a record
/// that the admin created and to which anyone added `agent`. So `author` is scoped by nesting
/// it under the property it applies to, and the forms are:
///
/// | Form | Example | Meaning |
/// |---|---|---|
/// | bare | `{ author: A }` | the instance's author is A |
/// | nested | `{ agent: { eq: X, author: A } }` | A wrote an `agent -> X` link |
/// | side-by-side | `{ agent: X, author: A }` | both |
///
/// - **Nested**: the author and the value condition hold on the same link. With no value
///   operator, `{ agent: { author: A } }` means A wrote some `agent` link. Beside `some`, A
///   wrote a link to a record that satisfies the nested clause; beside `none`, A wrote no such
///   link.
/// - **Side-by-side**: the instance's author is A, and each link-backed sibling is satisfied by
///   a link that A wrote. `author: { not: A }` negates both halves. A `none` sibling is not
///   scoped: "A wrote no such link" is wider than "no such link", and this form only narrows.
///   Beside a getter or a time field, which have no link, the `author` is bare.
///
/// Scope never crosses an object boundary: an `author` inside `AND`, `OR`, `NOT` or a
/// quantifier's clause applies to the siblings in its own object, and one outside does not
/// reach into it. `NOT: { agent: { eq: X, author: A } }` is "A wrote no `agent -> X` link";
/// `agent: { eq: X, author: { not: A } }` is "someone other than A wrote one".
pub fn filter_of(clause: &BTreeMap<String, WhereCondition>) -> Result<Filter, Error> {
    let author = clause.get("author");
    let mut tests: Vec<Filter> = Vec::new();
    for (key, value) in clause {
        match (key.as_str(), value) {
            ("OR", WhereCondition::SubClauses(l)) => tests.push(Filter::Or {
                or: l.iter().map(filter_of).collect::<Result<_, _>>()?,
            }),
            ("AND", WhereCondition::SubClauses(l)) => tests.push(Filter::And {
                and: l.iter().map(filter_of).collect::<Result<_, _>>()?,
            }),
            ("NOT", WhereCondition::SubClause(c)) => tests.push(Filter::Not {
                not: Box::new(filter_of(c)?),
            }),
            ("NOT", WhereCondition::SubClauses(l)) => tests.push(Filter::Not {
                not: Box::new(Filter::And {
                    and: l.iter().map(filter_of).collect::<Result<_, _>>()?,
                }),
            }),
            // `{ author: A }` reads as an operator object, which `author` is a key of.
            ("NOT", WhereCondition::Ops(o)) if is_author_alone(o) => tests.push(Filter::Not {
                not: Box::new(filter_of(&BTreeMap::from_iter(
                    o.author
                        .as_deref()
                        .map(|a| ("author".to_string(), a.clone())),
                ))?),
            }),
            ("OR" | "AND" | "NOT", _) => return refuse(format!("{key} needs a list of clauses")),
            _ => {
                let name = field_name(key);
                let test = condition(&name, value)?;
                tests.push(match author {
                    Some(a) if !NOT_A_FIELD.contains(&name.as_str()) => {
                        let beside = AuthorTest {
                            beside: true,
                            ..author_test(a)?
                        };
                        written_by(test, &beside)?
                    }
                    _ => test,
                });
            }
        }
    }
    Ok(if tests.len() == 1 {
        tests.remove(0)
    } else {
        Filter::And { and: tests }
    })
}
