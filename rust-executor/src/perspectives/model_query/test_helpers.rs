use super::super::shacl_parser::class_name_of;
use super::shape::parse_shape_from_json;
use super::types::{InstanceLinks, ModelShape, ShapeProperty, ShapeResolver};
use crate::agent::signatures::TestSigner;
use crate::types::{Link, LinkExpression, LinkStatus};
use anyhow::{anyhow, Error};
use chrono::{DateTime, SecondsFormat, Utc};
use std::collections::HashMap;
use std::str::FromStr;
use std::sync::{Arc, RwLock};

/// Helper: build a minimal ShapeProperty for a scalar (non-collection) field.
pub fn prop(name: &str, predicate: &str) -> ShapeProperty {
    ShapeProperty {
        name: name.to_string(),
        predicate: predicate.to_string(),
        is_collection: false,
        is_flag: false,
        is_required: false,
        initial_value: None,
        resolve_language: None,
        datatype: None,
        direction: None,
        is_scalar_relation: false,
        getter: None,
        where_filter: None,
        where_predicates: None,
        transform: None,
        interpretation_hint: None,
        identity: false,
        in_values: None,
        local: false,
        ordering: None,
    }
}

/// Helper: build a ShapeProperty for a URI-valued collection relation
/// (no `sh:datatype`, so targets pass through byte-for-byte on hydration).
pub fn relation(name: &str, predicate: &str) -> ShapeProperty {
    ShapeProperty {
        name: name.to_string(),
        predicate: predicate.to_string(),
        is_collection: true,
        is_flag: false,
        is_required: false,
        initial_value: None,
        resolve_language: None,
        datatype: None,
        direction: Some("forward".to_string()),
        is_scalar_relation: false,
        getter: None,
        where_filter: None,
        where_predicates: None,
        transform: None,
        interpretation_hint: None,
        identity: false,
        in_values: None,
        local: false,
        ordering: None,
    }
}

/// Helper: build a ShapeProperty for a scalar (to-one) relation — the
/// `@HasOne` / `@BelongsToOne` case. Still `is_collection` (all relations are,
/// so the query pipeline treats them uniformly); `is_scalar_relation` is what
/// collapses it to a single value on hydration.
pub fn scalar_relation(name: &str, predicate: &str) -> ShapeProperty {
    let mut p = relation(name, predicate);
    p.is_scalar_relation = true;
    p
}

/// Helper: build a ShapeProperty for a literal-valued collection relation
/// (declares `sh:datatype`, so `literal:<type>:<value>` wire form is
/// decoded on hydration — the `@HasMany({ datatype: "xsd:string" })`
/// case in TypeScript). Use `http://www.w3.org/2001/XMLSchema#string` for the common
/// `HasMany<string>` scenario.
pub fn relation_with_datatype(name: &str, predicate: &str, datatype: &str) -> ShapeProperty {
    let mut p = relation(name, predicate);
    p.datatype = Some(datatype.to_string());
    p
}

/// Helper: build a ShapeProperty for a flag field.
pub fn flag(name: &str, predicate: &str, initial: &str) -> ShapeProperty {
    ShapeProperty {
        name: name.to_string(),
        predicate: predicate.to_string(),
        is_collection: false,
        is_flag: true,
        is_required: true,
        initial_value: Some(initial.to_string()),
        resolve_language: None,
        datatype: None,
        direction: None,
        is_scalar_relation: false,
        getter: None,
        where_filter: None,
        where_predicates: None,
        transform: None,
        interpretation_hint: None,
        identity: false,
        in_values: None,
        local: false,
        ordering: None,
    }
}

/// Helper: build a ModelShape from a list of properties.
pub fn shape(class: &str, properties: Vec<ShapeProperty>) -> ModelShape {
    ModelShape {
        target_class: class.to_string(),
        shape_uri: format!("{class}Shape"),
        properties,
        include_relations: Vec::new(),
        interpretation_hint: None,
        auto_accept: None,
    }
}

/// In-memory `ShapeResolver` used by the test suite to mimic the
/// production cache-backed resolver without a `PerspectiveInstance`.
/// Test code pre-registers `ModelShape` instances keyed by class name;
/// recursive include resolution then looks them up just like in production.
pub struct StaticShapeResolver {
    shapes: RwLock<HashMap<String, Arc<ModelShape>>>,
}

impl StaticShapeResolver {
    pub fn new() -> Self {
        Self {
            shapes: RwLock::new(HashMap::new()),
        }
    }

    pub fn register(&self, class_name: &str, shape: ModelShape) {
        self.shapes
            .write()
            .unwrap()
            .insert(class_name.to_string(), Arc::new(shape));
    }

    pub fn register_arc(&self, class_name: &str, shape: Arc<ModelShape>) {
        self.shapes
            .write()
            .unwrap()
            .insert(class_name.to_string(), shape);
    }

    pub fn from_json(class_name: &str, shape_json: &str) -> Result<(Self, Arc<ModelShape>), Error> {
        let shape = parse_shape_from_json(shape_json, class_name)?;
        let arc = Arc::new(shape);
        let resolver = Self::new();
        resolver.register_arc(class_name, arc.clone());
        Ok((resolver, arc))
    }
}

impl ShapeResolver for StaticShapeResolver {
    /// The shape registered under `class_name`, else (for a target class IRI,
    /// as classification asks) the one registered under its name: the
    /// fixtures hold one class per name. A shape found by IRI answers with that
    /// IRI as its target class, as a shape read from a store does: membership is
    /// read from the type index under that IRI.
    fn get_shape(&self, class_name: &str) -> Result<Arc<ModelShape>, Error> {
        let shapes = self.shapes.read().unwrap();
        if let Some(shape) = shapes.get(class_name) {
            return Ok(shape.clone());
        }
        let found = shapes.get(&class_name_of(class_name)).ok_or_else(|| {
            anyhow!(
                "StaticShapeResolver: no shape registered for '{}'",
                class_name
            )
        })?;
        Ok(Arc::new(ModelShape {
            target_class: class_name.to_string(),
            shape_uri: found.shape_uri.clone(),
            properties: found.properties.clone(),
            include_relations: found.include_relations.clone(),
            interpretation_hint: None,
            auto_accept: None,
        }))
    }
}

/// Test wrapper preserving the legacy `(store, class_name, query, Some(shape_json))`
/// invocation pattern.  Builds a one-shot `StaticShapeResolver` from the
/// shape JSON and delegates to the production `execute_model_query`.
pub async fn execute_model_query_from_json(
    store: &crate::perspectives::sparql_store::SparqlStore,
    class_name: &str,
    query_input: &super::types::ModelQueryInput,
    shape_json: &str,
) -> Result<super::types::ModelQueryResult, Error> {
    let (resolver, shape) = StaticShapeResolver::from_json(class_name, shape_json)?;
    super::query::execute_model_query(store, shape.as_ref(), query_input, &resolver).await
}

/// Test wrapper for `evaluate_getters_batch` that takes shape JSON.
pub fn evaluate_getters_batch_from_json(
    store: &crate::perspectives::sparql_store::SparqlStore,
    class_name: &str,
    instance_ids: &[String],
    property_names: Option<&[String]>,
    shape_json: &str,
) -> Result<serde_json::Value, Error> {
    let shape = parse_shape_from_json(shape_json, class_name)?;
    super::getters::evaluate_getters_batch(
        &crate::perspectives::sparql_store::EvalStop::none(),
        store,
        &shape,
        instance_ids,
        property_names,
    )
}

/// A link signed for real ([`TestSigner`]), stored with `ts` as its timestamp.
///
/// Reads that count only verified links — the classifier
/// (`subject_classes_of`), every read a `LinkGuard` joins — see a fixture's
/// links the same way the unguarded reads always did only when their
/// signature holds, and the signature covers the stored timestamp, so it must
/// name a date. `ts` stays verbatim when it parses (tests read the timestamp
/// back) and maps to epoch millis for a bare number, the forms the
/// classifier's fixtures use — different `ts` values still mint different
/// links. Anything else stays verbatim too: signed or not its timestamp never
/// parses, so it never counts, exactly as a fake proof never did.
pub fn signed_link(source: &str, predicate: &str, target: &str, ts: &str) -> LinkExpression {
    let (at, timestamp) = match DateTime::<Utc>::from_str(ts) {
        Ok(at) => (at, ts.to_string()),
        Err(_) => match ts.parse::<i64>() {
            Ok(ms) => {
                let at = DateTime::<Utc>::from_timestamp_millis(ms).expect("epoch millis");
                (at, at.to_rfc3339_opts(SecondsFormat::Millis, true))
            }
            Err(_) => {
                use std::hash::{Hash, Hasher};
                let mut h = std::collections::hash_map::DefaultHasher::new();
                ts.hash(&mut h);
                (
                    DateTime::<Utc>::from_timestamp_millis((h.finish() % 10_000_000_000) as i64)
                        .unwrap(),
                    ts.to_string(),
                )
            }
        },
    };
    let mut le = LinkExpression::from(
        TestSigner::generate().sign_at(
            Link {
                source: source.to_string(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            }
            .normalize(),
            at,
        ),
    );
    le.timestamp = timestamp;
    // The store refuses status-less inserts.
    le.status = Some(LinkStatus::Shared);
    le
}

/// Helper: build an InstanceLinks entry with explicit per-link timestamps.
///
/// `inst_links` derives an increasing timestamp from position, which is right
/// for most tests but cannot express the two cases that matter for duplicate
/// and last-write-wins handling: the same `(predicate, target)` appearing twice
/// at *different* timestamps (two reifiers over one triple), and links arriving
/// out of timestamp order. Each entry is `(predicate, target, timestamp)`.
pub fn inst_links_at(source: &str, links: Vec<(&str, &str, &str)>) -> InstanceLinks {
    InstanceLinks {
        source: source.to_string(),
        links: links
            .into_iter()
            .map(|(pred, tgt, ts)| {
                (
                    pred.to_string(),
                    tgt.to_string(),
                    "did:key:testauthor".to_string(),
                    ts.to_string(),
                )
            })
            .collect(),
    }
}

/// Helper: build an InstanceLinks entry.
pub fn inst_links(source: &str, links: Vec<(&str, &str)>) -> InstanceLinks {
    InstanceLinks {
        source: source.to_string(),
        links: links
            .into_iter()
            .enumerate()
            .map(|(i, (pred, tgt))| {
                (
                    pred.to_string(),
                    tgt.to_string(),
                    "did:key:testauthor".to_string(),
                    format!("2026-01-01T00:00:{i:02}.000Z"),
                )
            })
            .collect(),
    }
}

/// Give a bare test store type-index rules: those of the classes registered in the store, of
/// each shape in `roots`, and of every class their relations name. A store of a perspective
/// gets its rules when a shape is installed and is left alone; a fixture store has no
/// perspective, so its rules grow with each class it is queried for.
///
/// Most fixture links carry placeholder proofs, which never verify. A fixture query that opts
/// into them (`include_unverified`) is about what happens after selection, so its index counts
/// them too. Which links count in a real index is `index_membership_tests` and
/// `sparql_store::type_index`.
pub(crate) fn ensure_type_rules(
    store: &crate::perspectives::sparql_store::SparqlStore,
    roots: &[&ModelShape],
    resolver: &dyn ShapeResolver,
    include_unverified: bool,
) {
    use crate::perspectives::sparql_store::type_index::TypeRules;
    use crate::perspectives::sparql_store::EvalStop;
    use crate::perspectives::subject_classes_of::{class_rules, concrete_subject_classes};
    let current = store.type_rules();
    if current.fixture.is_none() && !current.classes.is_empty() {
        return;
    }
    let mut rules: TypeRules = (*current).clone();
    rules.fixture = Some(include_unverified);
    let mut add = |found: Vec<_>| {
        for rule in found {
            let rule: crate::perspectives::sparql_store::type_index::ClassRule = rule;
            rules.classes.retain(|held| held.class != rule.class);
            rules.classes.push(rule);
        }
    };
    let registered =
        concrete_subject_classes(&EvalStop::none(), store).expect("registered classes");
    add(class_rules(resolver, registered));

    // The roots as they are (a view is not what the resolver answers for its class), then the
    // classes their relations name.
    let mut targets: Vec<String> = Vec::new();
    let mut seen: Vec<String> = Vec::new();
    let names = |shape: &ModelShape| -> Vec<String> {
        shape
            .include_relations
            .iter()
            .map(|r| r.target().to_string())
            .filter(|t| !t.is_empty())
            .collect()
    };
    for root in roots {
        targets.extend(names(root));
    }
    while let Some(target) = targets.pop() {
        if seen.contains(&target) {
            continue;
        }
        if let Ok(found) = resolver.get_shape(&target) {
            targets.extend(names(&found));
            add(class_rules(resolver, [target.clone()]));
        }
        seen.push(target);
    }
    for root in roots {
        let triples = crate::perspectives::subject_classes_of::membership_triples(root);
        let mut rule = crate::perspectives::sparql_store::type_index::ClassRule {
            class: root.target_class.clone(),
            flags: Vec::new(),
            required: Vec::new(),
            single: crate::perspectives::subject_classes_of::single_valued(root),
        };
        for (predicate, value) in triples {
            match value {
                Some(value) => rule.flags.push((predicate, value)),
                None => rule.required.push(predicate),
            }
        }
        add(vec![rule]);
    }
    if rules != *current {
        store.set_type_rules(rules).expect("type rules");
    }
}
