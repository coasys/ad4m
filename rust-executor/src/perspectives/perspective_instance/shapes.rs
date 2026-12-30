//! Class registration: `register_shapes` writes the shapes of model classes
//! and `shapes` reads them back, both against one cached registry.
//!
//! A class is its target class IRI. Its links are the two index links on
//! that IRI (`http://www.w3.org/1999/02/22-rdf-syntax-ns#type ad4m://SubjectClass`, `ad4m://shape`), its shape
//! node and one node per property, as `shacl_parser::shape_links` writes
//! them. Those are the class's *own* links (`shacl_parser::is_own_link`);
//! any other link on the same nodes is an annotation and is never touched.
//!
//! Registering compares the own links a shape gives with the own links
//! stored, as triples (source, predicate, target as the store reads it
//! back). Equal sets write nothing. Otherwise one diff adds the missing
//! triples and removes every copy of each stale one. Copies of an expected
//! triple stay: two peers that registered the same shape agree.

use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::sync::Arc;
use ts_rs::TS;

use super::expected_links::ExpectedLinks;
use super::PerspectiveInstance;
use crate::agent::AgentContext;
use crate::perspectives::shacl_parser::{
    canonical_json, class_name_of, is_own_link, shape_from_links, shape_links, SHACLShape,
    ShapeNode, SHAPE_PREDICATE, SUBJECT_CLASS,
};
use crate::perspectives::sparql_store::canonical_target;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::{DecoratedLinkExpression, Link, LinkExpression, LinkMutations, LinkStatus};

/// What `register_shapes` did, by target class IRI (two classes may share a
/// name), each sorted.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct RegisterResult {
    /// Classes whose stored shape already was the one given: nothing written.
    pub unchanged: Vec<String>,
    /// Classes written or rewritten.
    pub written: Vec<String>,
    /// The shapes generation once the registry holds the new shapes. It
    /// grows with every change to the installed shapes.
    #[ts(type = "number")]
    pub generation: u64,
}

/// A registered class: its name, its shape, and the SHA-256 (hex) of the
/// shape's canonical JSON.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ShapeSummary {
    pub name: String,
    pub shape: SHACLShape,
    pub hash: String,
}

/// The parts of a `register_shapes` write beyond the shapes themselves:
/// `presigned`, already signed expressions committed among the additions —
/// a mount signs its entry itself so the log rule judges its real
/// timestamp and hash before the diff commits it; `drop_classes`, the
/// classes whose stored own links the same diff removes; and `expected`,
/// the reads the commit must still find (`persist_link_diff_if` checks
/// them under `persist_lock`).
pub(crate) struct RegisterWrite<'a> {
    pub(crate) presigned: Vec<LinkExpression>,
    pub(crate) drop_classes: &'a [String],
    pub(crate) expected: &'a [ExpectedLinks],
}

/// The identity of a stored triple: the target as the store reads it back,
/// so `literal:string:a b` and `literal:string:a%20b` are one triple.
pub(super) type Triple = (String, String, String);

/// A class's stored own links by target class IRI, as `register_shapes`
/// compares them: the cache entry the fast path reads.
pub(super) type OwnLinks = BTreeMap<String, BTreeSet<Triple>>;

fn triple(link: &Link) -> Triple {
    (
        link.source.clone(),
        link.predicate.clone().unwrap_or_default(),
        canonical_target(&link.target),
    )
}

/// The SHA-256 (hex) of `shape`'s canonical JSON.
pub(crate) fn shape_hash(shape: &SHACLShape) -> String {
    hex::encode(Sha256::digest(canonical_json(shape).as_bytes()))
}

impl PerspectiveInstance {
    /// The own links stored for the class `target_class` that count (a link
    /// whose verdict does not count decides no schema, here or in
    /// `load_shape`): its index links, those of every shape it points to, and
    /// of every property those shapes list. A non-counting copy of a link a
    /// shape gives is not held, so `register_shapes` writes a counting one.
    fn own_shape_links(
        &self,
        target_class: &str,
    ) -> Result<Vec<DecoratedLinkExpression>, AnyError> {
        #[cfg(test)]
        probe::bump();
        let own_of = |node: ShapeNode, source: &str| -> Result<_, AnyError> {
            Ok(self
                .sparql_store
                .admitted_shared()
                .get_links_by_source(&EvalStop::none(), source)?
                .into_iter()
                .filter(|l| {
                    l.counts()
                        && l.data
                            .predicate
                            .as_deref()
                            .is_some_and(|p| is_own_link(node, p, &l.data.target))
                })
                .collect::<Vec<DecoratedLinkExpression>>())
        };
        let targets_of = |links: &[DecoratedLinkExpression], predicate: &str| -> BTreeSet<String> {
            links
                .iter()
                .filter(|l| l.data.predicate.as_deref() == Some(predicate))
                .map(|l| l.data.target.clone())
                .collect()
        };
        let mut own = own_of(ShapeNode::Class, target_class)?;
        for shape in targets_of(&own, SHAPE_PREDICATE) {
            let shape_links = own_of(ShapeNode::Shape, &shape)?;
            for property in targets_of(&shape_links, "http://www.w3.org/ns/shacl#property") {
                own.extend(own_of(ShapeNode::Property, &property)?);
            }
            own.extend(shape_links);
        }
        Ok(own)
    }

    /// Every registered class with a readable shape, sorted by name, then by
    /// target class. Cached until the installed shapes change.
    pub(crate) fn shape_registry(&self) -> Result<Arc<Vec<ShapeSummary>>, AnyError> {
        let generation = {
            let cache = self.abstract_cache.read().unwrap();
            if let Some(registry) = &cache.registry {
                return Ok(registry.clone());
            }
            cache.generation
        };
        let classes = self.registered_classes()?;
        let mut registry = Vec::new();
        let mut own_links = BTreeMap::new();
        for target_class in classes {
            let links: Vec<Link> = self
                .own_shape_links(&target_class)?
                .into_iter()
                .map(|l| l.data)
                .collect();
            // The triple set is kept for every class, also one whose shape
            // does not parse: the fast path still must not read it again.
            own_links.insert(
                target_class.clone(),
                links.iter().map(triple).collect::<BTreeSet<Triple>>(),
            );
            if let Some(shape) = shape_from_links(&target_class, &links) {
                registry.push(ShapeSummary {
                    name: class_name_of(&target_class),
                    hash: shape_hash(&shape),
                    shape,
                });
            }
        }
        registry.sort_by(|a, b| {
            (&a.name, &a.shape.target_class).cmp(&(&b.name, &b.shape.target_class))
        });
        let registry = Arc::new(registry);
        let mut cache = self.abstract_cache.write().unwrap();
        // Read against shapes that changed meanwhile: answer, don't keep.
        if cache.generation == generation {
            cache.own_links = Some(Arc::new(own_links));
            cache.registry = Some(registry.clone());
        }
        Ok(registry)
    }

    /// Every class IRI the store holds a counting index link for: the
    /// classes a write's drop or rewrite must not strip shared links from.
    /// Parsed or not — an unparseable class still owns the links it has.
    fn registered_classes(&self) -> Result<BTreeSet<String>, AnyError> {
        Ok(self
            .sparql_store
            .admitted_shared()
            .query_links(
                &EvalStop::none(),
                None,
                Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type"),
                Some(SUBJECT_CLASS),
                None,
                None,
                None,
            )?
            .into_iter()
            .filter(|l| l.counts())
            .map(|l| l.data.source)
            .collect())
    }

    /// The own-link triple sets cached beside the registry, keyed by target
    /// class IRI, with the shapes generation they belong to (read under one
    /// lock: `forget_derived_shapes` bumps the generation and drops the sets
    /// together). `register_shapes` compares a registration's expected
    /// links against them for its fast path. Filled through
    /// `shape_registry` when cold. `None` when a fill raced a shape change
    /// and was not kept: the caller then takes the slow path.
    fn shape_own_links(&self) -> Result<Option<(Arc<OwnLinks>, u64)>, AnyError> {
        let snapshot = |cache: &super::abstract_classes::AbstractCache| {
            cache
                .own_links
                .clone()
                .map(|own_links| (own_links, cache.generation))
        };
        if let Some(cached) = snapshot(&self.abstract_cache.read().unwrap()) {
            return Ok(Some(cached));
        }
        self.shape_registry()?;
        Ok(snapshot(&self.abstract_cache.read().unwrap()))
    }

    /// The registered classes `names` names (all of them for `None`), each
    /// by its name (every class of that name, the least IRI first) or its
    /// target class IRI.
    pub fn shapes(&self, names: Option<Vec<String>>) -> Result<Vec<ShapeSummary>, AnyError> {
        let registry = self.shape_registry()?;
        Ok(match names {
            None => registry.as_ref().clone(),
            Some(names) => {
                let names: HashSet<String> = names.into_iter().collect();
                registry
                    .iter()
                    .filter(|s| names.contains(&s.name) || names.contains(&s.shape.target_class))
                    .cloned()
                    .collect()
            }
        })
    }

    /// The names of the registered classes, sorted, each once.
    pub fn class_names(&self) -> Result<Vec<String>, AnyError> {
        let mut names: Vec<String> = self
            .shape_registry()?
            .iter()
            .map(|s| s.name.clone())
            .collect();
        names.dedup();
        Ok(names)
    }

    /// Every registered class, sorted by name then IRI, each by the key that
    /// reads it: its name, or its target class IRI when another class shares
    /// the name (the bare name reads only the least IRI).
    pub fn class_keys(&self) -> Result<Vec<String>, AnyError> {
        let registry = self.shape_registry()?;
        let shared = |name: &str| registry.iter().filter(|s| s.name == name).count() > 1;
        Ok(registry
            .iter()
            .map(|s| {
                if shared(&s.name) {
                    s.shape.target_class.clone()
                } else {
                    s.name.clone()
                }
            })
            .collect())
    }

    /// Refuse a shape URI a node other than its class already holds.
    /// `register_shapes` runs it on both paths: before an all-unchanged
    /// answer from the cache, and under `sdna_change_mutex` before a write.
    fn refuse_held_shape_uris(&self, shape_uris: &BTreeMap<&str, &str>) -> Result<(), AnyError> {
        for (shape_uri, target_class) in shape_uris {
            let holders = self.sparql_store.query_links(
                &EvalStop::none(),
                None,
                Some(SHAPE_PREDICATE),
                Some(shape_uri),
                None,
                None,
                None,
            )?;
            if let Some(other) = holders.iter().find(|l| l.data.source != *target_class) {
                return Err(anyhow!(
                    "Shape '{shape_uri}' already belongs to class '{}': class '{target_class}' \
                     needs its own shape URI.",
                    other.data.source
                ));
            }
        }
        Ok(())
    }

    /// Register `shapes`, each as the class of its target class IRI.
    ///
    /// A class whose stored own links already are the ones its shape gives
    /// is left alone. For the others, one diff (Shared) adds the missing
    /// links and removes the stale own links; links other apps put on the
    /// class, shape or property nodes stay. A shape given a new
    /// `node_shape_uri` moves: the class points to the new shape node and
    /// the old one's own links go.
    ///
    /// Answers once the registry and the shape cache hold the new shapes.
    /// Refuses, before writing anything: a shape the encoder refuses, two
    /// shapes for one target class, and a shape URI another class holds.
    /// Two classes may share a name (`class_name_of` their target classes,
    /// `a://Task` and `b://Task`): each is addressed by its IRI, and the bare
    /// name reads the least IRI (`model_query::shape::find_class`).
    pub async fn register_shapes(
        &mut self,
        shapes: Vec<SHACLShape>,
        context: &AgentContext,
    ) -> Result<RegisterResult, AnyError> {
        self.register_shapes_with(shapes, LinkMutations::default(), &[], context)
            .await
    }

    /// [`Self::register_shapes`], with `extra` mutations and the removal of
    /// the own shape links of the classes in `write.drop_classes` committed
    /// in the same diff (one `link_mutations` call, one link-language
    /// commit). A mount writes its shapes and its entry this way (mount
    /// design §2.4).
    pub(crate) async fn register_shapes_with(
        &mut self,
        shapes: Vec<SHACLShape>,
        extra: LinkMutations,
        drop_classes: &[String],
        context: &AgentContext,
    ) -> Result<RegisterResult, AnyError> {
        self.register_shapes_inner(
            shapes,
            extra,
            RegisterWrite {
                presigned: Vec::new(),
                drop_classes,
                expected: &[],
            },
            context,
            false,
        )
        .await
    }

    /// [`Self::register_shapes_with`] for a caller that already holds
    /// `sdna_change_mutex` (a mount checks its classes and writes them under
    /// one hold, so no other registration lands in between).
    pub(crate) async fn register_shapes_holding_sdna_lock(
        &mut self,
        shapes: Vec<SHACLShape>,
        extra: LinkMutations,
        write: RegisterWrite<'_>,
        context: &AgentContext,
    ) -> Result<RegisterResult, AnyError> {
        self.register_shapes_inner(shapes, extra, write, context, true)
            .await
    }

    async fn register_shapes_inner(
        &mut self,
        shapes: Vec<SHACLShape>,
        extra: LinkMutations,
        write: RegisterWrite<'_>,
        context: &AgentContext,
        sdna_held: bool,
    ) -> Result<RegisterResult, AnyError> {
        let RegisterWrite {
            presigned,
            drop_classes,
            expected,
        } = write;
        let has_extra = !extra.additions.is_empty()
            || !extra.removals.is_empty()
            || !presigned.is_empty()
            || !drop_classes.is_empty();
        let mut given: BTreeMap<String, Vec<Link>> = BTreeMap::new();
        for shape in shapes {
            let target_class = shape.target_class.clone();
            let links = shape_links(shape, &class_name_of(&target_class))?;
            if given.insert(target_class.clone(), links).is_some() {
                return Err(anyhow!(
                    "Two shapes for class '{target_class}' in one call: give each class once."
                ));
            }
        }
        let shape_uris: BTreeMap<&str, &str> = given
            .iter()
            .flat_map(|(target_class, links)| {
                links
                    .iter()
                    .filter(|l| {
                        l.source == *target_class && l.predicate.as_deref() == Some(SHAPE_PREDICATE)
                    })
                    .map(move |l| (l.target.as_str(), target_class.as_str()))
            })
            .collect();
        if shape_uris.len() < given.len() {
            return Err(anyhow!(
                "Two classes in one call share a shape URI: give each class its own."
            ));
        }

        // A call whose classes all match the registry's cached own-link
        // sets writes nothing: answer it without `sdna_change_mutex` and
        // without a store read per node. Race: a registration that commits
        // between the cache's fill and this answer is taken as having
        // committed after it — the answer describes the state just before
        // its commit, what this call would see had it taken the mutex
        // first.
        if let Some((own_links, generation)) = self.shape_own_links()?.filter(|_| !has_extra) {
            let all_unchanged = given.iter().all(|(target_class, links)| {
                let wanted: BTreeSet<Triple> = links.iter().map(triple).collect();
                own_links.get(target_class) == Some(&wanted)
            });
            if all_unchanged {
                self.refuse_held_shape_uris(&shape_uris)?;
                self.refresh_owed_type_index();
                return Ok(RegisterResult {
                    unchanged: given.keys().cloned().collect(),
                    written: Vec::new(),
                    generation,
                });
            }
        }

        let mutex = self.sdna_change_mutex.clone();
        let _guard = if sdna_held {
            None
        } else {
            #[cfg(test)]
            let hook = self.sdna_lock_hook.lock().unwrap().take();
            #[cfg(test)]
            if let Some(hook) = hook {
                hook().await;
            }
            Some(mutex.lock().await)
        };

        self.refuse_held_shape_uris(&shape_uris)?;

        let mut unchanged = Vec::new();
        let mut written = Vec::new();
        let mut mutations = extra;
        // A property node is `{namespace}{Class}.{property}`. `a://Thing`
        // property `x.y` and `a://Thing.x` property `y` are the same node,
        // so a link on it can be the own link of more than one class — and
        // the node's own links do not say which class's shape wrote one.
        // The links a drop or a rewrite must not remove are therefore the
        // ones each surviving class's stored shape still produces: the
        // links the classes being written are about to store, plus what
        // every other registered class's shape resolves to now.
        let mut retained_triples = BTreeSet::new();
        for links in given.values() {
            retained_triples.extend(links.iter().map(triple));
        }
        let handled: BTreeSet<String> = given.keys().chain(drop_classes).cloned().collect();
        // What the dropped and rewritten classes hold and no class in this call stores.
        let mut doomed: Vec<DecoratedLinkExpression> = Vec::new();
        for target_class in drop_classes {
            if given.contains_key(target_class) {
                continue;
            }
            doomed.extend(
                self.own_shape_links(target_class)?
                    .into_iter()
                    .filter(|l| !retained_triples.contains(&triple(&l.data))),
            );
        }
        for (target_class, links) in given {
            let wanted: BTreeSet<Triple> = links.iter().map(triple).collect();
            let stored = self.own_shape_links(&target_class)?;
            let held: BTreeSet<Triple> = stored.iter().map(|l| triple(&l.data)).collect();
            if wanted == held {
                unchanged.push(target_class);
                continue;
            }
            let mut added = BTreeSet::new();
            mutations.additions.extend(
                links
                    .into_iter()
                    .filter(|l| {
                        let t = triple(l);
                        !held.contains(&t) && added.insert(t)
                    })
                    .map(Into::into),
            );
            doomed.extend(
                stored
                    .into_iter()
                    .filter(|l| !retained_triples.contains(&triple(&l.data))),
            );
            written.push(target_class);
        }
        // Reading every other class costs a store read per node, so only a call that
        // would remove something pays for it: registering a new class does not.
        if !doomed.is_empty() {
            for class in self.registered_classes()? {
                if handled.contains(&class) {
                    continue;
                }
                let own: Vec<Link> = self
                    .own_shape_links(&class)?
                    .into_iter()
                    .map(|l| l.data)
                    .collect();
                match shape_from_links(&class, &own) {
                    Some(shape) => match shape_links(shape, &class_name_of(&class)) {
                        Ok(links) => retained_triples.extend(links.iter().map(triple)),
                        // The stored shape parses but does not rebuild —
                        // declarations another class's writes merged onto a
                        // shared node. Keep the whole of its links, as the
                        // unreadable case does.
                        Err(error) => {
                            log::warn!(
                                "register_shapes: '{class}' is stored but does not rebuild: \
                                 {error:#}"
                            );
                            retained_triples.extend(own.iter().map(triple));
                        }
                    },
                    // A class whose stored links do not parse keeps the whole
                    // of them: nothing else can say which are its shape's.
                    None => retained_triples.extend(own.iter().map(triple)),
                }
            }
            mutations.removals.extend(
                doomed
                    .into_iter()
                    .filter(|l| !retained_triples.contains(&triple(&l.data)))
                    .map(Into::into),
            );
        }

        if !written.is_empty()
            || !mutations.additions.is_empty()
            || !mutations.removals.is_empty()
            || !presigned.is_empty()
        {
            self.link_mutations_presigned(
                mutations,
                presigned,
                LinkStatus::Shared,
                context,
                expected,
            )
            .await?;
            // The write dropped every cached shape (`write_link_diff`): the
            // cache is keyed by what readers ask for, a class's IRI and its
            // name, and a new class of a name can change which class the name
            // reads (the least IRI).
        } else {
            self.refresh_owed_type_index();
        }
        self.shape_registry()?;
        for target_class in &written {
            if let Err(e) = self.get_shape(target_class) {
                log::warn!("register_shapes: '{target_class}' is stored but does not load: {e:#}");
            }
        }
        // In `given`'s order: sorted by target class IRI.
        Ok(RegisterResult {
            unchanged,
            written,
            generation: self.shapes_generation(),
        })
    }

    /// An unchanged registration writes nothing, so no shape-own-link write
    /// ever cleared the cache and ran `refresh_type_index`: a rebuild an
    /// earlier install still owes — a failed scoped rebuild's pending set,
    /// or dirt left marked — must not wait for the next real change. One
    /// already in flight pays it: a refresh then would only widen the dirt
    /// to every class for the rebuild's rest and queue a no-op install
    /// behind it.
    fn refresh_owed_type_index(&self) {
        if self.sparql_store.type_rebuild_in_flight() {
            return;
        }
        if self.sparql_store.type_index_owed() {
            self.refresh_type_index();
        }
    }

    /// [`Self::register_shapes`] for one shape given as JSON.
    pub async fn register_shape_json(
        &mut self,
        shape_json: &str,
        context: &AgentContext,
    ) -> Result<RegisterResult, AnyError> {
        let shape: SHACLShape = serde_json::from_str(shape_json)
            .map_err(|e| anyhow!("Failed to parse SHACL JSON: {e}"))?;
        self.register_shapes(vec![shape], context).await
    }
}

#[cfg(test)]
pub(super) mod probe {
    //! Test hook: how often `own_shape_links` read the store on the
    //! calling thread, so a test can see an unchanged `register_shapes`
    //! ran the fast path (no reads). Thread-local: tests run in parallel
    //! on their own threads and would disturb a shared counter. It stays
    //! exact because every `own_shape_links` call a test makes runs on
    //! the test's own thread — `#[tokio::test]`'s current-thread runtime,
    //! and no `spawn_blocking` or other thread reaches it.
    use std::cell::Cell;

    thread_local! {
        static OWN_SHAPE_READS: Cell<usize> = const { Cell::new(0) };
    }

    pub(super) fn count() -> usize {
        OWN_SHAPE_READS.get()
    }

    pub(super) fn reset() {
        OWN_SHAPE_READS.set(0);
    }

    pub(super) fn bump() {
        OWN_SHAPE_READS.set(OWN_SHAPE_READS.get() + 1);
    }
}

#[cfg(test)]
#[path = "shapes_tests.rs"]
mod tests;
