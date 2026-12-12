//! `interact` commands on a shape (design §3): a constructor, setter or
//! destructor entry `{ "action": "interact", "source": <url|"this">,
//! "predicate": <interaction name>, "target": <JSON object text> }` invokes
//! a language interaction instead of writing links. `create_subject`,
//! `update_subject` and `remove_subject` submit language interactions to this
//! runner. In mutate, interactions whose answers are not needed to stage wait
//! until the entire op validates and stages its graph work. Language effects
//! are outside the graph batch and cannot be rolled back. Returned deltas
//! reach `apply_language_interaction_delta`.
//!
//! The action's own JSON `target` is parsed as a JSON object and the
//! caller's values merged over it; an interaction never goes through
//! `resolve_property_value` or `execute_commands`' parameter substitution
//! (§3.4). An action list that mixes interaction and link actions is an
//! authoring error.

use std::cell::{Cell, RefCell};
use std::collections::BTreeMap;

use anyhow::anyhow;
use anyhow::Error as AnyError;
use serde_json::{Map, Value};

use super::{Action, Command, PerspectiveInstance, Staged};
use crate::agent::AgentContext;
use crate::languages::mount_types::MountDelta;
use crate::languages::LanguageController;
use crate::perspectives::shacl_parser::SHACLShape;
use crate::types::InteractionCall;

tokio::task_local! {
    // Only the write core's own batch permits language interactions. A
    // caller-owned batch must never make side effects before its commit.
    static OWNED_LANGUAGE_INTERACTION_BATCH: String;
}

pub(crate) async fn with_owned_language_interaction_batch<F: std::future::Future>(
    batch: String,
    write: F,
) -> F::Output {
    OWNED_LANGUAGE_INTERACTION_BATCH.scope(batch, write).await
}

/// Effects belong to one mutate, including interactions whose result could not
/// be decoded.
#[derive(Default)]
pub(crate) struct LanguageInteractionEffects {
    pub(crate) attempted: bool,
    pub(crate) minted_ids: Vec<String>,
}

tokio::task_local! {
    static LANGUAGE_INTERACTION_EFFECTS: RefCell<LanguageInteractionEffects>;
}

pub(crate) async fn track_language_interaction_effects<F: std::future::Future>(
    write: F,
) -> (F::Output, LanguageInteractionEffects) {
    LANGUAGE_INTERACTION_EFFECTS
        .scope(RefCell::new(LanguageInteractionEffects::default()), async {
            let result = write.await;
            let effects = LANGUAGE_INTERACTION_EFFECTS.with(|effects| effects.take());
            (result, effects)
        })
        .await
}

tokio::task_local! {
    // The socket may drop a mutation only until its first interaction attempt.
    static COMPLETE_INTERACTION_COMMANDS: Cell<bool>;
}

/// Cancellation before language effects drops the handler. Once an interaction
/// is attempted, keep polling it so its minted ids or partial-effects error reach
/// the caller. The cancellation branch and the write run on the same task.
pub(crate) async fn complete_started_interaction_commands<F, C>(
    write: F,
    cancelled: C,
) -> Option<F::Output>
where
    F: std::future::Future,
    C: std::future::Future,
{
    COMPLETE_INTERACTION_COMMANDS
        .scope(Cell::new(false), async {
            tokio::pin!(write);
            tokio::select! {
                biased;
                _ = cancelled => {
                    if COMPLETE_INTERACTION_COMMANDS.with(Cell::get) {
                        Some(write.await)
                    } else {
                        None
                    }
                }
                result = &mut write => Some(result),
            }
        })
        .await
}

/// Any prior language interaction may have changed membership without refreshing the mirror.
/// The interaction endpoint does not identify which records its parameters affect.
pub(crate) fn language_interaction_attempted() -> bool {
    LANGUAGE_INTERACTION_EFFECTS
        .try_with(|effects| effects.borrow().attempted)
        .unwrap_or(false)
}

/// Language interactions whose answers are not needed to stage the graph wait
/// until the entire op validates. Constructors still run immediately because
/// their minted id is a dependency.
pub(crate) struct DeferredLanguageInteractions(Vec<LanguageInteractionRun>);

tokio::task_local! {
    static DEFERRED_LANGUAGE_INTERACTIONS: RefCell<Vec<LanguageInteractionRun>>;
}

pub(crate) async fn defer_interaction_commands<F: std::future::Future>(
    write: F,
) -> (F::Output, DeferredLanguageInteractions) {
    DEFERRED_LANGUAGE_INTERACTIONS
        .scope(RefCell::new(Vec::new()), async {
            let result = write.await;
            let interactions =
                DEFERRED_LANGUAGE_INTERACTIONS.with(|interactions| interactions.take());
            (result, DeferredLanguageInteractions(interactions))
        })
        .await
}

impl DeferredLanguageInteractions {
    pub(crate) async fn run(
        self,
        perspective: &PerspectiveInstance,
        batch: &str,
        agent: &AgentContext,
    ) -> Result<(), AnyError> {
        perspective
            .run_interaction_commands(&self.0, Some(batch), agent)
            .await?;
        Ok(())
    }
}

/// Whether `shape` declares an `interact` command on its constructor, its
/// destructor, or a member's setter, adder or remover.
fn shape_runs_interactions(shape: &SHACLShape) -> bool {
    shape
        .constructor_actions
        .iter()
        .chain(&shape.destructor_actions)
        .chain(
            shape
                .properties
                .iter()
                .flat_map(|p| p.setter.iter().chain(&p.adder).chain(&p.remover)),
        )
        .any(|a| a.action == "interact")
}

/// One language interaction a write makes: the interaction `name` on the
/// expression URL `source` with the merged JSON object `params`.
#[derive(Clone)]
pub(super) struct LanguageInteractionRun {
    constructor: bool,
    pub(super) source: String,
    pub(super) name: String,
    pub(super) params: Map<String, Value>,
    /// The classes whose actions contributed this interaction, sorted, each
    /// once: the class part of each `where_` ("{class}.{member}").
    pub(super) classes: Vec<String>,
}

impl LanguageInteractionRun {
    /// The same interaction on the same source with the same params:
    /// one interaction, whichever classes asked for it.
    pub(super) fn same_interaction(&self, other: &LanguageInteractionRun) -> bool {
        self.constructor == other.constructor
            && self.source == other.source
            && self.name == other.name
            && self.params == other.params
    }

    /// Add `other`'s classes to this interaction's.
    pub(super) fn add_classes(&mut self, other: &LanguageInteractionRun) {
        for class in &other.classes {
            add_class(&mut self.classes, class.clone());
        }
    }
}

/// The class a `where_` label ("{class}.{member}") names.
fn class_of_where(where_: &str) -> String {
    where_
        .rsplit_once('.')
        .map(|(class, _)| class)
        .unwrap_or(where_)
        .to_string()
}

/// Add `class` to the sorted, deduplicated `classes`.
fn add_class(classes: &mut Vec<String>, class: String) {
    if let Err(at) = classes.binary_search(&class) {
        classes.insert(at, class);
    }
}

/// A `(source, interaction)` group under accumulation: every
/// contributing action's `target` defaults and the caller's values, each
/// merged in order on its own side. `into_run` merges all defaults first
/// and all caller values last, so a later action's default can never
/// overwrite an earlier caller value.
pub(super) struct LanguageInteractionGroup {
    source: String,
    name: String,
    defaults: Map<String, Value>,
    values: Map<String, Value>,
    classes: Vec<String>,
}

impl LanguageInteractionGroup {
    /// The `LanguageInteractionRun` this group accumulated: every default
    /// under every caller value.
    pub(super) fn into_run(self) -> LanguageInteractionRun {
        let mut params = self.defaults;
        params.extend(self.values);
        LanguageInteractionRun {
            constructor: false,
            source: self.source,
            name: self.name,
            params,
            classes: self.classes,
        }
    }
}

/// What one interaction answered: its `MountDelta`, and why its result did
/// not parse as one, if it did not.
pub(super) struct LanguageInteractionAnswer {
    pub(super) delta: MountDelta,
    pub(super) malformed: Option<String>,
}

/// The `LanguageInteractionAnswer` of an interaction that returned `result`.
/// No result, or JSON `null`, is no delta: accepted, the next resync picks
/// the change up (§3.4). A result that is not a `MountDelta` object is
/// malformed: the interaction still happened, so it is not an error here, but
/// its delta is dropped and its `address`, when that alone is a string, kept.
pub(super) fn parse_language_interaction_result(result: Option<&str>) -> LanguageInteractionAnswer {
    let malformed = |delta: MountDelta, why: String| LanguageInteractionAnswer {
        delta,
        malformed: Some(why),
    };
    let Some(text) = result else {
        return LanguageInteractionAnswer {
            delta: MountDelta::default(),
            malformed: None,
        };
    };
    let value = match serde_json::from_str::<Value>(text) {
        Ok(Value::Null) => {
            return LanguageInteractionAnswer {
                delta: MountDelta::default(),
                malformed: None,
            }
        }
        Ok(value @ Value::Object(_)) => value,
        Ok(_) => return malformed(MountDelta::default(), "not a JSON object".into()),
        Err(e) => return malformed(MountDelta::default(), format!("not JSON: {e}")),
    };
    match serde_json::from_value::<MountDelta>(value.clone()) {
        Ok(delta) => LanguageInteractionAnswer {
            delta,
            malformed: None,
        },
        Err(e) => {
            let address = value
                .get("address")
                .and_then(Value::as_str)
                .map(str::to_string);
            malformed(
                MountDelta {
                    address,
                    ..MountDelta::default()
                },
                e.to_string(),
            )
        }
    }
}

impl PerspectiveInstance {
    pub(crate) async fn has_language_interaction_constructor(
        &self,
        class: &str,
    ) -> Result<bool, AnyError> {
        Ok(self
            .get_constructor_actions(class)
            .await?
            .iter()
            .any(|c| c.action == Action::Interact))
    }

    /// Whether a stored action list invokes a language (an `interact`
    /// command). Used by the validated core before taking the direct
    /// collection-link path.
    pub(crate) async fn has_interaction_command(
        &self,
        class: &str,
        property: &str,
        action: &str,
    ) -> Result<bool, AnyError> {
        Ok(self
            .get_property_actions_from_shacl(class, property, action)
            .await?
            .is_some_and(|actions| actions.iter().any(|c| c.action == Action::Interact)))
    }

    /// Check an action list before another part of the op can invoke a language.
    pub(crate) async fn validate_property_actions(
        &self,
        class: &str,
        property: &str,
        action: &str,
        base: &str,
    ) -> Result<(), AnyError> {
        let actions = if action == "ad4m://setter" {
            self.get_property_setter_actions(class, property).await?
        } else {
            self.get_property_actions_from_shacl(class, property, action)
                .await?
        }
        .unwrap_or_default();
        let where_ = format!("{class}.{property}");
        let (interact_commands, _) = Self::partition_actions(actions, &where_)?;
        for command in interact_commands {
            Self::language_interaction_run(&command, Some(base), Map::new(), &where_)?;
        }
        Ok(())
    }

    /// Group all collection interactions of one operation, including the concrete
    /// classes an abstract write reaches, before invoking any interaction.
    pub(crate) async fn run_collection_language_interactions(
        &self,
        targets: Vec<(String, String, Vec<Value>)>,
        action: &str,
        base: &str,
        batch: Option<&str>,
        agent: &AgentContext,
    ) -> Result<(), AnyError> {
        let mut groups = BTreeMap::new();
        for (class, property, members) in targets {
            let actions = self
                .get_property_actions_from_shacl(&class, &property, action)
                .await?
                .unwrap_or_default();
            let where_ = format!("{class}.{property}");
            let (interact_commands, _) = Self::partition_actions(actions, &where_)?;
            if members.is_empty() {
                continue;
            }
            if interact_commands.is_empty() {
                return Err(anyhow!(
                    "action list of {where_} no longer contains interaction commands"
                ));
            }
            for command in interact_commands {
                let mut values = Map::new();
                values.insert(property.clone(), Value::Array(members.clone()));
                Self::group_language_interaction(
                    &mut groups,
                    &command,
                    Some(base),
                    values,
                    &where_,
                )?;
            }
        }
        let interactions: Vec<_> = groups
            .into_values()
            .map(LanguageInteractionGroup::into_run)
            .collect();
        self.run_interaction_commands(&interactions, batch, agent)
            .await?;
        Ok(())
    }

    /// Split `commands` into interaction commands and link actions. A list that
    /// contains an interaction command must contain only interaction commands —
    /// anything else would be a silently dropped write, so it is an error
    /// naming the list (`where_`, e.g. `MountThing.title`,
    /// `MountThing.constructor`).
    pub(super) fn partition_actions(
        commands: Vec<Command>,
        where_: &str,
    ) -> Result<(Vec<Command>, Vec<Command>), AnyError> {
        if !commands.iter().any(|c| c.action == Action::Interact) {
            return Ok((Vec::new(), commands));
        }
        if commands.iter().any(|c| c.action != Action::Interact) {
            return Err(anyhow!(
                "action list of {where_} mixes interaction and link actions"
            ));
        }
        Ok((commands, Vec::new()))
    }

    /// The JSON object an interaction command's `target` contributes (usually
    /// "{}"), under which the caller's values are merged. Empty is `{}`;
    /// anything that is not a JSON object is an authoring error, not a
    /// parameter to substitute into.
    fn language_interaction_target_object(
        target: Option<&str>,
        where_: &str,
    ) -> Result<Map<String, Value>, AnyError> {
        match target.map(str::trim) {
            None | Some("") => Ok(Map::new()),
            Some(text) => match serde_json::from_str::<Value>(text) {
                Ok(Value::Object(map)) => Ok(map),
                _ => Err(anyhow!(
                    "interaction command of {where_} has a target that is not a JSON object: {text:?}"
                )),
            },
        }
    }

    /// The `(source, interaction)` key an interaction command resolves to:
    /// `source` resolved ("this" → the instance URL `instance`, an error
    /// when there is none yet), the interaction name from `predicate`.
    fn language_interaction_key(
        command: &Command,
        instance: Option<&str>,
        where_: &str,
    ) -> Result<(String, String), AnyError> {
        let source = match command.source.as_deref().unwrap_or_default() {
            "this" => instance
                .ok_or_else(|| {
                    anyhow!(
                        "interaction command of {where_} has source \"this\" but there is no instance yet"
                    )
                })?
                .to_string(),
            "" => {
                return Err(anyhow!(
                    "interaction command of {where_} has no source expression URL"
                ))
            }
            source => source.to_string(),
        };
        LanguageController::parse_expr_url(&source)
            .map_err(|error| anyhow!("interaction command of {where_}: {error}"))?;
        let name = command
            .predicate
            .clone()
            .filter(|name| !name.trim().is_empty())
            .ok_or_else(|| {
                anyhow!("interaction command of {where_} has no predicate to name the interaction")
            })?;
        Ok((source, name))
    }

    /// The resolved `LanguageInteractionRun` of one interaction command:
    /// `source` resolved ("this" → the instance URL `instance`, an error
    /// when there is none yet), the interaction name from `predicate`, the
    /// fixed `target` params with `values` merged over them.
    pub(super) fn language_interaction_run(
        command: &Command,
        instance: Option<&str>,
        values: Map<String, Value>,
        where_: &str,
    ) -> Result<LanguageInteractionRun, AnyError> {
        let (source, name) = Self::language_interaction_key(command, instance, where_)?;
        let mut params =
            Self::language_interaction_target_object(command.target.as_deref(), where_)?;
        params.extend(values);
        Ok(LanguageInteractionRun {
            constructor: false,
            source,
            name,
            params,
            classes: vec![class_of_where(where_)],
        })
    }

    /// Add `command`'s interaction to `groups`, keyed by (resolved source,
    /// interaction name): every interaction of one setter list lands in its
    /// group and shares one invocation, so `update_subject` of several
    /// properties makes a single `update` carrying each of them (§3.3).
    /// The defaults and the caller's values accumulate on their own side
    /// of the group: merged straight into the params, a later action's
    /// default for an earlier property would overwrite the caller's
    /// explicit value.
    pub(super) fn group_language_interaction(
        groups: &mut BTreeMap<(String, String), LanguageInteractionGroup>,
        command: &Command,
        instance: Option<&str>,
        values: Map<String, Value>,
        where_: &str,
    ) -> Result<(), AnyError> {
        let (source, name) = Self::language_interaction_key(command, instance, where_)?;
        let defaults = Self::language_interaction_target_object(command.target.as_deref(), where_)?;
        groups
            .entry((source.clone(), name.clone()))
            .and_modify(|g| {
                g.defaults.extend(defaults.clone());
                g.values.extend(values.clone());
                add_class(&mut g.classes, class_of_where(where_));
            })
            .or_insert(LanguageInteractionGroup {
                source,
                name,
                defaults,
                values,
                classes: vec![class_of_where(where_)],
            });
        Ok(())
    }

    /// Refuse an interaction-bearing write before resolving any link values: custom
    /// resolvers create expressions and cannot undo them when admission fails.
    /// Whether the caller may invoke a language interaction at all is decided at
    /// the API boundary (`write_runs_interactions`), not here.
    pub(crate) fn check_language_interaction_admission(
        batch_id: Option<&str>,
    ) -> Result<(), AnyError> {
        if batch_id.is_some_and(|id| {
            !OWNED_LANGUAGE_INTERACTION_BATCH
                .try_with(|owned| owned == id)
                .unwrap_or(false)
        }) {
            return Err(anyhow!("interaction commands cannot run inside a batch"));
        }
        Ok(())
    }

    /// Whether a write reaching `targets` can invoke a language interaction:
    /// one of the classes whose actions it runs declares an `interact`
    /// command. Each target is a `(class, base)` pair — the class the write
    /// names and the record it writes, `base` `None` for a create
    /// (`instances::interaction_targets` computes them for a mutate call).
    ///
    /// For an abstract class the write reaches the record's classes
    /// (`write_targets`), or every class the abstract class reads when `base`
    /// is `None` or names no record the store shows — an earlier op of the
    /// same call may mint it.
    ///
    /// The API boundary (`perspective.mutate`, the MCP write tools) asks this
    /// to require `expression:update` of the caller's session before anything
    /// runs, as `expression.interact` does: the interaction runs as the
    /// writer, so whatever the language signs or writes during it is the
    /// writer's. Executor-internal writes are never refused — nothing in the
    /// write core asks.
    pub(crate) fn write_runs_interactions(
        &self,
        targets: &[(String, Option<String>)],
    ) -> Result<bool, AnyError> {
        for (class, base) in targets {
            let classes = if self.is_abstract_class(class)? {
                match base
                    .as_ref()
                    .and_then(|b| self.write_targets(class, b, &Staged::none()).ok())
                {
                    Some(classes) => classes,
                    None => self.resolve_abstract(class)?.classes.clone(),
                }
            } else {
                vec![class.clone()]
            };
            if self
                .shapes(Some(classes))?
                .iter()
                .any(|s| shape_runs_interactions(&s.shape))
            {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Run `interactions` in order and hand each returned `MountDelta` to
    /// `apply_language_interaction_delta`. A caller batch is refused before
    /// the first interaction: a language interaction cannot be rolled back
    /// with the batch's links. Returns the answers in run order.
    pub(super) async fn run_interaction_commands(
        &self,
        interactions: &[LanguageInteractionRun],
        batch_id: Option<&str>,
        context: &AgentContext,
    ) -> Result<Vec<LanguageInteractionAnswer>, AnyError> {
        if interactions.is_empty() {
            return Ok(Vec::new());
        }
        Self::check_language_interaction_admission(batch_id)?;
        self.authorise_language_interaction_sources(interactions)
            .await?;
        if interactions.iter().all(|run| !run.constructor)
            && DEFERRED_LANGUAGE_INTERACTIONS
                .try_with(|pending| pending.borrow_mut().extend_from_slice(interactions))
                .is_ok()
        {
            return Ok(Vec::new());
        }
        let mut answers = Vec::with_capacity(interactions.len());
        for (i, run) in interactions.iter().enumerate() {
            // A purpose can be unmounted while an earlier call runs: check
            // again before each later call goes out (Lal, #1914 12-04).
            if i > 0 {
                self.authorise_language_interaction_sources(std::slice::from_ref(run))
                    .await?;
            }
            let (lang, _) = LanguageController::parse_expr_url(&run.source)
                .map_err(|e| anyhow!("interaction command source {:?}: {e}", run.source))?;
            // The mount the call's delta may land in: the one active
            // before the call went out. An unmount meanwhile wins.
            let generation = self.active_mount_generation(&lang).await;
            let answer = self.execute_language_interaction(run, context).await?;
            if let Some(why) = &answer.malformed {
                log::warn!(
                    "interaction {} on {}: the interaction succeeded but its result is not a \
                     delta ({why}); its changes wait for the next resync",
                    run.name,
                    run.source
                );
            }
            // Ordered as of its return: the delta is at least as new as
            // anything the language emitted before the call ended.
            let seq = super::next_mount_seq();
            self.apply_language_interaction_delta(&lang, &answer.delta, generation, seq, context)
                .await;
            answers.push(answer);
        }
        Ok(answers)
    }

    /// Refuse, before the first call, a call whose language this
    /// perspective has not given to the class it writes for: the call's
    /// language must be held by a purpose in force here, and that purpose
    /// must claim the class whose shape the write uses (resolved as the
    /// write resolves it, so a bare name checks the IRI it reaches).
    ///
    /// A shape is a shared link any member may write, so a member can
    /// give a class a setter that calls any interaction on any installed
    /// language; another member's ordinary write would then make that
    /// call under their own identity (final review P1-1). This check
    /// narrows that to the languages and classes `perspective.mounts`
    /// shows. It does not close it: a member who can write a shape can
    /// also write a mount entry for the language, and activating an
    /// installed language needs no prompt. Full closure needs governance
    /// to check DNA links (mount entries and shapes) before they count.
    pub(super) async fn authorise_language_interaction_sources(
        &self,
        calls: &[LanguageInteractionRun],
    ) -> Result<(), AnyError> {
        if calls.is_empty() {
            return Ok(());
        }
        let purposes = self.purposes_in_force().await?;
        for run in calls {
            let (lang, _) = LanguageController::parse_expr_url(&run.source)
                .map_err(|e| anyhow!("interaction command source {:?}: {e}", run.source))?;
            // One language may be held by more than one purpose (the
            // mirror combines them): any purpose that holds it and claims
            // the class allows the call.
            let holders: Vec<_> = purposes
                .values()
                .filter(|p| p.language() == Some(lang.as_str()))
                .collect();
            if holders.is_empty() {
                return Err(anyhow!(
                    "interaction command of {} refused: language {lang} is held by no purpose \
                     in force in this perspective (no purpose in force holds it)",
                    run.classes.join(", ")
                ));
            }
            for class in &run.classes {
                let iri = self
                    .get_shape(class)
                    .map(|shape| shape.target_class.clone())
                    .unwrap_or_else(|_| class.clone());
                if !holders
                    .iter()
                    .any(|p| p.classes().iter().any(|claimed| *claimed == iri))
                {
                    let names: Vec<&str> = holders.iter().map(|p| p.purpose.as_str()).collect();
                    return Err(anyhow!(
                        "interaction command of {iri} refused: purpose {} holds language {lang} but \
                         does not claim class {iri}",
                        names.join(", ")
                    ));
                }
            }
        }
        Ok(())
    }

    /// One interaction: `run.name` on `run.source` with `run.params` as the
    /// single JSON object argument. Returns what the language answered
    /// (`parse_language_interaction_result`).
    async fn execute_language_interaction(
        &self,
        run: &LanguageInteractionRun,
        context: &AgentContext,
    ) -> Result<LanguageInteractionAnswer, AnyError> {
        // The interaction runs as the writer: what the language signs or
        // writes during it (zome calls, its own links) is the writer's.
        // A failing interaction can have written before throwing, too.
        let _ = LANGUAGE_INTERACTION_EFFECTS.try_with(|effects| {
            let mut effects = effects.borrow_mut();
            effects.attempted = true;
            let _ = COMPLETE_INTERACTION_COMMANDS.try_with(|complete| complete.set(true));
        });
        let result = LanguageController::global_instance()
            .expression_interact(
                &run.source,
                &InteractionCall {
                    name: run.name.clone(),
                    parameters_stringified: Value::Object(run.params.clone()).to_string(),
                },
                context,
            )
            .await
            .map_err(|e| anyhow!("{e}"))?;
        let answer = parse_language_interaction_result(result.as_deref());
        if run.constructor {
            if let Some(address) = answer
                .delta
                .address
                .as_ref()
                .filter(|a| !a.trim().is_empty())
            {
                if let Ok((scheme, _)) = LanguageController::parse_expr_url(&run.source) {
                    let _ = LANGUAGE_INTERACTION_EFFECTS.try_with(|effects| {
                        effects
                            .borrow_mut()
                            .minted_ids
                            .push(format!("{scheme}://{address}"));
                    });
                }
            }
        }
        Ok(answer)
    }

    /// Where the delta a `call` returns becomes links: the same per-record
    /// expansion `sync_mount` runs, so a created record is queryable before
    /// the call's RPC returns (A4). Only into the mount `generation` names
    /// (active when the call went out): a language this perspective does
    /// not mount, or no longer mounts, gets no links. A failure is logged,
    /// not fatal — the next `sync_mount` converges the store with the
    /// snapshot anyway.
    async fn apply_language_interaction_delta(
        &self,
        lang_address: &str,
        delta: &MountDelta,
        generation: Option<u64>,
        seq: u64,
        context: &AgentContext,
    ) {
        let Some(generation) = generation else {
            log::debug!(
                "interaction command on {lang_address}: not mounted in perspective {}; its delta is not applied",
                self.uuid
            );
            return;
        };
        // The mirror is its single owner's (`mount_owner`): another writer's result is not
        // applied, the owner's next sync reads what the language holds for the owner.
        if !self.is_owned_as(context).await {
            log::warn!(
                "interaction command on {lang_address}: the writer is not the single owner of perspective {}; its delta is not applied",
                self.uuid
            );
            return;
        }
        if let Err(e) = self
            .clone()
            .apply_mount_delta(lang_address, delta, generation, seq)
            .await
        {
            log::warn!("interaction command on {lang_address}: applying its delta failed: {e}");
        }
    }

    /// `create_subject` for a class whose constructor is a language
    /// interaction: the whole `initial_values` object is the interaction's
    /// parameters, the caller's `expression_address` is ignored, and the
    /// interaction's `address` names the new instance (§3.3).
    pub(super) async fn create_through_language_interaction(
        &self,
        class_name: &str,
        commands: Vec<Command>,
        initial_values: Option<Value>,
        batch_id: Option<String>,
        context: &AgentContext,
    ) -> Result<Option<String>, AnyError> {
        let where_ = format!("{class_name}.constructor");
        let (interact_commands, _) = Self::partition_actions(commands, &where_)?;
        if interact_commands.len() != 1 {
            return Err(anyhow!(
                "{where_}: an interaction constructor requires exactly one action"
            ));
        }
        let values = match initial_values {
            Some(Value::Object(map)) => map,
            _ => Map::new(),
        };
        let mut interactions = Vec::with_capacity(interact_commands.len());
        for command in &interact_commands {
            // A constructor has no instance for `source: "this"` to mean.
            let mut interaction =
                Self::language_interaction_run(command, None, values.clone(), &where_)?;
            interaction.constructor = true;
            interactions.push(interaction);
        }
        let answers = self
            .run_interaction_commands(&interactions, batch_id.as_deref(), context)
            .await?;
        let first = answers.first();
        let Some(address) = first.and_then(|a| a.delta.address.clone()) else {
            // The record may exist in the language now: say so, so a
            // client does not retry and make a second one.
            return Err(match first.and_then(|a| a.malformed.as_deref()) {
                Some(why) => anyhow!(
                    "{where_}: the interaction succeeded but its result was malformed ({why}) and \
                     names no address; the record may exist, do not retry"
                ),
                None => anyhow!("create returned no address"),
            });
        };
        if address.trim().is_empty() {
            return Err(anyhow!(
                "{where_}: create returned an empty address; the record may exist, do not retry"
            ));
        }
        let (scheme, _) = LanguageController::parse_expr_url(&interactions[0].source)
            .map_err(|e| anyhow!("{e}"))?;
        let url = format!("{scheme}://{address}");
        if !crate::perspectives::model_query::is_safe_iri_target(&url) {
            return Err(anyhow!(
                "{where_}: create returned an address that is not a safe IRI; the record may exist, do not retry"
            ));
        }
        Ok(Some(url))
    }

    /// Whether `class_name`'s constructor makes a language call — MCP's
    /// `instance_create` checks this to keep its batch out of
    /// `create_subject`'s way, since calls cannot run inside one.
    pub(crate) async fn constructor_is_interaction(
        &self,
        class_name: &str,
    ) -> Result<bool, AnyError> {
        Ok(self
            .get_constructor_actions(class_name)
            .await?
            .iter()
            .any(|c| c.action == Action::Interact))
    }

    /// `class_name`'s `ad4m://setter` for `prop` classified as calls or
    /// link actions, `None` when the shape declares none. A write that
    /// involves a `Interaction` setter cannot run inside a batch
    /// (`run_interaction_commands`), so `instances` asks here before it opens its
    /// own.
    pub(crate) async fn property_setter_kind(
        &self,
        class_name: &str,
        prop: &str,
    ) -> Result<Option<SetterKind>, AnyError> {
        Ok(self
            .get_property_setter_actions(class_name, prop)
            .await?
            .map(|commands| {
                if commands.iter().any(|c| c.action == Action::Interact) {
                    SetterKind::Interaction
                } else {
                    SetterKind::Links
                }
            }))
    }

    /// `class_name`'s `ad4m://adder` or `ad4m://remover` (`predicate`) for
    /// `prop` classified as calls or link actions, `None` when the shape
    /// declares none.
    pub(crate) async fn property_member_kind(
        &self,
        class_name: &str,
        prop: &str,
        predicate: &str,
    ) -> Result<Option<SetterKind>, AnyError> {
        Ok(self
            .get_property_actions_from_shacl(class_name, prop, predicate)
            .await?
            .map(|commands| {
                if commands.iter().any(|c| c.action == Action::Interact) {
                    SetterKind::Interaction
                } else {
                    SetterKind::Links
                }
            }))
    }

    /// Run `class_name`'s `call` adder or remover (`predicate`) for `prop`
    /// on the instance `base`: one call per interaction, with
    /// `{prop: members}` as its params — what an adder or remover through
    /// an abstract class sends. Unbatched, like every call.
    pub(crate) async fn run_member_interactions(
        &self,
        class_name: &str,
        prop: &str,
        predicate: &str,
        base: &str,
        members: Vec<Value>,
        context: &AgentContext,
    ) -> Result<(), AnyError> {
        let where_ = format!("{class_name}.{prop}");
        let commands = self
            .get_property_actions_from_shacl(class_name, prop, predicate)
            .await?
            .ok_or_else(|| anyhow!("{where_} declares no {predicate}"))?;
        let (interaction_command_list, _) = Self::partition_actions(commands, &where_)?;
        let mut groups: BTreeMap<(String, String), LanguageInteractionGroup> = BTreeMap::new();
        for command in &interaction_command_list {
            let mut one = Map::new();
            one.insert(prop.to_string(), Value::Array(members.clone()));
            Self::group_language_interaction(&mut groups, command, Some(base), one, &where_)?;
        }
        let calls: Vec<LanguageInteractionRun> = groups
            .into_values()
            .map(LanguageInteractionGroup::into_run)
            .collect();
        self.run_interaction_commands(&calls, None, context).await?;
        Ok(())
    }

    /// `class_name`'s `ad4m://destructor` classified as calls or link
    /// actions, `None` when the shape declares none. As with the setters,
    /// a `call` destructor cannot run inside a batch.
    pub(crate) async fn destructor_kind(
        &self,
        class_name: &str,
    ) -> Result<Option<SetterKind>, AnyError> {
        Ok(self
            .get_shape_actions_from_shacl(class_name, "ad4m://destructor")
            .await?
            .map(|commands| {
                if commands.iter().any(|c| c.action == Action::Interact) {
                    SetterKind::Interaction
                } else {
                    SetterKind::Links
                }
            }))
    }
}

/// How a property's `ad4m://setter` writes: language calls or links.
/// `interaction_commands` refuses a mixed list (`partition_actions`), so one
/// `Interaction` member classifies the whole setter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SetterKind {
    /// `call` actions — the write calls into a language and cannot run
    /// inside a batch.
    Interaction,
    /// Link actions (`collectionSetter`, `addLink`, `setSingleTarget`, …).
    Links,
}
