//! Admin parts of `ad4m tui`: the Unyt and settings views, the text forms,
//! the confirmation dialog, and the write actions they start.
//!
//! Every write runs as a spawned task. The input loop only reads its result
//! from a channel, so a slow executor never blocks a key.
//! Binding and destructive writes (a Unyt join, with or without `--replace`,
//! removing a perspective or a settings entry) always go through [`Confirm`].

use std::sync::Arc;

use ad4m_client::types::PerspectiveHandle;
use ad4m_client::Ad4mClient;
use anyhow::{anyhow, Result};
use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};
use serde_json::{json, Value};
use tokio::sync::mpsc::UnboundedSender;

use crate::unyt;

/// Read-only facts about this CLI, collected once at start.
#[derive(Clone, Debug, Default)]
pub(crate) struct CliSettings {
    pub executor_url: String,
    pub auth: String,
    pub token_store: String,
    pub executor_data: String,
    pub allow_insecure_remote: bool,
}

impl CliSettings {
    pub(crate) fn collect(executor_url: &str, auth: String, allow_insecure_remote: bool) -> Self {
        Self {
            executor_url: super::display_executor_url(executor_url),
            auth,
            token_store: crate::login::token_dir()
                .join("tokens.json")
                .display()
                .to_string(),
            executor_data: crate::startup::executor_data_path().display().to_string(),
            allow_insecure_remote,
        }
    }
}

/// Hook for showing perspective content. The admin screen shows metadata
/// only. A future Rust renderer (or a template-driven one) implements this
/// trait; until then [`NoRenderer`] keeps the content out of the terminal.
pub trait PerspectiveRenderer {
    /// Rows to show under the metadata, or `None` for "not rendered".
    fn render(&self, perspective: &PerspectiveHandle) -> Option<Vec<String>>;
}

/// The default: no content rendering.
pub struct NoRenderer;

impl PerspectiveRenderer for NoRenderer {
    fn render(&self, _perspective: &PerspectiveHandle) -> Option<Vec<String>> {
        None
    }
}

/// Metadata rows for one perspective. No links, no content.
pub(crate) fn perspective_detail(
    perspective: &PerspectiveHandle,
    renderer: &dyn PerspectiveRenderer,
) -> Vec<String> {
    let mut rows = vec![
        format!(
            "Name: {}",
            perspective.name.as_deref().unwrap_or("<unnamed>")
        ),
        format!("UUID: {}", perspective.uuid),
        format!(
            "State: {}",
            perspective.state.as_deref().unwrap_or("<not reported>")
        ),
        format!(
            "Shared URL: {}",
            perspective.shared_url.as_deref().unwrap_or("<not shared>")
        ),
    ];
    match &perspective.neighbourhood {
        Some(neighbourhood) => {
            rows.push(format!(
                "Link language: {}",
                neighbourhood.data.link_language
            ));
            rows.push(format!("Neighbourhood author: {}", neighbourhood.author));
        }
        None => rows.push("Neighbourhood: <local only>".to_string()),
    }
    rows.push(String::new());
    match renderer.render(perspective) {
        Some(content) => rows.extend(content),
        None => {
            rows.push("Content: not rendered in the admin TUI.".to_string());
            rows.push("A Rust renderer/template plugs in via".to_string());
            rows.push("tui::admin::PerspectiveRenderer.".to_string());
        }
    }
    rows
}

/// The Unyt state shown on the Unyt screen.
#[derive(Clone, Debug, Default)]
pub(crate) struct UnytView {
    pub executor_status: Option<Value>,
    pub executor_error: Option<String>,
}

pub(crate) async fn fetch_unyt(client: &Ad4mClient) -> UnytView {
    let mut view = UnytView::default();
    match client
        .ws()
        .call_value("runtime.unytStatus", json!({}))
        .await
    {
        Ok(status) => view.executor_status = Some(status),
        Err(error) => view.executor_error = Some(error.to_string()),
    }
    view
}

pub(crate) fn unyt_lines(view: Option<&UnytView>) -> Vec<String> {
    let Some(view) = view else {
        return vec!["Unyt: <not loaded>".to_string()];
    };
    let mut lines = vec![
        "Join (identity services of the executor's universe)".to_string(),
        "  Press j to join with the email your Coasys ID was vouched with".to_string(),
        "  (J joins with --replace). The executor must have joined a Coasys ID.".to_string(),
    ];
    lines.push(String::new());
    lines.push("Executor wallet (runtime.unytStatus)".to_string());
    match (&view.executor_status, &view.executor_error) {
        (Some(status), _) => {
            if let Some(object) = status.as_object() {
                for (key, value) in object {
                    let value = match value {
                        Value::String(s) => s.clone(),
                        other => other.to_string(),
                    };
                    lines.push(format!("  {key}: {}", truncate(&value, 80)));
                }
            } else {
                lines.push(format!("  {}", truncate(&status.to_string(), 80)));
            }
        }
        (None, Some(error)) => {
            lines.push(format!("  Unavailable: {}", truncate(error, 80)));
            lines.push("  (wallet reads need the admin credential)".to_string());
        }
        (None, None) => lines.push("  <not loaded>".to_string()),
    }
    lines
}

fn truncate(text: &str, max: usize) -> String {
    if text.chars().count() <= max {
        text.to_string()
    } else {
        let cut: String = text.chars().take(max.saturating_sub(1)).collect();
        format!("{cut}…")
    }
}

/// An executor list the settings screen can edit.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ListKind {
    TrustedAgents,
    LinkLanguageTemplates,
    Friends,
}

impl ListKind {
    pub(crate) const ALL: [ListKind; 3] = [
        ListKind::TrustedAgents,
        ListKind::LinkLanguageTemplates,
        ListKind::Friends,
    ];

    pub(crate) fn title(self) -> &'static str {
        match self {
            ListKind::TrustedAgents => "Trusted agents",
            ListKind::LinkLanguageTemplates => "Link language templates",
            ListKind::Friends => "Friends",
        }
    }

    fn noun(self) -> &'static str {
        match self {
            ListKind::TrustedAgents => "agent DID",
            ListKind::LinkLanguageTemplates => "language address",
            ListKind::Friends => "friend DID",
        }
    }
}

/// One executor list, or why it could not be read.
pub(crate) type ListValue = std::result::Result<Vec<String>, String>;

#[derive(Clone, Debug, Default)]
pub(crate) struct ExecutorSettings {
    pub trusted_agents: Option<ListValue>,
    pub link_language_templates: Option<ListValue>,
    pub friends: Option<ListValue>,
}

impl ExecutorSettings {
    fn get(&self, kind: ListKind) -> Option<&ListValue> {
        match kind {
            ListKind::TrustedAgents => self.trusted_agents.as_ref(),
            ListKind::LinkLanguageTemplates => self.link_language_templates.as_ref(),
            ListKind::Friends => self.friends.as_ref(),
        }
    }
}

pub(crate) async fn fetch_settings(client: &Ad4mClient) -> ExecutorSettings {
    let (trusted, templates, friends) = tokio::join!(
        client.runtime.trusted_agents(),
        client.runtime.link_language_templates(),
        client.runtime.friends(),
    );
    ExecutorSettings {
        trusted_agents: Some(trusted.map_err(|e| e.to_string())),
        link_language_templates: Some(
            templates
                .map(|langs| langs.into_iter().map(|l| l.address).collect())
                .map_err(|e| e.to_string()),
        ),
        friends: Some(friends.map_err(|e| e.to_string())),
    }
}

/// One row on the settings screen.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum SettingRow {
    Section(String),
    ReadOnly { key: String, value: String },
    ListHeader { kind: ListKind, summary: String },
    ListEntry { kind: ListKind, value: String },
}

impl SettingRow {
    pub(crate) fn label(&self) -> String {
        match self {
            SettingRow::Section(title) => format!("── {title} ──"),
            SettingRow::ReadOnly { key, value } => format!("  {key:<24} {value}"),
            SettingRow::ListHeader { kind, summary } => {
                format!("  {:<24} {summary}  [a add]", kind.title())
            }
            SettingRow::ListEntry { value, .. } => format!("      • {value}  [d remove]"),
        }
    }

    pub(crate) fn kind(&self) -> Option<ListKind> {
        match self {
            SettingRow::ListHeader { kind, .. } | SettingRow::ListEntry { kind, .. } => Some(*kind),
            _ => None,
        }
    }
}

pub(crate) fn setting_rows(
    cli: &CliSettings,
    executor: Option<&ExecutorSettings>,
) -> Vec<SettingRow> {
    let ro = |key: &str, value: String| SettingRow::ReadOnly {
        key: key.to_string(),
        value,
    };
    let mut rows = vec![
        SettingRow::Section("CLI (read-only; set by flags/env)".to_string()),
        ro("Executor URL", cli.executor_url.clone()),
        ro("Authentication", cli.auth.clone()),
        ro("Token store", cli.token_store.clone()),
        ro(
            "Insecure remote",
            if cli.allow_insecure_remote {
                "allowed (--allow-insecure-remote)".to_string()
            } else {
                "refused".to_string()
            },
        ),
        ro("Executor data dir", cli.executor_data.clone()),
        SettingRow::Section("Executor (editable)".to_string()),
    ];
    for kind in ListKind::ALL {
        match executor.and_then(|e| e.get(kind)) {
            None => rows.push(SettingRow::ListHeader {
                kind,
                summary: "<not loaded>".to_string(),
            }),
            Some(Err(error)) => rows.push(SettingRow::ListHeader {
                kind,
                summary: format!("unavailable: {}", truncate(error, 50)),
            }),
            Some(Ok(values)) => {
                rows.push(SettingRow::ListHeader {
                    kind,
                    summary: match values.len() {
                        1 => "1 entry".to_string(),
                        n => format!("{n} entries"),
                    },
                });
                for value in values {
                    rows.push(SettingRow::ListEntry {
                        kind,
                        value: value.clone(),
                    });
                }
            }
        }
    }
    rows
}

/// A write the user asked for. Runs off the input loop.
#[derive(Clone, Debug)]
pub(crate) enum Action {
    UnytJoin { email: String, replace: bool },
    AddSetting { kind: ListKind, value: String },
    RemoveSetting { kind: ListKind, value: String },
    RemovePerspective { uuid: String },
}

impl Action {
    pub(crate) fn label(&self) -> &'static str {
        match self {
            Action::UnytJoin { .. } => "joining HoloFuel",
            Action::AddSetting { .. } => "adding the entry",
            Action::RemoveSetting { .. } => "removing the entry",
            Action::RemovePerspective { .. } => "removing the perspective",
        }
    }
}

#[derive(Debug)]
pub(crate) enum ActionResult {
    Done(String),
    Failed(String),
    /// An intermediate step of a running action (e.g. join); more results follow.
    Progress(String),
}

/// Runs `action`. Intermediate steps go to `sender` as
/// [`ActionResult::Progress`]; the returned value is the final result.
pub(crate) async fn run_action(
    client: Arc<Ad4mClient>,
    executor_url: String,
    action: Action,
    sender: UnboundedSender<ActionResult>,
) -> ActionResult {
    match perform(&client, &executor_url, action, &sender).await {
        Ok(result) => result,
        Err(error) => ActionResult::Failed(format!("{error:#}")),
    }
}

async fn perform(
    client: &Ad4mClient,
    executor_url: &str,
    action: Action,
    sender: &UnboundedSender<ActionResult>,
) -> Result<ActionResult> {
    Ok(match action {
        Action::UnytJoin { email, replace } => {
            unyt::require_loopback_executor(executor_url)?;
            let _ = sender.send(ActionResult::Progress(
                "Asking the identity services of the executor's universe for a joining provision"
                    .to_string(),
            ));
            client
                .ws()
                .call_value("runtime.unytJoin", unyt::join_params(&email, replace))
                .await?;
            ActionResult::Done("Join submitted; installing in the background.".to_string())
        }
        Action::AddSetting { kind, value } => {
            let value = value.trim().to_string();
            if value.is_empty() {
                return Err(anyhow!("empty {}", kind.noun()));
            }
            let r = &client.runtime;
            match kind {
                ListKind::TrustedAgents => drop(r.add_trusted_agents(vec![value.clone()]).await?),
                ListKind::LinkLanguageTemplates => {
                    drop(r.add_link_language_templates(vec![value.clone()]).await?)
                }
                ListKind::Friends => drop(r.add_friends(vec![value.clone()]).await?),
            }
            ActionResult::Done(format!("Added {value} to {}.", kind.title()))
        }
        Action::RemoveSetting { kind, value } => {
            let r = &client.runtime;
            match kind {
                ListKind::TrustedAgents => {
                    drop(r.delete_trusted_agents(vec![value.clone()]).await?)
                }
                ListKind::LinkLanguageTemplates => drop(
                    r.remove_link_language_templates(vec![value.clone()])
                        .await?,
                ),
                ListKind::Friends => drop(r.remove_friends(vec![value.clone()]).await?),
            }
            ActionResult::Done(format!("Removed {value} from {}.", kind.title()))
        }
        Action::RemovePerspective { uuid } => {
            client.perspectives.remove(uuid.clone()).await?;
            ActionResult::Done(format!("Removed perspective {uuid}."))
        }
    })
}

/// What a submitted form turns into.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FormKind {
    /// The email of a Unyt join; `replace` is `join --replace`.
    UnytJoin {
        replace: bool,
    },
    AddSetting(ListKind),
}

#[derive(Clone, Debug)]
pub(crate) struct Field {
    pub label: &'static str,
    pub value: String,
}

#[derive(Clone, Debug)]
pub(crate) struct Form {
    pub title: String,
    pub fields: Vec<Field>,
    pub focus: usize,
    pub kind: FormKind,
}

impl Form {
    pub(crate) fn new(kind: FormKind) -> Self {
        let field = |label| Field {
            label,
            value: String::new(),
        };
        let (title, fields) = match kind {
            FormKind::UnytJoin { replace } => (
                if replace {
                    "Join HoloFuel with --replace".to_string()
                } else {
                    "Join HoloFuel".to_string()
                },
                vec![field("Vouched email")],
            ),
            FormKind::AddSetting(kind) => (
                format!("Add to {}", kind.title()),
                vec![field(match kind {
                    ListKind::TrustedAgents => "Agent DID",
                    ListKind::LinkLanguageTemplates => "Language address",
                    ListKind::Friends => "Friend DID",
                })],
            ),
        };
        Self {
            title,
            fields,
            focus: 0,
            kind,
        }
    }

    pub(crate) fn lines(&self) -> Vec<String> {
        let mut lines: Vec<String> = self
            .fields
            .iter()
            .enumerate()
            .map(|(i, f)| {
                let shown = &f.value;
                let marker = if i == self.focus { ">" } else { " " };
                let cursor = if i == self.focus { "_" } else { "" };
                format!("{marker} {:<18} {shown}{cursor}", format!("{}:", f.label))
            })
            .collect();
        lines.push(String::new());
        lines.push("Enter next/submit  Tab next field  Esc cancel".to_string());
        lines
    }

    /// The action for a filled form, or an error to show inline.
    fn submit(&self) -> std::result::Result<Action, String> {
        let value = |i: usize| self.fields[i].value.trim().to_string();
        match self.kind {
            FormKind::UnytJoin { replace } => {
                let email = value(0);
                if !email.contains('@') {
                    return Err(
                        "enter the email address the Coasys ID was vouched with".to_string()
                    );
                }
                Ok(Action::UnytJoin { email, replace })
            }
            FormKind::AddSetting(kind) => {
                let v = value(0);
                if v.is_empty() {
                    return Err(format!("enter a {}", kind.noun()));
                }
                Ok(Action::AddSetting { kind, value: v })
            }
        }
    }
}

/// A yes/no question in front of a destructive or binding write.
#[derive(Clone, Debug)]
pub(crate) struct Confirm {
    pub title: String,
    pub body: Vec<String>,
    pub action: Action,
    pub scroll: std::cell::Cell<usize>,
    pub max_scroll: std::cell::Cell<usize>,
    pub page_rows: std::cell::Cell<usize>,
}

impl Confirm {
    pub(crate) fn new(action: Action) -> Self {
        let (title, body): (&str, Vec<String>) = match &action {
            Action::UnytJoin {
                email,
                replace: true,
            } => (
                "Join with --replace?",
                vec![
                    format!("Joins with {email}. Removes an installed wallet"),
                    "cell for another DNA and installs the new one.".to_string(),
                    "Its local source chain is LOST.".to_string(),
                ],
            ),
            Action::UnytJoin {
                email,
                replace: false,
            } => (
                "Join HoloFuel?",
                vec![
                    format!("Asks identity services to join with {email}"),
                    "and installs the wallet. Needs the admin credential".to_string(),
                    "and a loopback executor.".to_string(),
                ],
            ),
            Action::RemoveSetting { kind, value } => (
                "Remove entry?",
                vec![format!("Remove {value}"), format!("from {}.", kind.title())],
            ),
            Action::RemovePerspective { uuid } => (
                "Remove perspective?",
                vec![
                    format!("Removes perspective {uuid}"),
                    "and all its local links from this executor.".to_string(),
                ],
            ),
            add @ Action::AddSetting { .. } => ("Confirm", vec![add.label().to_string()]),
        };
        Self {
            title: title.to_string(),
            body,
            scroll: std::cell::Cell::new(0),
            max_scroll: std::cell::Cell::new(0),
            page_rows: std::cell::Cell::new(1),
            action,
        }
    }
}

/// A modal on top of the screen.
#[derive(Clone, Debug)]
pub(crate) enum Mode {
    Normal,
    Help,
    Form(Form),
    Confirm(Confirm),
}

impl Mode {
    /// Text entry: plain `q` types a letter instead of quitting.
    pub(crate) fn typing(&self) -> bool {
        matches!(self, Mode::Form(_))
    }
}

/// What a key in a modal did.
pub(crate) enum ModalOutcome {
    Stay,
    Close,
    Error(String),
    Run(Action),
}

pub(crate) fn modal_key(mode: &mut Mode, key: &KeyEvent) -> ModalOutcome {
    match mode {
        Mode::Normal => ModalOutcome::Stay,
        Mode::Help => match key.code {
            KeyCode::Esc | KeyCode::Char('?') | KeyCode::Enter => ModalOutcome::Close,
            _ => ModalOutcome::Stay,
        },
        Mode::Confirm(confirm) => match key.code {
            KeyCode::Char('y') | KeyCode::Char('Y') => ModalOutcome::Run(confirm.action.clone()),
            KeyCode::Down | KeyCode::Char('j') | KeyCode::PageDown => {
                let step = if key.code == KeyCode::PageDown {
                    confirm.page_rows.get()
                } else {
                    1
                };
                confirm.scroll.set(
                    confirm
                        .scroll
                        .get()
                        .saturating_add(step)
                        .min(confirm.max_scroll.get()),
                );
                ModalOutcome::Stay
            }
            KeyCode::Up | KeyCode::Char('k') | KeyCode::PageUp => {
                let step = if key.code == KeyCode::PageUp {
                    confirm.page_rows.get()
                } else {
                    1
                };
                confirm
                    .scroll
                    .set(confirm.scroll.get().saturating_sub(step));
                ModalOutcome::Stay
            }
            KeyCode::Char('n') | KeyCode::Char('N') | KeyCode::Esc => ModalOutcome::Close,
            _ => ModalOutcome::Stay,
        },
        Mode::Form(form) => {
            let last = form.fields.len() - 1;
            match key.code {
                KeyCode::Esc => ModalOutcome::Close,
                KeyCode::Tab | KeyCode::Down => {
                    form.focus = (form.focus + 1) % form.fields.len();
                    ModalOutcome::Stay
                }
                KeyCode::BackTab | KeyCode::Up => {
                    form.focus = (form.focus + last) % form.fields.len();
                    ModalOutcome::Stay
                }
                KeyCode::Enter if form.focus < last => {
                    form.focus += 1;
                    ModalOutcome::Stay
                }
                KeyCode::Enter => match form.submit() {
                    // A join is binding: it is confirmed before it runs.
                    Ok(action @ Action::UnytJoin { .. }) => {
                        *mode = Mode::Confirm(Confirm::new(action));
                        ModalOutcome::Stay
                    }
                    Ok(action) => ModalOutcome::Run(action),
                    Err(error) => ModalOutcome::Error(error),
                },
                KeyCode::Backspace => {
                    form.fields[form.focus].value.pop();
                    ModalOutcome::Stay
                }
                KeyCode::Char(c) if !key.modifiers.contains(KeyModifiers::CONTROL) => {
                    form.fields[form.focus].value.push(c);
                    ModalOutcome::Stay
                }
                _ => ModalOutcome::Stay,
            }
        }
    }
}

pub(crate) const HELP: &[&str] = &[
    "Global",
    "  1-5 / Tab   switch screen     r   refresh now",
    "  ?           this help         q   quit (Ctrl-C always quits)",
    "  j/k ↑/↓     move selection",
    "",
    "1 Node        version, DID, health; uptime/network not reported",
    "2 Unyt        j join (vouched email, confirm)",
    "              J join --replace (vouched email, confirm)",
    "3 Perspectives  metadata only; n neighbourhoods only",
    "              enter raw links  D remove perspective (confirm)",
    "4 Links       raw debug list (max 200); Esc back",
    "5 Settings    a add to list  d remove entry (confirm)",
    "",
    "Forms: Enter next/submit, Tab next field, Esc cancel",
    "Confirm: y yes, n/Esc no",
];

#[cfg(test)]
mod tests {
    use super::*;

    fn key(code: KeyCode) -> KeyEvent {
        KeyEvent::new(code, KeyModifiers::NONE)
    }

    #[test]
    fn a_join_form_checks_the_email_and_asks_before_it_runs() {
        let mut mode = Mode::Form(Form::new(FormKind::UnytJoin { replace: false }));
        assert!(mode.typing());
        for c in "nobody".chars() {
            modal_key(&mut mode, &key(KeyCode::Char(c)));
        }
        assert!(matches!(
            modal_key(&mut mode, &key(KeyCode::Enter)),
            ModalOutcome::Error(e) if e.contains("vouched")
        ));
        for c in "@example.org".chars() {
            modal_key(&mut mode, &key(KeyCode::Char(c)));
        }
        assert!(matches!(
            modal_key(&mut mode, &key(KeyCode::Enter)),
            ModalOutcome::Stay
        ));
        let Mode::Confirm(confirm) = &mode else {
            panic!("a submitted join opens a confirm")
        };
        assert_eq!(confirm.title, "Join HoloFuel?");
        assert!(confirm.body[0].contains("nobody@example.org"));
        match modal_key(&mut mode, &key(KeyCode::Char('y'))) {
            ModalOutcome::Run(Action::UnytJoin { email, replace }) => {
                assert_eq!(email, "nobody@example.org");
                assert!(!replace);
            }
            _ => panic!("expected the join"),
        }
    }

    #[test]
    fn a_replace_join_warns_that_the_source_chain_is_lost() {
        let mut form = Form::new(FormKind::UnytJoin { replace: true });
        assert!(form.title.contains("--replace"));
        form.fields[0].value = " a@b.c ".to_string();
        let action = form.submit().unwrap();
        assert!(matches!(
            &action,
            Action::UnytJoin { email, replace: true } if email == "a@b.c"
        ));
        let confirm = Confirm::new(action);
        assert!(confirm.body.join(" ").contains("LOST"));
    }

    #[test]
    fn a_confirm_runs_only_on_yes() {
        let join = Action::UnytJoin {
            email: "a@b.c".to_string(),
            replace: false,
        };
        let mut mode = Mode::Confirm(Confirm::new(join));
        assert!(matches!(
            modal_key(&mut mode, &key(KeyCode::Enter)),
            ModalOutcome::Stay
        ));
        assert!(matches!(
            modal_key(&mut mode, &key(KeyCode::Char('n'))),
            ModalOutcome::Close
        ));
        assert!(matches!(
            modal_key(&mut mode, &key(KeyCode::Char('y'))),
            ModalOutcome::Run(Action::UnytJoin { replace: false, .. })
        ));
    }

    #[test]
    fn settings_rows_mark_failed_lists_and_list_entries() {
        let cli = CliSettings::default();
        let executor = ExecutorSettings {
            trusted_agents: Some(Ok(vec!["did:key:a".to_string()])),
            link_language_templates: Some(Err("forbidden".to_string())),
            friends: None,
        };
        let rows = setting_rows(&cli, Some(&executor));
        assert!(rows.contains(&SettingRow::ListEntry {
            kind: ListKind::TrustedAgents,
            value: "did:key:a".to_string()
        }));
        let text: Vec<String> = rows.iter().map(SettingRow::label).collect();
        assert!(text.iter().any(|l| l.contains("unavailable: forbidden")));
        assert!(text
            .iter()
            .any(|l| l.contains("Friends") && l.contains("<not loaded>")));
    }

    #[test]
    fn the_default_renderer_shows_no_content() {
        let p = PerspectiveHandle {
            name: Some("Notes".to_string()),
            neighbourhood: None,
            shared_url: None,
            uuid: "u-1".to_string(),
            state: Some("Private".to_string()),
        };
        let rows = perspective_detail(&p, &NoRenderer);
        assert!(rows.iter().any(|r| r.contains("not rendered")));
        assert!(rows.iter().any(|r| r == "State: Private"));
    }
}
