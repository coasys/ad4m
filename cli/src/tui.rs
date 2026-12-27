//! Admin and debug screens for `ad4m tui`.
//!
//! Five screens, in this order: node status, Unyt, perspectives (metadata
//! only), the raw links of one perspective, and settings. Keys `1`..`5` open
//! them, Tab moves to the next, `?` shows every key. The open screen loads
//! again on its own interval. A slow load or a running write never blocks
//! `q` or Ctrl-C: loads are polled in input slices, writes run as spawned
//! tasks (see [`admin`]). A screen change or `r` drops a load that is already
//! running, so the next loop can start the one the key asked for. The links
//! screen shows at most 200 links.

pub(crate) mod admin;
#[cfg(test)]
mod snapshots;

use std::future::Future;
use std::io::{self, Stdout};
use std::pin::Pin;
use std::sync::Arc;
use std::time::{Duration, Instant};

use ad4m_client::connect::normalize_base_url;
use ad4m_client::types::{AgentStatus, LinkExpression, PerspectiveHandle, RuntimeInfo};
use ad4m_client::ws_rpc::WsRpcClient;
use ad4m_client::Ad4mClient;
use anyhow::{Context, Result};
use crossterm::{
    cursor::{Hide, Show},
    event::{self, Event, KeyCode, KeyEvent, KeyEventKind, KeyModifiers},
    execute,
    terminal::{disable_raw_mode, enable_raw_mode, EnterAlternateScreen, LeaveAlternateScreen},
};
use ratatui::{
    backend::CrosstermBackend,
    layout::Rect,
    layout::{Constraint, Direction, Layout},
    style::{Color, Modifier, Style},
    text::{Line, Span},
    widgets::{Block, Borders, Clear, List, ListItem, ListState, Paragraph, Wrap},
    Frame, Terminal,
};

const REFRESH: Duration = Duration::from_secs(2);
/// How often the input loop looks for a key while a refresh is in flight.
const INPUT_SLICE: Duration = Duration::from_millis(50);
const LINK_LIMIT: i64 = 200;
/// The index and settings change rarely; do not poll them every two seconds.
const SLOW_REFRESH: Duration = Duration::from_secs(15);

use admin::{
    Action, ActionResult, CliSettings, Confirm, ExecutorSettings, Form, FormKind, ModalOutcome,
    Mode, NoRenderer, PerspectiveRenderer, SettingRow, UnytView,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Screen {
    Status,
    Unyt,
    Perspectives,
    Links,
    Settings,
}

impl Screen {
    fn next(self) -> Self {
        match self {
            Screen::Status => Screen::Unyt,
            Screen::Unyt => Screen::Perspectives,
            Screen::Perspectives => Screen::Links,
            Screen::Links => Screen::Settings,
            Screen::Settings => Screen::Status,
        }
    }

    fn interval(self) -> Duration {
        match self {
            Screen::Unyt | Screen::Settings => SLOW_REFRESH,
            _ => REFRESH,
        }
    }

    fn title(self) -> &'static str {
        match self {
            Screen::Status => "Node status",
            Screen::Unyt => "Unyt",
            Screen::Perspectives => "Perspectives (metadata)",
            Screen::Links => "Links (raw debug)",
            Screen::Settings => "Settings",
        }
    }
}

struct Model {
    executor_url: String,
    screen: Screen,
    agent: Option<AgentStatus>,
    runtime: Option<RuntimeInfo>,
    perspectives: Vec<PerspectiveHandle>,
    selected: usize,
    neighbourhoods_only: bool,
    links: Vec<LinkExpression>,
    /// True once the open perspective has a successful links response.
    /// An empty `links` before that is "not loaded", not "no links".
    links_loaded: bool,
    link_selected: usize,
    open_uuid: Option<String>,
    error: Option<String>,
    action_error: Option<String>,
    progress: Option<String>,
    loaded_at: Option<Instant>,
    /// Bumped when the user asks for a new load. An in-flight result from an
    /// older generation is dropped, so `r` and a screen change are not overwritten.
    refresh_gen: u64,
    /// Round trip of the last good status load, for the health row.
    latency_ms: Option<u128>,
    unyt: Option<UnytView>,
    executor_settings: Option<ExecutorSettings>,
    cli: CliSettings,
    setting_selected: usize,
    mode: Mode,
    /// Result of the last write, shown in the status bar.
    notice: Option<String>,
    /// The write in flight, if any. One at a time.
    busy: Option<&'static str>,
    renderer: Box<dyn PerspectiveRenderer>,
}

impl Model {
    fn new(executor_url: String) -> Self {
        Self {
            executor_url: display_executor_url(&executor_url),
            screen: Screen::Status,
            agent: None,
            runtime: None,
            perspectives: Vec::new(),
            selected: 0,
            neighbourhoods_only: false,
            links: Vec::new(),
            links_loaded: false,
            link_selected: 0,
            open_uuid: None,
            error: None,
            action_error: None,
            progress: None,
            loaded_at: None,
            refresh_gen: 0,
            latency_ms: None,
            unyt: None,
            executor_settings: None,
            cli: CliSettings {
                executor_url: display_executor_url(&executor_url),
                ..CliSettings::default()
            },
            setting_selected: 0,
            mode: Mode::Normal,
            notice: None,
            busy: None,
            renderer: Box::new(NoRenderer),
        }
    }

    fn setting_rows(&self) -> Vec<SettingRow> {
        admin::setting_rows(&self.cli, self.executor_settings.as_ref())
    }

    fn selected_perspective(&self) -> Option<&PerspectiveHandle> {
        let visible = self.visible();
        visible
            .get(self.selected)
            .map(|index| &self.perspectives[*index])
    }

    fn stale(&self) -> bool {
        match self.loaded_at {
            None => true,
            Some(at) => at.elapsed() >= self.screen.interval(),
        }
    }

    fn refresh_request(&self) -> RefreshRequest {
        RefreshRequest {
            screen: self.screen,
            open_uuid: self.open_uuid.clone(),
            gen: self.refresh_gen,
        }
    }

    fn visible(&self) -> Vec<usize> {
        self.perspectives
            .iter()
            .enumerate()
            .filter(|(_, perspective)| {
                !self.neighbourhoods_only || perspective.neighbourhood.is_some()
            })
            .map(|(index, _)| index)
            .collect()
    }

    fn selected_perspective_uuid(&self) -> Option<String> {
        let visible = self.visible();
        visible
            .get(self.selected)
            .map(|index| self.perspectives[*index].uuid.clone())
    }

    /// Keep `uuid` selected in the filtered list. An unknown uuid leaves the
    /// index for [`Self::clamp_selection`] to bound.
    fn reselect_perspective(&mut self, uuid: Option<&str>) {
        let Some(uuid) = uuid else {
            return;
        };
        let visible = self.visible();
        if let Some(position) = visible
            .iter()
            .position(|index| self.perspectives[*index].uuid == uuid)
        {
            self.selected = position;
        }
    }

    fn clamp_selection(&mut self) {
        let visible = self.visible();
        if visible.is_empty() {
            self.selected = 0;
        } else if self.selected >= visible.len() {
            self.selected = visible.len() - 1;
        }
        if self.links.is_empty() {
            self.link_selected = 0;
        } else if self.link_selected >= self.links.len() {
            self.link_selected = self.links.len() - 1;
        }
        let rows = self.setting_rows().len();
        if self.setting_selected >= rows {
            self.setting_selected = rows.saturating_sub(1);
        }
    }
}

fn display_executor_url(url: &str) -> String {
    normalize_base_url(url)
}

/// Text rows for the status screen. The executor URL has no userinfo, query, or fragment.
pub(crate) fn status_lines(
    executor_url: &str,
    agent: Option<&AgentStatus>,
    runtime: Option<&RuntimeInfo>,
) -> Vec<String> {
    let mut lines = vec![format!("Executor: {}", display_executor_url(executor_url))];
    match agent {
        Some(agent) => {
            lines.push(format!("DID: {}", agent.did.as_deref().unwrap_or("<none>")));
            lines.push(format!("Initialized: {}", agent.is_initialized));
            lines.push(format!("Unlocked: {}", agent.is_unlocked));
            if let Some(error) = &agent.error {
                lines.push(format!("Agent error: {error}"));
            }
        }
        None => lines.push("Agent status: <not loaded>".to_string()),
    }
    match runtime {
        Some(runtime) => {
            lines.push(format!("Version: {}", runtime.ad4m_executor_version));
            lines.push(format!(
                "Commit: {}",
                runtime.ad4m_executor_commit.as_deref().unwrap_or("<none>")
            ));
        }
        None => lines.push("Runtime info: <not loaded>".to_string()),
    }
    lines
}

/// The status rows plus health, uptime, and network. The executor reports
/// no uptime and no network summary, so those rows say so instead of guessing.
fn node_lines(model: &Model) -> Vec<String> {
    let mut lines = status_lines(
        &model.executor_url,
        model.agent.as_ref(),
        model.runtime.as_ref(),
    );
    let health = match (&model.error, model.latency_ms, &model.agent) {
        (Some(error), _, _) => format!("failing: {error}"),
        (None, Some(ms), Some(_)) => format!("ok (agent and runtime answered in {ms} ms)"),
        _ => "checking…".to_string(),
    };
    lines.push(format!("Health: {health}"));
    lines.push("Uptime: unavailable (the executor does not report it)".to_string());
    lines.push(
        "Network: unavailable as a summary (raw: `ad4m runtime network-metrics`)".to_string(),
    );
    lines
}

/// Title line shared by every screen. The URL is the normalized executor address.
fn header_text(screen: Screen, executor_url: &str) -> String {
    format!("{}  {}", screen.title(), display_executor_url(executor_url))
}

/// One perspective row. A neighbourhood row includes its link language.
pub(crate) fn perspective_label(perspective: &PerspectiveHandle) -> String {
    let name = perspective
        .name
        .clone()
        .unwrap_or_else(|| "<unnamed>".to_string());
    let mut line = format!("{name}  {}", perspective.uuid);
    if let Some(neighbourhood) = &perspective.neighbourhood {
        line.push_str(&format!(
            "  neighbourhood {}",
            neighbourhood.data.link_language
        ));
    }
    if perspective.shared_url.is_some() {
        line.push_str("  shared");
    }
    line
}

/// One link row: source, predicate, target.
pub(crate) fn link_label(link: &LinkExpression) -> String {
    format!(
        "{}  {}  {}",
        link.data.source,
        link.data.predicate.as_deref().unwrap_or(""),
        link.data.target
    )
}

pub(crate) fn neighbourhood_count(perspectives: &[PerspectiveHandle]) -> usize {
    perspectives
        .iter()
        .filter(|perspective| perspective.neighbourhood.is_some())
        .count()
}

/// The links list is capped. A full page of 200 is not proof that more exist.
pub(crate) fn links_title(uuid: Option<&str>, shown: usize) -> String {
    let Some(uuid) = uuid else {
        return "no perspective open".to_string();
    };
    if shown >= LINK_LIMIT as usize {
        format!("perspective {uuid} — list capped at {LINK_LIMIT}")
    } else {
        format!("perspective {uuid} — at most {LINK_LIMIT} links")
    }
}

fn should_start_refresh(model: &Model, inflight: bool) -> bool {
    model.stale() && !inflight
}

fn invalidate(model: &mut Model) {
    model.refresh_gen = model.refresh_gen.wrapping_add(1);
    model.loaded_at = None;
}

pub(crate) fn key_quits(key: &KeyEvent) -> bool {
    key_quits_while(key, false)
}

/// While a form takes text, only Ctrl-C quits: `q` is a letter there.
pub(crate) fn key_quits_while(key: &KeyEvent, typing: bool) -> bool {
    match key.code {
        KeyCode::Char('q') => !typing,
        KeyCode::Char('c') if key.modifiers.contains(KeyModifiers::CONTROL) => true,
        _ => false,
    }
}

struct RefreshRequest {
    screen: Screen,
    open_uuid: Option<String>,
    gen: u64,
}

struct RefreshOutcome {
    gen: u64,
    error: Option<String>,
    agent: Option<AgentStatus>,
    wrote_agent: bool,
    runtime: Option<RuntimeInfo>,
    wrote_runtime: bool,
    perspectives: Option<Vec<PerspectiveHandle>>,
    links: Option<Vec<LinkExpression>>,
    latency_ms: Option<u128>,
    unyt: Option<UnytView>,
    executor_settings: Option<ExecutorSettings>,
}

impl RefreshOutcome {
    fn blank() -> Self {
        Self {
            gen: 0,
            error: None,
            agent: None,
            wrote_agent: false,
            runtime: None,
            wrote_runtime: false,
            perspectives: None,
            links: None,
            latency_ms: None,
            unyt: None,
            executor_settings: None,
        }
    }
}

fn apply_outcome(model: &mut Model, outcome: RefreshOutcome) {
    if outcome.gen != model.refresh_gen {
        return;
    }
    if outcome.wrote_agent {
        model.agent = outcome.agent;
    }
    if outcome.wrote_runtime {
        model.runtime = outcome.runtime;
    }
    if let Some(perspectives) = outcome.perspectives {
        let selected = model.selected_perspective_uuid();
        model.perspectives = perspectives;
        model.reselect_perspective(selected.as_deref());
    }
    if let Some(links) = outcome.links {
        model.links = links;
        model.links_loaded = true;
    }
    if outcome.latency_ms.is_some() {
        model.latency_ms = outcome.latency_ms;
    }
    if let Some(unyt) = outcome.unyt {
        model.unyt = Some(unyt);
    }
    if let Some(settings) = outcome.executor_settings {
        model.executor_settings = Some(settings);
    }
    model.error = outcome.error;
    model.loaded_at = Some(Instant::now());
    model.clamp_selection();
}

async fn fetch(client: &Ad4mClient, request: RefreshRequest) -> RefreshOutcome {
    let RefreshRequest {
        screen,
        open_uuid,
        gen,
    } = request;
    match screen {
        Screen::Status => fetch_status(client, gen).await,
        Screen::Perspectives => match client.perspectives.all().await {
            Ok(perspectives) => RefreshOutcome {
                gen,
                perspectives: Some(perspectives),
                ..RefreshOutcome::blank()
            },
            Err(error) => RefreshOutcome {
                gen,
                error: Some(error.to_string()),
                ..RefreshOutcome::blank()
            },
        },
        Screen::Links => fetch_links(client, open_uuid, gen).await,
        Screen::Unyt => RefreshOutcome {
            gen,
            unyt: Some(admin::fetch_unyt(client).await),
            ..RefreshOutcome::blank()
        },
        Screen::Settings => RefreshOutcome {
            gen,
            executor_settings: Some(admin::fetch_settings(client).await),
            ..RefreshOutcome::blank()
        },
    }
}

async fn fetch_status(client: &Ad4mClient, gen: u64) -> RefreshOutcome {
    // Both calls run together. A failed agent status still drops the runtime
    // value, matching the old `agent?` short-circuit: the previous rows stay.
    let started = Instant::now();
    let (agent, runtime) = tokio::join!(client.agent.status(), client.runtime.info());
    let latency_ms = Some(started.elapsed().as_millis());
    match agent {
        Err(error) => RefreshOutcome {
            gen,
            error: Some(error.to_string()),
            ..RefreshOutcome::blank()
        },
        Ok(agent) => match runtime {
            Err(error) => RefreshOutcome {
                gen,
                error: Some(error.to_string()),
                agent: Some(agent),
                wrote_agent: true,
                ..RefreshOutcome::blank()
            },
            Ok(runtime) => RefreshOutcome {
                gen,
                agent: Some(agent),
                wrote_agent: true,
                runtime: Some(runtime),
                wrote_runtime: true,
                latency_ms,
                ..RefreshOutcome::blank()
            },
        },
    }
}

async fn fetch_links(client: &Ad4mClient, open_uuid: Option<String>, gen: u64) -> RefreshOutcome {
    let Some(uuid) = open_uuid else {
        return RefreshOutcome {
            gen,
            links: Some(Vec::new()),
            ..RefreshOutcome::blank()
        };
    };
    match client
        .perspectives
        .query_links(uuid, None, None, None, None, None, Some(LINK_LIMIT))
        .await
    {
        Ok(links) => RefreshOutcome {
            gen,
            links: Some(links),
            ..RefreshOutcome::blank()
        },
        Err(error) => RefreshOutcome {
            gen,
            error: Some(error.to_string()),
            ..RefreshOutcome::blank()
        },
    }
}

enum DriveEvent {
    Quit,
    Key(KeyEvent),
    Refresh(Box<RefreshOutcome>),
    Tick,
}

type BoxedRefresh<'a> = Pin<Box<dyn Future<Output = RefreshOutcome> + Send + 'a>>;

/// Wait one input slice, or until `inflight` finishes.
///
/// `biased` polls the sleep first. When the slice has elapsed it does not poll
/// the refresh, so that future can go back into `inflight` unharmed. A quit
/// drops it. The key source runs only after the slice, never behind the RPC.
async fn refresh_or_quit<F, K>(
    inflight: &mut Option<F>,
    typing: bool,
    next_key: K,
) -> Result<DriveEvent>
where
    F: Future<Output = RefreshOutcome> + Unpin,
    K: FnMut() -> io::Result<Option<KeyEvent>>,
{
    refresh_or_quit_after(inflight, typing, next_key, tokio::time::sleep(INPUT_SLICE)).await
}

/// `sleep` is the input slice. Tests pass a ready future so they do not wait
/// on the real timer.
async fn refresh_or_quit_after<F, K, S>(
    inflight: &mut Option<F>,
    typing: bool,
    mut next_key: K,
    sleep: S,
) -> Result<DriveEvent>
where
    F: Future<Output = RefreshOutcome> + Unpin,
    K: FnMut() -> io::Result<Option<KeyEvent>>,
    S: Future<Output = ()>,
{
    let Some(mut pending) = inflight.take() else {
        sleep.await;
        return drive_key(next_key()?, typing);
    };

    tokio::pin!(sleep);
    tokio::select! {
        biased;
        _ = &mut sleep => {
            match next_key()? {
                Some(key) if key_quits_while(&key, typing) => Ok(DriveEvent::Quit),
                other => {
                    *inflight = Some(pending);
                    drive_key(other, typing)
                }
            }
        }
        outcome = &mut pending => Ok(DriveEvent::Refresh(Box::new(outcome))),
    }
}

fn drive_key(key: Option<KeyEvent>, typing: bool) -> Result<DriveEvent> {
    Ok(match key {
        Some(key) if key_quits_while(&key, typing) => DriveEvent::Quit,
        Some(key) => DriveEvent::Key(key),
        None => DriveEvent::Tick,
    })
}

fn poll_key() -> io::Result<Option<KeyEvent>> {
    if !event::poll(Duration::ZERO)? {
        return Ok(None);
    }
    match event::read()? {
        Event::Key(key) if key.kind == KeyEventKind::Press => Ok(Some(key)),
        _ => Ok(None),
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SetupStep {
    Raw,
    Alternate,
    Cursor,
}

/// Terminal modes this session has turned on. A flag is cleared only after
/// that step's restore succeeds, so `Drop` can retry a failed step.
#[derive(Default)]
struct ModeFlags {
    raw: bool,
    alternate: bool,
    cursor_hidden: bool,
}

impl ModeFlags {
    fn is_idle(&self) -> bool {
        !self.raw && !self.alternate && !self.cursor_hidden
    }

    fn restore(&mut self, ops: &mut dyn ModeOps) -> io::Result<()> {
        let mut first_error: Option<io::Error> = None;
        let mut note = |result: io::Result<()>| {
            if let Err(error) = result {
                if first_error.is_none() {
                    first_error = Some(error);
                }
            }
        };
        if self.cursor_hidden {
            match ops.show_cursor() {
                Ok(()) => self.cursor_hidden = false,
                Err(error) => note(Err(error)),
            }
        }
        if self.alternate {
            match ops.leave_alternate() {
                Ok(()) => self.alternate = false,
                Err(error) => note(Err(error)),
            }
        }
        if self.raw {
            match ops.disable_raw() {
                Ok(()) => self.raw = false,
                Err(error) => note(Err(error)),
            }
        }
        match first_error {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }
}

trait ModeOps {
    fn enable_raw(&mut self) -> io::Result<()>;
    fn disable_raw(&mut self) -> io::Result<()>;
    fn enter_alternate(&mut self) -> io::Result<()>;
    fn leave_alternate(&mut self) -> io::Result<()>;
    fn hide_cursor(&mut self) -> io::Result<()>;
    fn show_cursor(&mut self) -> io::Result<()>;
}

fn engage(flags: &mut ModeFlags, ops: &mut dyn ModeOps, step: SetupStep) -> io::Result<()> {
    match step {
        SetupStep::Raw => {
            ops.enable_raw()?;
            flags.raw = true;
        }
        SetupStep::Alternate => {
            ops.enter_alternate()?;
            flags.alternate = true;
        }
        SetupStep::Cursor => {
            ops.hide_cursor()?;
            flags.cursor_hidden = true;
        }
    }
    Ok(())
}

/// Modes turned on before the backend exists. The interface is keyboard-only,
/// so this does not enable mouse capture: crossterm's enable reports every
/// motion, and the input loop reads one event per slice.
const SCREEN_STEPS: &[SetupStep] = &[SetupStep::Raw, SetupStep::Alternate];

fn run_steps(flags: &mut ModeFlags, ops: &mut dyn ModeOps, steps: &[SetupStep]) -> io::Result<()> {
    for step in steps {
        engage(flags, ops, *step)?;
    }
    Ok(())
}

struct LiveOps<'a> {
    terminal: &'a mut Option<Terminal<CrosstermBackend<Stdout>>>,
}

impl LiveOps<'_> {
    fn run(&mut self, command: impl crossterm::Command + Copy) -> io::Result<()> {
        if let Some(terminal) = self.terminal.as_mut() {
            execute!(terminal.backend_mut(), command)
        } else {
            execute!(io::stdout(), command)
        }
    }
}

impl ModeOps for LiveOps<'_> {
    fn enable_raw(&mut self) -> io::Result<()> {
        enable_raw_mode()
    }

    fn disable_raw(&mut self) -> io::Result<()> {
        disable_raw_mode()
    }

    fn enter_alternate(&mut self) -> io::Result<()> {
        self.run(EnterAlternateScreen)
    }

    fn leave_alternate(&mut self) -> io::Result<()> {
        self.run(LeaveAlternateScreen)
    }

    fn hide_cursor(&mut self) -> io::Result<()> {
        if let Some(terminal) = self.terminal.as_mut() {
            return terminal.hide_cursor();
        }
        self.run(Hide)
    }

    fn show_cursor(&mut self) -> io::Result<()> {
        if let Some(terminal) = self.terminal.as_mut() {
            return terminal.show_cursor();
        }
        self.run(Show)
    }
}

struct TerminalSession {
    terminal: Option<Terminal<CrosstermBackend<Stdout>>>,
    flags: ModeFlags,
}

impl TerminalSession {
    /// The session exists before raw mode is enabled, so a later setup error
    /// still has a guard to restore from.
    fn enter() -> Result<Self> {
        let mut session = Self {
            terminal: None,
            flags: ModeFlags::default(),
        };
        if let Err(error) = session.setup() {
            let _ = session.restore();
            return Err(error.into());
        }
        Ok(session)
    }

    fn setup(&mut self) -> io::Result<()> {
        self.open_terminal(std::io::IsTerminal::is_terminal(&std::io::stdout()))
    }

    /// `stdout_is_terminal` is checked before any mode change. A redirected
    /// `ad4m tui > out.txt` would otherwise enter raw mode on the controlling
    /// terminal and write every frame into the file.
    fn open_terminal(&mut self, stdout_is_terminal: bool) -> io::Result<()> {
        if !stdout_is_terminal {
            return Err(io::Error::other(
                "ad4m tui needs a terminal; stdout is redirected",
            ));
        }
        let TerminalSession { terminal, flags } = self;
        let opened = (|| {
            {
                let mut ops = LiveOps { terminal };
                run_steps(flags, &mut ops, SCREEN_STEPS)?;
            }
            *terminal = Some(Terminal::new(CrosstermBackend::new(io::stdout()))?);
            let mut ops = LiveOps { terminal };
            run_steps(flags, &mut ops, &[SetupStep::Cursor])?;
            Ok(())
        })();
        if let Err(error) = opened {
            let _ = flags.restore(&mut LiveOps { terminal });
            return Err(error);
        }
        Ok(())
    }

    fn restore(&mut self) -> Result<()> {
        let TerminalSession { terminal, flags } = self;
        flags
            .restore(&mut LiveOps { terminal })
            .map_err(anyhow::Error::from)
    }
}

impl Drop for TerminalSession {
    fn drop(&mut self) {
        let _ = self.restore();
    }
}

pub async fn run(client: Ad4mClient, executor_url: String, cli: CliSettings) -> Result<()> {
    let client = Arc::new(client);
    // Dropped after the session, so a line during shutdown is on stderr again.
    let _quiet = quiet_socket_diagnostics(&client);
    let mut session = TerminalSession::enter()?;
    let mut model = Model::new(executor_url.clone());
    model.cli = cli;
    let outcome = drive(client.clone(), executor_url, &mut session, &mut model).await;
    let restored = session.restore();
    finish_session(outcome, restored)
}

/// Holds the socket's diagnostic lines off stderr while the terminal is owned
/// by the TUI. Ordinary CLI commands do not install a sink.
struct QuietSocket<'a> {
    ws: &'a WsRpcClient,
}

impl Drop for QuietSocket<'_> {
    fn drop(&mut self) {
        self.ws.reset_diagnostic_sink();
    }
}

fn quiet_socket_diagnostics(client: &Ad4mClient) -> QuietSocket<'_> {
    client.ws().set_diagnostic_sink(|_| {});
    QuietSocket { ws: client.ws() }
}

/// A failed draw and a failed restore both stay in the error. A normal exit
/// that only fails to restore still returns that restore error.
fn finish_session(ui: Result<()>, restore: Result<()>) -> Result<()> {
    match (ui, restore) {
        (Ok(()), Ok(())) => Ok(()),
        (Ok(()), Err(restore)) => Err(restore),
        (Err(ui), Ok(())) => Err(ui),
        (Err(ui), Err(restore)) => Err(anyhow::anyhow!(
            "{ui:#}; also failed to restore the terminal: {restore:#}"
        )),
    }
}

async fn drive(
    client: Arc<Ad4mClient>,
    executor_url: String,
    session: &mut TerminalSession,
    model: &mut Model,
) -> Result<()> {
    let (results_tx, mut results) = tokio::sync::mpsc::unbounded_channel::<ActionResult>();
    let mut inflight: Option<BoxedRefresh<'_>> = None;
    loop {
        if should_start_refresh(model, inflight.is_some()) {
            let request = model.refresh_request();
            inflight = Some(Box::pin(fetch(&client, request)));
        }
        let terminal = session
            .terminal
            .as_mut()
            .context("tui terminal is not open")?;
        terminal.draw(|frame| draw(frame, model))?;
        let typing = model.mode.typing();
        match refresh_or_quit(&mut inflight, typing, poll_key).await? {
            DriveEvent::Quit => return Ok(()),
            DriveEvent::Refresh(outcome) => apply_outcome(model, *outcome),
            DriveEvent::Key(key) => {
                if let Some(action) = on_key(model, &mut inflight, &key) {
                    start_action(model, &client, &executor_url, &results_tx, action);
                }
            }
            DriveEvent::Tick => {}
        }
        if let Ok(result) = results.try_recv() {
            if let Some(action) = apply_action_result(model, result) {
                start_action(model, &client, &executor_url, &results_tx, action);
            }
        }
    }
}

fn start_action(
    model: &mut Model,
    client: &Arc<Ad4mClient>,
    executor_url: &str,
    results: &tokio::sync::mpsc::UnboundedSender<ActionResult>,
    action: Action,
) {
    if let Some(busy) = model.busy {
        model.notice = Some(format!("still {busy}; wait for it to finish"));
        return;
    }
    model.busy = Some(action.label());
    model.notice = None;
    model.progress = None;
    let (client, url, results) = (client.clone(), executor_url.to_string(), results.clone());
    tokio::spawn(async move {
        let _ = results.send(admin::run_action(client, url, action, results.clone()).await);
    });
}

/// Show a write's result. Returns a follow-up write, if any (none today:
/// the terms step asks the user first).
fn apply_action_result(model: &mut Model, result: ActionResult) -> Option<Action> {
    if let ActionResult::Progress(message) = result {
        model.progress = Some(message);
        return None;
    }
    model.busy = None;
    model.progress = None;
    model.action_error = None;
    match result {
        ActionResult::Progress(_) => unreachable!(),
        ActionResult::Done(message) => {
            model.error = None;
            model.notice = Some(message);
            invalidate(model);
        }
        ActionResult::Failed(error) => model.action_error = Some(error),
        ActionResult::Terms {
            email,
            password,
            terms,
        } => {
            model.mode = Mode::Confirm(Confirm::new(Action::UnytRegister {
                email,
                password,
                terms,
            }));
        }
    }
    None
}

/// Apply `key`. A key that asks for a new load drops `inflight`, so the next
/// loop can start that load. Move keys leave the pending refresh alone.
fn on_key<T>(model: &mut Model, inflight: &mut Option<T>, key: &KeyEvent) -> Option<Action> {
    let generation = model.refresh_gen;
    let action = handle_key(model, key);
    if model.refresh_gen != generation {
        *inflight = None;
    }
    action
}

fn select_screen(model: &mut Model, screen: Screen) {
    if model.screen != screen {
        model.screen = screen;
        model.error = None;
        invalidate(model);
    }
}

/// Apply a key. Returns a write to start, if the key asked for one.
fn handle_key(model: &mut Model, key: &KeyEvent) -> Option<Action> {
    if key.code == KeyCode::Esc {
        model.action_error = None;
    }
    // Reject submission before modal_key can consume or discard entered values.
    if model.busy.is_some()
        && matches!(
            (&model.mode, key.code),
            (Mode::Form(_), KeyCode::Enter) | (Mode::Confirm(_), KeyCode::Char('y' | 'Y'))
        )
    {
        model.notice = Some("A write is running; wait before submitting.".to_string());
        return None;
    }
    // Navigation remains available; writes and form/confirmation opening do not.
    if model.busy.is_some()
        && matches!(model.mode, Mode::Normal)
        && matches!(
            (model.screen, key.code),
            (
                Screen::Unyt,
                KeyCode::Char('s' | 'l' | 'v' | 'e' | 'j' | 'J' | 'R')
            ) | (Screen::Settings, KeyCode::Char('a' | 'd'))
                | (Screen::Perspectives, KeyCode::Char('D'))
        )
    {
        model.notice = Some("A write is running; wait before opening another form.".to_string());
        return None;
    }
    if !matches!(model.mode, Mode::Normal) {
        return match admin::modal_key(&mut model.mode, key) {
            ModalOutcome::Stay => None,
            ModalOutcome::Close => {
                model.mode = Mode::Normal;
                None
            }
            ModalOutcome::Error(error) => {
                model.error = Some(error);
                None
            }
            ModalOutcome::Run(action) => {
                model.mode = Mode::Normal;
                Some(action)
            }
        };
    }
    let form = |kind| Mode::Form(Form::new(kind));
    match (model.screen, key.code) {
        (_, KeyCode::Char('1')) => select_screen(model, Screen::Status),
        (_, KeyCode::Char('2')) => select_screen(model, Screen::Unyt),
        (_, KeyCode::Char('3')) => select_screen(model, Screen::Perspectives),
        (_, KeyCode::Char('4')) => select_screen(model, Screen::Links),
        (_, KeyCode::Char('5')) => select_screen(model, Screen::Settings),
        (_, KeyCode::Tab) => {
            let next = model.screen.next();
            select_screen(model, next);
        }
        (_, KeyCode::Char('?')) => model.mode = Mode::Help,
        (_, KeyCode::Char('r')) => invalidate(model),
        (Screen::Perspectives, KeyCode::Char('n')) => {
            model.neighbourhoods_only = !model.neighbourhoods_only;
            model.selected = 0;
            model.clamp_selection();
        }
        (Screen::Perspectives, KeyCode::Enter) => open_selected(model),
        (Screen::Perspectives, KeyCode::Char('D')) => {
            if let Some(p) = model.selected_perspective() {
                let uuid = p.uuid.clone();
                model.mode = Mode::Confirm(Confirm::new(Action::RemovePerspective { uuid }));
            }
        }
        (Screen::Links, KeyCode::Esc) => select_screen(model, Screen::Perspectives),
        (Screen::Unyt, KeyCode::Char('s')) => model.mode = form(FormKind::UnytSignup),
        (Screen::Unyt, KeyCode::Char('l')) => model.mode = form(FormKind::UnytLogin),
        (Screen::Unyt, KeyCode::Char('v')) => model.mode = form(FormKind::UnytVerify),
        (Screen::Unyt, KeyCode::Char('e')) => return Some(Action::UnytResend),
        (Screen::Unyt, KeyCode::Char('j')) => {
            model.mode = Mode::Confirm(Confirm::new(Action::UnytJoin { replace: false }))
        }
        (Screen::Unyt, KeyCode::Char('J')) => {
            model.mode = Mode::Confirm(Confirm::new(Action::UnytJoin { replace: true }))
        }
        (Screen::Unyt, KeyCode::Char('R')) => {
            model.mode = Mode::Confirm(Confirm::new(Action::UnytReset))
        }
        (Screen::Settings, KeyCode::Char('a')) => {
            let rows = model.setting_rows();
            let kind = rows.get(model.setting_selected).and_then(SettingRow::kind);
            match kind {
                Some(kind) => model.mode = form(FormKind::AddSetting(kind)),
                None => {
                    model.error = Some("select an executor list to add to".to_string());
                }
            }
        }
        (Screen::Settings, KeyCode::Char('d')) => {
            let rows = model.setting_rows();
            match rows.get(model.setting_selected) {
                Some(SettingRow::ListEntry { kind, value }) => {
                    model.mode = Mode::Confirm(Confirm::new(Action::RemoveSetting {
                        kind: *kind,
                        value: value.clone(),
                    }));
                }
                _ => model.error = Some("select a list entry to remove".to_string()),
            }
        }
        (_, KeyCode::Up | KeyCode::Char('k')) => move_selection(model, -1),
        (_, KeyCode::Down | KeyCode::Char('j')) => move_selection(model, 1),
        _ => {}
    }
    None
}

fn move_selection(model: &mut Model, delta: isize) {
    match model.screen {
        Screen::Perspectives => {
            let len = model.visible().len();
            model.selected = step(model.selected, len, delta);
        }
        Screen::Links => {
            model.link_selected = step(model.link_selected, model.links.len(), delta);
        }
        Screen::Settings => {
            let len = model.setting_rows().len();
            model.setting_selected = step(model.setting_selected, len, delta);
        }
        Screen::Status | Screen::Unyt => {}
    }
}

fn step(index: usize, len: usize, delta: isize) -> usize {
    if len == 0 {
        return 0;
    }
    let last = len - 1;
    if delta < 0 {
        index.saturating_sub(1)
    } else if index >= last {
        last
    } else {
        index + 1
    }
}

fn open_selected(model: &mut Model) {
    let visible = model.visible();
    let Some(index) = visible.get(model.selected).copied() else {
        return;
    };
    model.open_uuid = Some(model.perspectives[index].uuid.clone());
    model.links.clear();
    model.links_loaded = false;
    model.link_selected = 0;
    select_screen(model, Screen::Links);
}

/// The one-line key hint for the open screen. `?` lists them all.
fn key_hint(screen: Screen) -> &'static str {
    match screen {
        Screen::Status => "1-5/tab screens  r refresh  ? help  q quit",
        Screen::Unyt => {
            "s signup  l login  v verify  e resend  j join  J replace  R reset  ? help  q quit"
        }
        Screen::Perspectives => {
            "j/k move  enter links  n neighbourhoods  D remove  r refresh  ? help  q quit"
        }
        Screen::Links => "j/k move  esc back  r refresh  ? help  q quit",
        Screen::Settings => "j/k move  a add  d remove  r refresh  ? help  q quit",
    }
}

fn status_bar(model: &Model) -> (String, Style) {
    if let Some(error) = model.action_error.as_ref().or(model.error.as_ref()) {
        (error.clone(), Style::default().fg(Color::Red))
    } else if let Some(busy) = model.busy {
        (
            model
                .notice
                .clone()
                .or_else(|| model.progress.clone())
                .unwrap_or_else(|| format!("Working: {busy}…")),
            Style::default().fg(Color::Yellow),
        )
    } else if let Some(notice) = &model.notice {
        (notice.clone(), Style::default().fg(Color::Green))
    } else {
        (String::new(), Style::default())
    }
}

fn draw(frame: &mut Frame, model: &Model) {
    let chunks = Layout::default()
        .direction(Direction::Vertical)
        .margin(1)
        .constraints([
            Constraint::Length(3),
            Constraint::Min(0),
            Constraint::Length(3),
            Constraint::Length(3),
        ])
        .split(frame.size());

    let header = header_text(model.screen, &model.executor_url);
    let title = Paragraph::new(Line::from(vec![Span::styled(
        header,
        Style::default()
            .fg(Color::Cyan)
            .add_modifier(Modifier::BOLD),
    )]))
    .block(
        Block::default()
            .borders(Borders::ALL)
            .title(tabs_title(model.screen)),
    );
    frame.render_widget(title, chunks[0]);

    match model.screen {
        Screen::Status => draw_lines(frame, node_lines(model), chunks[1]),
        Screen::Unyt => draw_lines(frame, admin::unyt_lines(model.unyt.as_ref()), chunks[1]),
        Screen::Perspectives => draw_perspectives(frame, model, chunks[1]),
        Screen::Links => draw_links(frame, model, chunks[1]),
        Screen::Settings => draw_settings(frame, model, chunks[1]),
    }

    let (text, style) = status_bar(model);
    let status = Paragraph::new(text)
        .style(style)
        .block(Block::default().borders(Borders::ALL).title("Status"));
    frame.render_widget(status, chunks[2]);

    let help = Paragraph::new(key_hint(model.screen))
        .block(Block::default().borders(Borders::ALL).title("Keys"));
    frame.render_widget(help, chunks[3]);

    draw_modal(frame, model);
}

fn tabs_title(screen: Screen) -> String {
    let tabs = [
        (Screen::Status, "1 Node"),
        (Screen::Unyt, "2 Unyt"),
        (Screen::Perspectives, "3 Perspectives"),
        (Screen::Links, "4 Links"),
        (Screen::Settings, "5 Settings"),
    ];
    let parts: Vec<String> = tabs
        .iter()
        .map(|(s, name)| {
            if *s == screen {
                format!("[{name}]")
            } else {
                name.to_string()
            }
        })
        .collect();
    format!("ad4m tui  {}", parts.join(" "))
}

fn draw_lines(frame: &mut Frame, lines: Vec<String>, area: Rect) {
    let text: Vec<Line> = lines.into_iter().map(Line::from).collect();
    let paragraph = Paragraph::new(text).block(Block::default().borders(Borders::ALL));
    frame.render_widget(paragraph, area);
}

fn centered(area: Rect, width: u16, height: u16) -> Rect {
    let width = width.min(area.width);
    let height = height.min(area.height);
    Rect {
        x: area.x + (area.width - width) / 2,
        y: area.y + (area.height - height) / 2,
        width,
        height,
    }
}

/// Hard-wrap by terminal columns, including wide Unicode. Rendering these rows
/// without a second wrapping pass makes the scroll extent match visible content.
fn wrapped_rows(lines: &[String], width: u16) -> Vec<String> {
    use unicode_width::UnicodeWidthChar;
    let width = usize::from(width.max(1));
    let mut rows = Vec::new();
    for line in lines {
        let mut row = String::new();
        let mut columns = 0;
        for c in line.chars() {
            let n = c.width().unwrap_or(0);
            if columns + n > width && !row.is_empty() {
                rows.push(std::mem::take(&mut row));
                columns = 0;
            }
            row.push(c);
            columns += n;
        }
        rows.push(row);
    }
    rows
}

fn draw_modal(frame: &mut Frame, model: &Model) {
    let (title, lines, color) = match &model.mode {
        Mode::Normal => return,
        Mode::Help => (
            "Keys (Esc closes)".to_string(),
            admin::HELP.iter().map(|l| l.to_string()).collect(),
            Color::Cyan,
        ),
        Mode::Form(form) => (form.title.clone(), form.lines(), Color::Cyan),
        Mode::Confirm(confirm) => (confirm.title.clone(), confirm.body.clone(), Color::Yellow),
    };
    let width = 76.min(frame.size().width);
    let rows = wrapped_rows(&lines, width.saturating_sub(2));
    let footer = u16::from(matches!(model.mode, Mode::Confirm(_)));
    let height =
        (rows.len().min(u16::MAX as usize - 3) as u16 + 2 + footer).min(frame.size().height);
    let area = centered(frame.size(), width, height);
    frame.render_widget(Clear, area);
    let block = Block::default()
        .borders(Borders::ALL)
        .title(title)
        .border_style(Style::default().fg(color));
    let inner = block.inner(area);
    frame.render_widget(block, area);
    let mut content = inner;
    content.height = content.height.saturating_sub(footer);
    let mut offset = 0;
    if let Mode::Confirm(confirm) = &model.mode {
        let max = rows.len().saturating_sub(usize::from(content.height));
        confirm.max_scroll.set(max);
        confirm.page_rows.set(usize::from(content.height).max(1));
        offset = confirm.scroll.get().min(max);
        confirm.scroll.set(offset);
        if content.height > 0 && offset == max {
            confirm.read_to_end.set(true);
        }
        let hint = if confirm.read_to_end.get() {
            "y yes  n/Esc no  j/k/PgUp/PgDn scroll"
        } else {
            "Scroll to end: j/k/PgUp/PgDn; n/Esc no"
        };
        if inner.height > 0 {
            frame.render_widget(
                Paragraph::new(hint),
                Rect {
                    y: inner.y + inner.height - 1,
                    height: 1,
                    ..inner
                },
            );
        }
    }
    let text: Vec<Line> = rows
        .into_iter()
        .skip(offset)
        .take(usize::from(content.height))
        .map(Line::from)
        .collect();
    frame.render_widget(Paragraph::new(text), content);
}

fn draw_perspectives(frame: &mut Frame, model: &Model, area: Rect) {
    let halves = Layout::default()
        .direction(Direction::Horizontal)
        .constraints([Constraint::Percentage(55), Constraint::Percentage(45)])
        .split(area);
    let visible = model.visible();
    let (total, neighbourhoods) = (
        model.perspectives.len(),
        neighbourhood_count(&model.perspectives),
    );
    let filter = if model.neighbourhoods_only {
        "neighbourhoods only"
    } else {
        "all"
    };
    let items: Vec<ListItem> = visible
        .iter()
        .map(|index| ListItem::new(perspective_label(&model.perspectives[*index])))
        .collect();
    let list = List::new(items)
        .block(Block::default().borders(Borders::ALL).title(format!(
            "{total} perspectives, {neighbourhoods} neighbourhoods, {filter}"
        )))
        .highlight_style(highlight())
        .highlight_symbol("> ");
    let mut state = ListState::default();
    if !visible.is_empty() {
        state.select(Some(model.selected));
    }
    frame.render_stateful_widget(list, halves[0], &mut state);

    let detail = match model.selected_perspective() {
        Some(p) => admin::perspective_detail(p, model.renderer.as_ref()),
        None => vec!["No perspective selected.".to_string()],
    };
    let text: Vec<Line> = detail.into_iter().map(Line::from).collect();
    let paragraph = Paragraph::new(text)
        .wrap(Wrap { trim: false })
        .block(Block::default().borders(Borders::ALL).title("Metadata"));
    frame.render_widget(paragraph, halves[1]);
}

fn highlight() -> Style {
    Style::default()
        .bg(Color::Cyan)
        .fg(Color::Black)
        .add_modifier(Modifier::BOLD)
}

fn draw_settings(frame: &mut Frame, model: &Model, area: Rect) {
    let rows = model.setting_rows();
    let items: Vec<ListItem> = rows.iter().map(|r| ListItem::new(r.label())).collect();
    let list = List::new(items)
        .block(Block::default().borders(Borders::ALL))
        .highlight_style(highlight())
        .highlight_symbol("> ");
    let mut state = ListState::default();
    if !rows.is_empty() {
        state.select(Some(model.setting_selected));
    }
    frame.render_stateful_widget(list, area, &mut state);
}

fn link_rows(model: &Model) -> Vec<String> {
    if model.open_uuid.is_none() {
        return vec!["Open a perspective from the perspectives screen.".to_string()];
    }
    if !model.links_loaded {
        return vec![if model.error.is_some() {
            "Links unavailable.".to_string()
        } else {
            "Loading...".to_string()
        }];
    }
    if model.links.is_empty() {
        return vec!["No links.".to_string()];
    }
    model.links.iter().map(link_label).collect()
}

fn draw_links(frame: &mut Frame, model: &Model, area: Rect) {
    let title = links_title(model.open_uuid.as_deref(), model.links.len());
    let items: Vec<ListItem> = link_rows(model).into_iter().map(ListItem::new).collect();
    let list = List::new(items)
        .block(Block::default().borders(Borders::ALL).title(title))
        .highlight_style(highlight())
        .highlight_symbol("> ");
    let mut state = ListState::default();
    if model.open_uuid.is_some() && !model.links.is_empty() {
        state.select(Some(model.link_selected));
    }
    frame.render_stateful_widget(list, area, &mut state);
}

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_client::types::{
        ExpressionProof, Link, Neighbourhood, NeighbourhoodExpression, Perspective,
    };

    fn proof() -> ExpressionProof {
        ExpressionProof {
            invalid: None,
            key: None,
            signature: None,
            valid: None,
        }
    }

    fn perspective(name: Option<&str>, uuid: &str, neighbourhood: bool) -> PerspectiveHandle {
        PerspectiveHandle {
            name: name.map(str::to_string),
            neighbourhood: neighbourhood.then(|| NeighbourhoodExpression {
                author: "did:test".to_string(),
                data: Neighbourhood {
                    link_language: "lang://social".to_string(),
                    meta: Perspective { links: vec![] },
                },
                proof: proof(),
                timestamp: "2026-11-18T00:00:00Z".to_string(),
            }),
            shared_url: None,
            uuid: uuid.to_string(),
            state: None,
        }
    }

    fn agent_status() -> AgentStatus {
        AgentStatus {
            did: Some("did:key:abc".to_string()),
            did_document: None,
            error: None,
            is_initialized: true,
            is_unlocked: false,
        }
    }

    fn runtime_info() -> RuntimeInfo {
        RuntimeInfo {
            ad4m_executor_version: "0.13.1".to_string(),
            ad4m_executor_commit: Some("abcdef".to_string()),
            is_initialized: true,
            is_unlocked: false,
            universe: ad4m_client::types::UniverseDescriptor {
                name: "development".to_string(),
                seed_hash: "sha256:test".to_string(),
                ..Default::default()
            },
        }
    }

    fn test_key(code: KeyCode) -> KeyEvent {
        KeyEvent::new(code, KeyModifiers::NONE)
    }

    fn rendered(model: &Model, width: u16, height: u16) -> String {
        let backend = ratatui::backend::TestBackend::new(width, height);
        let mut terminal = ratatui::Terminal::new(backend).unwrap();
        terminal.draw(|frame| draw(frame, model)).unwrap();
        terminal
            .backend()
            .buffer()
            .content
            .chunks(usize::from(width))
            .map(|row| {
                row.iter()
                    .map(|cell| cell.symbol())
                    .collect::<String>()
                    .trim_end()
                    .to_string()
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    fn assert_terminal_snapshot(name: &str, actual: &str) {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/snapshots")
            .join(name);
        if std::env::var_os("UPDATE_TUI_SNAPSHOTS").is_some() {
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, actual).unwrap();
        }
        assert_eq!(
            std::fs::read_to_string(&path).unwrap(),
            actual,
            "terminal snapshot {}",
            path.display()
        );
    }

    #[test]
    fn write_error_survives_refresh_and_navigation_until_dismissed_or_replaced() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        apply_action_result(&mut model, ActionResult::Failed("write rejected".into()));
        apply_outcome(&mut model, RefreshOutcome::blank());
        on_key(&mut model, &mut Some(()), &test_key(KeyCode::Char('2')));
        assert_eq!(model.action_error.as_deref(), Some("write rejected"));
        assert!(rendered(&model, 100, 32).contains("write rejected"));
        handle_key(&mut model, &test_key(KeyCode::Esc));
        assert!(model.action_error.is_none());
        apply_action_result(&mut model, ActionResult::Failed("again".into()));
        apply_action_result(&mut model, ActionResult::Done("saved".into()));
        assert!(model.action_error.is_none());
    }

    #[test]
    fn terms_loading_blocks_new_forms_without_discarding_existing_form() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.screen = Screen::Unyt;
        model.busy = Some("loading terms");
        for c in ['s', 'l', 'v', 'j', 'J', 'R'] {
            handle_key(&mut model, &test_key(KeyCode::Char(c)));
            assert!(matches!(model.mode, Mode::Normal));
        }
        assert!(rendered(&model, 100, 32).contains("wait before opening another form"));
        let mut form = Form::new(FormKind::UnytLogin);
        form.fields[0].value = "alice@example.org".into();
        form.fields[1].value = "password123".into();
        form.focus = 1;
        model.mode = Mode::Form(form);
        assert!(handle_key(&mut model, &test_key(KeyCode::Enter)).is_none());
        let Mode::Form(form) = &model.mode else {
            panic!("lost form")
        };
        assert_eq!(form.fields[0].value, "alice@example.org");
        assert_eq!(form.fields[1].value, "password123");
        assert!(rendered(&model, 100, 32).contains("alice@example.org"));
    }

    #[test]
    fn recovery_path_is_visible_in_the_status_bar() {
        let mut model = Model::new("http://127.0.0.1:1".into());
        let path = "/home/data/.config/ad4m/unyt-recovery/recovered-provision-1797266700-0.json";
        apply_action_result(
            &mut model,
            ActionResult::Failed(format!(
                "Saved provision: {path}. Run join --provision-file"
            )),
        );
        assert!(rendered(&model, 100, 32).contains(path));
    }

    #[test]
    fn progress_updates_status_without_freeing_write_slot() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.busy = Some("joining");
        apply_action_result(
            &mut model,
            ActionResult::Progress("Fetching provision".into()),
        );
        assert_eq!(model.busy, Some("joining"));
        assert!(rendered(&model, 100, 32).contains("Fetching provision"));
    }

    #[test]
    fn terms_wrap_scroll_and_gate_acceptance_at_100_by_32() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        let text = format!(
            "{}\n{}\nFINAL TERM",
            "x".repeat(300),
            "A term.\n".repeat(45)
        );
        model.mode = Mode::Confirm(Confirm::new(Action::UnytRegister {
            email: "alice@example.org".into(),
            password: "password123".into(),
            terms: crate::unyt::BetaTerms {
                version: "v1".into(),
                text,
            },
        }));
        let first = rendered(&model, 100, 32);
        assert_terminal_snapshot("beta-terms-top.txt", &first);
        assert!(first.contains("Scroll to end"));
        assert!(!first.contains("FINAL TERM"));
        assert!(handle_key(&mut model, &test_key(KeyCode::Char('y'))).is_none());
        for _ in 0..10 {
            handle_key(&mut model, &test_key(KeyCode::PageDown));
            rendered(&model, 100, 32);
        }
        let last = rendered(&model, 100, 32);
        assert_terminal_snapshot("beta-terms-end.txt", &last);
        assert!(last.contains("FINAL TERM"));
        assert!(last.contains("y yes"));
        handle_key(&mut model, &test_key(KeyCode::PageUp));
        let Mode::Confirm(confirm) = &model.mode else {
            panic!("lost terms")
        };
        assert!(confirm.scroll.get() < confirm.max_scroll.get());
        assert!(matches!(
            handle_key(&mut model, &test_key(KeyCode::Char('y'))),
            Some(Action::UnytRegister { .. })
        ));
    }

    #[test]
    fn short_terms_are_accepted_only_after_they_are_rendered() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.mode = Mode::Confirm(Confirm::new(Action::UnytRegister {
            email: "a@b.c".into(),
            password: "password123".into(),
            terms: crate::unyt::BetaTerms {
                version: "v1".into(),
                text: "Short terms".into(),
            },
        }));
        assert!(handle_key(&mut model, &test_key(KeyCode::Char('y'))).is_none());
        assert!(rendered(&model, 100, 32).contains("Short terms"));
        assert!(matches!(
            handle_key(&mut model, &test_key(KeyCode::Char('y'))),
            Some(Action::UnytRegister { .. })
        ));
        assert_eq!(wrapped_rows(&["界界界".into()], 4), vec!["界界", "界"]);
    }

    #[test]
    fn status_lines_include_the_url_the_lock_and_the_version() {
        let lines = status_lines(
            "http://127.0.0.1:12000",
            Some(&agent_status()),
            Some(&runtime_info()),
        );
        let text = lines.join("\n");
        assert!(text.contains("http://127.0.0.1:12000"));
        assert!(text.contains("Unlocked: false"));
        assert!(text.contains("Version: 0.13.1"));
        assert!(text.contains("Commit: abcdef"));
    }

    #[test]
    fn header_and_status_strip_userinfo_query_and_fragment() {
        let raw = "http://alice:password@NODE.example/api?token=secret#frag";
        let model = Model::new(raw.to_string());
        assert_eq!(model.executor_url, "http://node.example/api");
        let text = status_lines(raw, None, None).join("\n");
        let header = header_text(Screen::Status, raw);
        for shown in [&model.executor_url, &text, &header] {
            assert!(shown.contains("http://node.example/api"), "{shown}");
            assert!(!shown.contains("password"), "{shown}");
            assert!(!shown.contains("alice"), "{shown}");
            assert!(!shown.contains("secret"), "{shown}");
            assert!(!shown.contains("token="), "{shown}");
        }
        assert!(header.starts_with("Node status  "));
    }

    #[test]
    fn destructive_keys_open_a_confirmation_first() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.screen = Screen::Unyt;
        let key = |c| KeyEvent::new(KeyCode::Char(c), KeyModifiers::NONE);
        assert!(handle_key(&mut model, &key('R')).is_none());
        assert!(matches!(model.mode, Mode::Confirm(_)));
        assert!(handle_key(&mut model, &key('n')).is_none());
        assert!(matches!(model.mode, Mode::Normal));
        handle_key(&mut model, &key('R'));
        assert!(matches!(
            handle_key(&mut model, &key('y')),
            Some(Action::UnytReset)
        ));
        assert!(matches!(model.mode, Mode::Normal));
    }

    #[test]
    fn q_is_a_letter_in_a_form_and_ctrl_c_still_quits() {
        let q = KeyEvent::new(KeyCode::Char('q'), KeyModifiers::NONE);
        let ctrl_c = KeyEvent::new(KeyCode::Char('c'), KeyModifiers::CONTROL);
        assert!(!key_quits_while(&q, true));
        assert!(key_quits_while(&ctrl_c, true));
        assert!(key_quits(&q));
    }

    #[test]
    fn a_failed_write_shows_inline_and_frees_the_slot() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.busy = Some("joining HoloFuel");
        apply_action_result(&mut model, ActionResult::Failed("not loopback".to_string()));
        assert!(model.busy.is_none());
        assert_eq!(model.action_error.as_deref(), Some("not loopback"));
    }

    #[test]
    fn links_title_shows_the_cap() {
        assert_eq!(links_title(None, 0), "no perspective open");
        assert_eq!(
            links_title(Some("p1"), 0),
            "perspective p1 — at most 200 links"
        );
        assert_eq!(
            links_title(Some("p1"), 199),
            "perspective p1 — at most 200 links"
        );
        assert_eq!(
            links_title(Some("p1"), 200),
            "perspective p1 — list capped at 200"
        );
    }

    #[test]
    fn perspective_label_names_a_neighbourhood_by_its_link_language() {
        let local = perspective(None, "local-1", false);
        assert_eq!(perspective_label(&local), "<unnamed>  local-1");
        let shared = perspective(Some("Town"), "nh-1", true);
        assert_eq!(
            perspective_label(&shared),
            "Town  nh-1  neighbourhood lang://social"
        );
        assert_eq!(neighbourhood_count(&[local, shared]), 1);
    }

    #[test]
    fn link_label_keeps_source_predicate_and_target() {
        let link = LinkExpression {
            author: "did:test".to_string(),
            data: Link {
                predicate: Some("ad4m://knows".to_string()),
                source: "did:a".to_string(),
                target: "did:b".to_string(),
            },
            proof: proof(),
            timestamp: "2026-11-18T00:00:00Z".to_string(),
            status: None,
        };
        assert_eq!(link_label(&link), "did:a  ad4m://knows  did:b");
    }

    #[test]
    fn no_links_is_shown_only_after_a_successful_empty_response() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.screen = Screen::Links;
        model.open_uuid = Some("p1".to_string());
        assert_eq!(link_rows(&model), vec!["Loading...".to_string()]);

        let generation = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen: generation,
                error: Some("query failed".to_string()),
                ..RefreshOutcome::blank()
            },
        );
        assert_eq!(link_rows(&model), vec!["Links unavailable.".to_string()]);
        assert_eq!(model.error.as_deref(), Some("query failed"));

        let generation = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen: generation,
                links: Some(Vec::new()),
                ..RefreshOutcome::blank()
            },
        );
        assert_eq!(link_rows(&model), vec!["No links.".to_string()]);
        assert!(model.error.is_none());

        model.perspectives = vec![perspective(Some("A"), "a", false)];
        model.screen = Screen::Perspectives;
        model.selected = 0;
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE),
        );
        assert!(!model.links_loaded);
        assert_eq!(link_rows(&model), vec!["Loading...".to_string()]);
    }

    #[test]
    fn visible_rows_can_hide_local_perspectives() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.perspectives = vec![
            perspective(Some("Local"), "local-1", false),
            perspective(Some("Town"), "nh-1", true),
        ];
        assert_eq!(model.visible(), vec![0, 1]);
        model.neighbourhoods_only = true;
        assert_eq!(model.visible(), vec![1]);
    }

    #[test]
    fn refresh_key_drops_a_stale_outcome_and_asks_again() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.loaded_at = Some(Instant::now());
        let gen = model.refresh_gen;
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Char('r'), KeyModifiers::NONE),
        );
        assert!(model.loaded_at.is_none());
        assert_ne!(model.refresh_gen, gen);
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen,
                wrote_agent: true,
                agent: Some(agent_status()),
                ..RefreshOutcome::blank()
            },
        );
        assert!(model.agent.is_none());
        assert!(model.loaded_at.is_none());
        assert!(should_start_refresh(&model, false));
        assert!(!should_start_refresh(&model, true));
    }

    #[test]
    fn escape_from_links_invalidates_the_open_screen() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.screen = Screen::Links;
        model.open_uuid = Some("p1".to_string());
        model.loaded_at = Some(Instant::now());
        model.error = Some("links failed".to_string());
        let generation = model.refresh_gen;
        let mut inflight = Some(());
        on_key(
            &mut model,
            &mut inflight,
            &KeyEvent::new(KeyCode::Esc, KeyModifiers::NONE),
        );
        assert_eq!(model.screen, Screen::Perspectives);
        assert_ne!(model.refresh_gen, generation);
        assert!(model.loaded_at.is_none());
        assert!(model.error.is_none());
        assert!(inflight.is_none());
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen: generation,
                error: Some("late links".to_string()),
                links: Some(Vec::new()),
                ..RefreshOutcome::blank()
            },
        );
        assert!(model.error.is_none());
        assert!(model.loaded_at.is_none());
        assert!(should_start_refresh(&model, false));
    }

    #[test]
    fn a_screen_change_clears_the_previous_error_and_refresh_keeps_it() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.error = Some("status down".to_string());
        model.loaded_at = Some(Instant::now());
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Char('3'), KeyModifiers::NONE),
        );
        assert_eq!(model.screen, Screen::Perspectives);
        assert!(model.error.is_none());

        model.error = Some("list down".to_string());
        model.loaded_at = Some(Instant::now());
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Char('r'), KeyModifiers::NONE),
        );
        assert_eq!(model.error.as_deref(), Some("list down"));
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Char('3'), KeyModifiers::NONE),
        );
        assert_eq!(
            model.error.as_deref(),
            Some("list down"),
            "a same-screen key keeps the error until the next result"
        );

        model.perspectives = vec![perspective(Some("A"), "a", false)];
        model.selected = 0;
        handle_key(
            &mut model,
            &KeyEvent::new(KeyCode::Enter, KeyModifiers::NONE),
        );
        assert_eq!(model.screen, Screen::Links);
        assert!(model.error.is_none());
    }

    #[test]
    fn a_refresh_keeps_the_selected_perspective_by_uuid() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.perspectives = vec![
            perspective(Some("A"), "a", false),
            perspective(Some("B"), "b", false),
            perspective(Some("C"), "c", false),
        ];
        model.selected = 1;
        let generation = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen: generation,
                perspectives: Some(vec![
                    perspective(Some("C"), "c", false),
                    perspective(Some("A"), "a", false),
                    perspective(Some("B"), "b", false),
                ]),
                ..RefreshOutcome::blank()
            },
        );
        let selected = &model.perspectives[model.visible()[model.selected]].uuid;
        assert_eq!(selected, "b");

        model.neighbourhoods_only = true;
        model.perspectives = vec![
            perspective(Some("Local"), "local", false),
            perspective(Some("Town"), "town", true),
        ];
        model.selected = 0;
        let generation = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen: generation,
                perspectives: Some(vec![
                    perspective(Some("Local"), "local", false),
                    perspective(Some("Market"), "market", true),
                    perspective(Some("Town"), "town", true),
                ]),
                ..RefreshOutcome::blank()
            },
        );
        let selected = &model.perspectives[model.visible()[model.selected]].uuid;
        assert_eq!(selected, "town");
    }

    #[test]
    fn a_view_change_drops_the_pending_refresh_and_a_move_keeps_it() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        model.screen = Screen::Status;
        model.loaded_at = Some(Instant::now());
        let mut inflight = Some(());
        on_key(
            &mut model,
            &mut inflight,
            &KeyEvent::new(KeyCode::Char('3'), KeyModifiers::NONE),
        );
        assert!(
            inflight.is_none(),
            "a screen change must free the refresh slot"
        );
        assert_eq!(model.screen, Screen::Perspectives);
        assert!(should_start_refresh(&model, false));

        model.loaded_at = Some(Instant::now());
        let mut inflight = Some(());
        on_key(
            &mut model,
            &mut inflight,
            &KeyEvent::new(KeyCode::Char('j'), KeyModifiers::NONE),
        );
        assert!(
            inflight.is_some(),
            "a move key leaves the refresh in flight"
        );

        on_key(
            &mut model,
            &mut inflight,
            &KeyEvent::new(KeyCode::Char('r'), KeyModifiers::NONE),
        );
        assert!(inflight.is_none(), "r must free the refresh slot");
        assert!(model.loaded_at.is_none());
    }

    #[test]
    fn a_matching_refresh_is_kept_and_a_failed_agent_leaves_the_old_one() {
        let mut model = Model::new("http://127.0.0.1:1".to_string());
        let gen = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen,
                wrote_agent: true,
                agent: Some(agent_status()),
                wrote_runtime: true,
                runtime: Some(runtime_info()),
                ..RefreshOutcome::blank()
            },
        );
        assert!(model.agent.is_some());
        assert!(!should_start_refresh(&model, false));

        let gen = model.refresh_gen;
        apply_outcome(
            &mut model,
            RefreshOutcome {
                gen,
                error: Some("down".to_string()),
                ..RefreshOutcome::blank()
            },
        );
        assert_eq!(
            model.agent.as_ref().unwrap().did.as_deref(),
            Some("did:key:abc")
        );
        assert!(model.runtime.is_some());
        assert_eq!(model.error.as_deref(), Some("down"));
        assert!(!model.stale());
    }

    fn pending_refresh() -> (
        tokio::sync::oneshot::Sender<()>,
        Option<BoxedRefresh<'static>>,
    ) {
        let (tx, rx) = tokio::sync::oneshot::channel();
        let fut = Box::pin(async move {
            rx.await.ok();
            RefreshOutcome::blank()
        });
        (tx, Some(fut))
    }

    #[test]
    fn navigation_away_from_unyt_drops_the_index_refresh_future() {
        let mut model = Model::new("http://127.0.0.1:1".into());
        model.screen = Screen::Unyt;
        let (sender, mut inflight) = pending_refresh();
        on_key(&mut model, &mut inflight, &test_key(KeyCode::Char('1')));
        assert!(sender.is_closed(), "index future must actually be dropped");
        assert!(inflight.is_none());
        assert!(should_start_refresh(&model, false));
        assert_eq!(model.screen, Screen::Status);
    }

    #[tokio::test]
    async fn quit_does_not_wait_for_a_pending_refresh() {
        for key in [
            KeyEvent::new(KeyCode::Char('q'), KeyModifiers::NONE),
            KeyEvent::new(KeyCode::Char('c'), KeyModifiers::CONTROL),
        ] {
            let (tx, mut inflight) = pending_refresh();
            let event = refresh_or_quit_after(
                &mut inflight,
                false,
                move || Ok(Some(key)),
                std::future::ready(()),
            )
            .await
            .unwrap();
            assert!(matches!(event, DriveEvent::Quit));
            assert!(inflight.is_none(), "quit must drop the in-flight refresh");
            assert!(tx.is_closed());
        }
    }

    #[tokio::test]
    async fn a_move_key_leaves_the_refresh_in_flight() {
        for key in [
            KeyEvent::new(KeyCode::Char('j'), KeyModifiers::NONE),
            KeyEvent::new(KeyCode::Down, KeyModifiers::NONE),
        ] {
            let (tx, mut inflight) = pending_refresh();
            let event = refresh_or_quit_after(
                &mut inflight,
                false,
                move || Ok(Some(key)),
                std::future::ready(()),
            )
            .await
            .unwrap();
            assert!(matches!(event, DriveEvent::Key(_)));
            assert!(inflight.is_some());
            assert!(!tx.is_closed());
        }
    }

    struct FakeOps {
        fail: Option<&'static str>,
        calls: Vec<&'static str>,
    }

    impl FakeOps {
        fn call(&mut self, name: &'static str) -> io::Result<()> {
            self.calls.push(name);
            if self.fail == Some(name) {
                Err(io::Error::other(name))
            } else {
                Ok(())
            }
        }
    }

    impl ModeOps for FakeOps {
        fn enable_raw(&mut self) -> io::Result<()> {
            self.call("enable_raw")
        }
        fn disable_raw(&mut self) -> io::Result<()> {
            self.call("disable_raw")
        }
        fn enter_alternate(&mut self) -> io::Result<()> {
            self.call("enter_alternate")
        }
        fn leave_alternate(&mut self) -> io::Result<()> {
            self.call("leave_alternate")
        }
        fn hide_cursor(&mut self) -> io::Result<()> {
            self.call("hide_cursor")
        }
        fn show_cursor(&mut self) -> io::Result<()> {
            self.call("show_cursor")
        }
    }

    #[test]
    fn raw_mode_is_recorded_on_the_guard_and_rolled_back() {
        let mut flags = ModeFlags::default();
        assert!(
            flags.is_idle(),
            "the guard starts before any mode is enabled"
        );
        let mut ops = FakeOps {
            fail: Some("enter_alternate"),
            calls: Vec::new(),
        };
        let error = run_steps(
            &mut flags,
            &mut ops,
            &[SetupStep::Raw, SetupStep::Alternate, SetupStep::Cursor],
        )
        .unwrap_err();
        assert_eq!(error.to_string(), "enter_alternate");
        assert!(flags.raw, "raw mode is tracked before the later step fails");
        assert!(!flags.alternate);
        flags.restore(&mut ops).unwrap();
        assert!(flags.is_idle());
        assert_eq!(
            ops.calls,
            vec!["enable_raw", "enter_alternate", "disable_raw"]
        );
    }

    #[test]
    fn a_failed_early_restore_still_restores_the_later_modes() {
        let mut flags = ModeFlags {
            raw: true,
            alternate: true,
            cursor_hidden: true,
        };
        let mut ops = FakeOps {
            fail: Some("show_cursor"),
            calls: Vec::new(),
        };
        assert!(flags.restore(&mut ops).is_err());
        assert!(
            flags.cursor_hidden,
            "a failed step stays set so Drop can retry"
        );
        assert!(!flags.raw);
        assert!(!flags.alternate);
        assert_eq!(
            ops.calls,
            vec!["show_cursor", "leave_alternate", "disable_raw"]
        );
        ops.calls.clear();
        ops.fail = None;
        flags.restore(&mut ops).unwrap();
        assert!(flags.is_idle());
        assert_eq!(ops.calls, vec!["show_cursor"]);
    }

    #[test]
    fn a_failed_restore_keeps_the_ui_error() {
        let both = finish_session(
            Err(anyhow::anyhow!("draw failed")),
            Err(anyhow::anyhow!("leave alternate failed")),
        )
        .unwrap_err();
        let text = both.to_string();
        assert!(text.contains("draw failed"), "{text}");
        assert!(text.contains("leave alternate failed"), "{text}");

        let restore_only =
            finish_session(Ok(()), Err(anyhow::anyhow!("leave alternate failed"))).unwrap_err();
        let text = restore_only.to_string();
        assert!(text.contains("leave alternate failed"), "{text}");
        assert!(!text.contains("draw failed"), "{text}");

        assert!(finish_session(Ok(()), Ok(())).is_ok());
        let ui_only = finish_session(Err(anyhow::anyhow!("draw failed")), Ok(())).unwrap_err();
        assert!(ui_only.to_string().contains("draw failed"));
    }

    #[test]
    fn redirected_stdout_does_not_change_terminal_modes() {
        let mut session = TerminalSession {
            terminal: None,
            flags: ModeFlags::default(),
        };
        let error = session.open_terminal(false).unwrap_err();
        assert!(
            error.to_string().contains("stdout is redirected"),
            "{error}"
        );
        assert!(session.flags.is_idle());
        assert!(session.terminal.is_none());
    }

    #[test]
    fn setup_does_not_capture_the_mouse() {
        let mut flags = ModeFlags::default();
        let mut ops = FakeOps {
            fail: None,
            calls: Vec::new(),
        };
        run_steps(&mut flags, &mut ops, SCREEN_STEPS).unwrap();
        assert_eq!(ops.calls, vec!["enable_raw", "enter_alternate"]);
        assert!(flags.raw);
        assert!(flags.alternate);
        assert!(!flags.cursor_hidden);
    }
}
