//! Buffer snapshots of every screen, rendered with ratatui's `TestBackend`.
//!
//! Each snapshot is the plain text of the 100x32 buffer, committed under
//! `docs/assets/cli-tui/`. They double as the screenshots in the PR and docs.
//! After a deliberate UI change, regenerate them with
//! `UPDATE_TUI_SNAPSHOTS=1 cargo test --release -p ad4m tui::snapshots`
//! and review the diff.

use std::path::PathBuf;

use ad4m_client::types::{
    AgentStatus, ExpressionProof, Link, LinkExpression, Neighbourhood, NeighbourhoodExpression,
    Perspective, PerspectiveHandle, RuntimeInfo,
};
use ratatui::{backend::TestBackend, Terminal};
use serde_json::json;

use super::admin::{
    Action, CliSettings, Confirm, ExecutorSettings, Form, FormKind, Mode, UnytView,
};
use super::{draw, Model, Screen};
use crate::unyt::{BetaTerms, HostSession};

const WIDTH: u16 = 100;
const HEIGHT: u16 = 32;

fn render(model: &Model) -> String {
    let mut terminal = Terminal::new(TestBackend::new(WIDTH, HEIGHT)).unwrap();
    terminal.draw(|frame| draw(frame, model)).unwrap();
    let buffer = terminal.backend().buffer();
    let mut out = String::new();
    for y in 0..HEIGHT {
        let mut row = String::new();
        for x in 0..WIDTH {
            row.push_str(buffer.get(x, y).symbol());
        }
        out.push_str(row.trim_end());
        out.push('\n');
    }
    out
}

fn check(name: &str, model: &Model) {
    let text = render(model);
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../docs/assets/cli-tui")
        .join(format!("{name}.txt"));
    if std::env::var_os("UPDATE_TUI_SNAPSHOTS").is_some() {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, &text).unwrap();
        return;
    }
    let expected = std::fs::read_to_string(&path).unwrap_or_else(|_| {
        panic!(
            "missing snapshot {}; run with UPDATE_TUI_SNAPSHOTS=1",
            path.display()
        )
    });
    assert_eq!(
        expected, text,
        "snapshot {name} changed; rerun with UPDATE_TUI_SNAPSHOTS=1 and review"
    );
}

fn proof() -> ExpressionProof {
    ExpressionProof {
        invalid: None,
        key: None,
        signature: None,
        valid: None,
    }
}

fn handle(name: &str, uuid: &str, neighbourhood: bool) -> PerspectiveHandle {
    PerspectiveHandle {
        name: Some(name.to_string()),
        neighbourhood: neighbourhood.then(|| NeighbourhoodExpression {
            author: "did:key:z6MkAuthor".to_string(),
            data: Neighbourhood {
                link_language: "QmLinkLanguage".to_string(),
                meta: Perspective { links: vec![] },
            },
            proof: proof(),
            timestamp: "2026-12-01T00:00:00Z".to_string(),
        }),
        shared_url: neighbourhood.then(|| "neighbourhood://QmTown".to_string()),
        uuid: uuid.to_string(),
        state: Some(if neighbourhood { "Synced" } else { "Private" }.to_string()),
    }
}

fn model() -> Model {
    let mut model = Model::new("http://127.0.0.1:12000".to_string());
    model.cli = CliSettings {
        executor_url: "http://127.0.0.1:12000".to_string(),
        auth: "stored token (ad4m login)".to_string(),
        token_store: "~/.config/ad4m-connect/tokens.json".to_string(),
        unyt_session: "~/.config/ad4m/hosting-session.json".to_string(),
        unyt_index: "https://hosting.ad4m.dev".to_string(),
        executor_data: "~/.ad4m".to_string(),
        allow_insecure_remote: false,
    };
    model.agent = Some(AgentStatus {
        did: Some("did:key:z6MkNode".to_string()),
        did_document: None,
        error: None,
        is_initialized: true,
        is_unlocked: true,
    });
    model.runtime = Some(RuntimeInfo {
        ad4m_executor_version: "0.13.1".to_string(),
        ad4m_executor_commit: Some("eed4dcb98".to_string()),
        is_initialized: true,
        is_unlocked: true,
    });
    model.latency_ms = Some(4);
    model.perspectives = vec![
        handle("Notes", "1f0c-notes", false),
        handle("Town square", "77aa-town", true),
    ];
    model.selected = 1;
    model
}

fn on(screen: Screen) -> Model {
    let mut model = model();
    model.screen = screen;
    model
}

fn unyt_model() -> Model {
    let mut model = on(Screen::Unyt);
    model.unyt = Some(UnytView {
        session: Some(HostSession {
            index: "https://hosting.ad4m.dev".to_string(),
            host_id: "host-42".to_string(),
            auth_token: "never-shown".to_string(),
            email: "op@example.org".to_string(),
        }),
        email_verified: Some(false),
        host_error: None,
        executor_status: Some(json!({
            "installed": false,
            "networkSeed": "unyt-beta",
        })),
        executor_error: None,
    });
    model
}

#[test]
fn node_screen() {
    check("node", &on(Screen::Status));
}

#[test]
fn node_screen_failing() {
    let mut model = on(Screen::Status);
    model.error = Some("cannot connect to http://127.0.0.1:12000".to_string());
    check("node-error", &model);
}

#[test]
fn unyt_screen() {
    let model = unyt_model();
    let text = render(&model);
    assert!(!text.contains("never-shown"), "the auth token leaked");
    check("unyt", &model);
}

#[test]
fn unyt_logged_out_without_admin() {
    let mut model = on(Screen::Unyt);
    model.unyt = Some(UnytView {
        executor_error: Some("capability denied".to_string()),
        ..UnytView::default()
    });
    check("unyt-logged-out", &model);
}

#[test]
fn unyt_signup_form() {
    let mut model = unyt_model();
    let mut form = Form::new(FormKind::UnytSignup);
    form.fields[0].value = "op@example.org".to_string();
    form.fields[1].value = "hunter22".to_string();
    form.focus = 1;
    model.mode = Mode::Form(form);
    let text = render(&model);
    assert!(!text.contains("hunter22"), "the password leaked");
    check("unyt-signup", &model);
}

#[test]
fn unyt_terms_confirmation() {
    let mut model = unyt_model();
    model.mode = Mode::Confirm(Confirm::new(Action::UnytRegister {
        email: "op@example.org".to_string(),
        password: "hunter22".to_string(),
        terms: BetaTerms {
            version: "2026-11".to_string(),
            text: "Beta service. No warranty.\nYou may be removed at any time.".to_string(),
        },
    }));
    check("unyt-terms", &model);
}

#[test]
fn unyt_reset_confirmation() {
    let mut model = unyt_model();
    model.mode = Mode::Confirm(Confirm::new(Action::UnytReset));
    check("unyt-reset", &model);
}

#[test]
fn perspectives_screen() {
    check("perspectives", &on(Screen::Perspectives));
}

#[test]
fn links_screen() {
    let mut model = on(Screen::Links);
    model.open_uuid = Some("77aa-town".to_string());
    model.links_loaded = true;
    model.links = vec![LinkExpression {
        author: "did:key:z6MkNode".to_string(),
        data: Link {
            predicate: Some("ad4m://has_child".to_string()),
            source: "ad4m://self".to_string(),
            target: "literal://string:hello".to_string(),
        },
        proof: proof(),
        timestamp: "2026-12-01T00:00:00Z".to_string(),
        status: None,
    }];
    check("links", &model);
}

fn settings_model() -> Model {
    let mut model = on(Screen::Settings);
    model.executor_settings = Some(ExecutorSettings {
        trusted_agents: Some(Ok(vec!["did:key:z6MkTrusted".to_string()])),
        link_language_templates: Some(Ok(vec!["QmTemplate".to_string()])),
        friends: Some(Err("capability denied".to_string())),
    });
    model.setting_selected = 10;
    model
}

#[test]
fn settings_screen() {
    check("settings", &settings_model());
}

#[test]
fn settings_local_admin_sources() {
    let mut model = settings_model();
    model.cli.auth = "admin credential (flag, environment or local file)".to_string();
    check("settings-local-admin", &model);
    model.cli.auth = "none (tokenless loopback / --no-capability)".to_string();
    check("settings-open-loopback", &model);
}

#[test]
fn settings_add_form() {
    let mut model = settings_model();
    let mut form = Form::new(FormKind::AddSetting(super::admin::ListKind::TrustedAgents));
    form.fields[0].value = "did:key:z6MkNew".to_string();
    model.mode = Mode::Form(form);
    check("settings-add", &model);
}

#[test]
fn help_overlay() {
    let mut model = on(Screen::Status);
    model.mode = Mode::Help;
    check("help", &model);
}

#[test]
fn a_busy_write_and_a_notice_show_in_the_status_bar() {
    let mut model = on(Screen::Settings);
    model.busy = Some("adding the entry");
    assert!(render(&model).contains("Working: adding the entry"));
    model.busy = None;
    model.notice = Some("Added did:key:x to Trusted agents.".to_string());
    assert!(render(&model).contains("Added did:key:x"));
}
