//! Local credential bootstrap. Never sends a local secret to a remote host.
use anyhow::{bail, Context, Result};
use rand::RngCore;
use std::{io::Write, path::Path};

pub const FILE_NAME: &str = "admin-credential";

pub fn read(folder: &Path) -> Result<Option<String>> {
    let path = folder.join(FILE_NAME);
    match std::fs::symlink_metadata(&path) {
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(e) => Err(e.into()),
        Ok(meta) if !meta.file_type().is_file() => {
            bail!("{} must be a regular file, not a symlink", path.display())
        }
        Ok(_) => rust_executor::config_file::read_secret_file(&path)
            .map(Some)
            .map_err(Into::into),
    }
}

/// Publish a fully written private file atomically; concurrent starts reuse the winner.
pub fn generate(folder: &Path) -> Result<String> {
    if let Some(secret) = read(folder)? {
        return Ok(secret);
    }
    #[cfg(not(unix))]
    bail!("Automatic credential generation requires Unix file permissions; configure AD4M_ADMIN_CREDENTIAL_FILE instead");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::create_dir_all(folder)?;
        let mut bytes = [0u8; 32];
        rand::rngs::OsRng.fill_bytes(&mut bytes);
        let secret: String = bytes.iter().map(|b| format!("{b:02x}")).collect();
        let mut file = tempfile::NamedTempFile::new_in(folder)?;
        file.as_file()
            .set_permissions(std::fs::Permissions::from_mode(0o600))?;
        writeln!(file, "{secret}")?;
        file.as_file().sync_all()?;
        match file.persist_noclobber(folder.join(FILE_NAME)) {
            Ok(_) => Ok(secret),
            Err(e) if e.error.kind() == std::io::ErrorKind::AlreadyExists => {
                read(folder)?.context("credential disappeared during creation")
            }
            Err(e) => Err(e.error.into()),
        }
    }
}

/// Explicit credential > explicit file > local auto-discovery; never auto-read remotely.
pub fn client_credential(
    explicit: Option<String>,
    file: Option<String>,
    loopback: bool,
    folder: &Path,
) -> Result<Option<String>> {
    if let Some(secret) = explicit.filter(|s| !s.is_empty()) {
        return Ok(Some(secret));
    }
    if let Some(path) = file.filter(|s| !s.trim().is_empty()) {
        return Ok(Some(rust_executor::config_file::read_secret_file(
            Path::new(&path),
        )?));
    }
    if loopback {
        read(folder)
    } else {
        Ok(None)
    }
}

/// Whether `url` literally names a loopback host (`localhost`, 127.0.0.0/8 or
/// `::1`): the host is never resolved, so a look-alike domain never counts.
pub fn is_loopback_url(url: &str) -> bool {
    let Ok(parsed) = url::Url::parse(url) else {
        return false;
    };
    match parsed.host() {
        Some(url::Host::Ipv4(ip)) => ip.is_loopback(),
        Some(url::Host::Ipv6(ip)) => ip.is_loopback(),
        Some(url::Host::Domain(host)) => host.eq_ignore_ascii_case("localhost"),
        None => false,
    }
}

/// A read-only probe: only an empty-token operator session proves open mode.
/// Never probe a remote server or downgrade after an explicit credential fails.
pub async fn open_loopback(url: &str) -> bool {
    if !is_loopback_url(url) {
        return false;
    }
    let probe = async {
        let client = ad4m_client::Ad4mClient::connect(url.to_string(), String::new()).await?;
        client
            .ws()
            .call_value("user.currentSession", serde_json::json!({}))
            .await
    };
    matches!(tokio::time::timeout(std::time::Duration::from_secs(2), probe).await,
        Ok(Ok(value)) if is_open_session(&value))
}

fn is_open_session(value: &serde_json::Value) -> bool {
    value["role"] == "operator" && value["operatorSource"] == "loopback"
}

/// The answer to the missing-credential prompt.
#[derive(Debug)]
enum Choice {
    Generate,
    Open,
}

/// Ask once on the terminal what to do about a missing admin credential.
/// Multi-user mode gets no open-mode offer: `check_admin_credential` refuses
/// that start anyway, so the prompt says why and an `o` answer aborts like any
/// other non-answer.
fn ask_credential_choice(
    multi_user: bool,
    mut input: impl std::io::BufRead,
    mut prompt: impl Write,
) -> Result<Choice> {
    if multi_user {
        writeln!(
            prompt,
            "No admin credential. Multi-user mode requires one, so open local \
             development mode is unavailable. [G]enerate and save a private \
             credential (default), [A]bort"
        )?;
    } else {
        writeln!(
            prompt,
            "No admin credential. [G]enerate and save a private credential \
             (default), [O]pen local development mode, [A]bort"
        )?;
    }
    let mut answer = String::new();
    if input.read_line(&mut answer)? == 0 {
        bail!("Aborted: no choice received");
    }
    match answer.trim().to_ascii_lowercase().as_str() {
        "" | "g" => Ok(Choice::Generate),
        "o" if multi_user => bail!("Aborted: open mode is unavailable with multi-user mode"),
        "o" => Ok(Choice::Open),
        _ => bail!("Aborted"),
    }
}

pub fn bootstrap(
    config: &mut rust_executor::config::Ad4mConfig,
    generate_flag: bool,
    interactive: bool,
) -> Result<()> {
    if config
        .admin_credential
        .as_ref()
        .is_some_and(|s| !s.is_empty())
        || config.insecure_no_admin_credential == Some(true)
    {
        return Ok(());
    }
    let folder = config.data_folder();
    if let Some(secret) = read(&folder)? {
        config.admin_credential = Some(secret.into());
        return Ok(());
    }
    let should_generate = if generate_flag {
        true
    } else if interactive {
        match ask_credential_choice(
            config.enable_multi_user == Some(true),
            std::io::stdin().lock(),
            std::io::stderr(),
        )? {
            Choice::Generate => true,
            Choice::Open => {
                eprintln!(
                    "WARNING: every local caller gets full admin; only for local development"
                );
                config.insecure_no_admin_credential = Some(true);
                return Ok(());
            }
        }
    } else {
        return config.check_admin_credential().map_err(anyhow::Error::msg);
    };
    if should_generate {
        config.admin_credential = Some(generate(&folder)?.into());
        eprintln!(
            "Admin credential saved in {} (not printed).",
            folder.join(FILE_NAME).display()
        );
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn open_mode_requires_loopback_operator_evidence() {
        assert!(is_open_session(
            &serde_json::json!({"role":"operator", "operatorSource":"loopback"})
        ));
        for value in [
            serde_json::json!({"role":"anonymous"}),
            serde_json::json!({"role":"operator", "operatorSource":"credential"}),
            serde_json::json!({"role":"app", "operatorSource":"loopback"}),
        ] {
            assert!(!is_open_session(&value));
        }
    }

    #[test]
    fn a_literal_loopback_url_is_recognized() {
        for url in [
            "http://127.0.0.1:12000",
            "ws://127.0.0.1:12000/api/v1/ws",
            "ws://[::1]:12000/api/v1/ws",
            "ws://localhost:12000/api/v1/ws",
            "http://LOCALHOST:12000",
        ] {
            assert!(is_loopback_url(url), "{url}");
        }
        for url in [
            "ws://10.0.0.5:12000/api/v1/ws",
            "wss://executor.example/api/v1/ws",
            "http://localhost.example:12000",
            "not a url",
        ] {
            assert!(!is_loopback_url(url), "{url}");
        }
    }

    #[tokio::test]
    async fn never_probe_remote_open_mode() {
        assert!(!open_loopback("http://203.0.113.1:12000").await);
        assert!(!open_loopback("http://localhost.example:12000").await);
    }

    #[test]
    #[cfg(unix)]
    fn unsafe_files_are_rejected_and_explicit_sources_win() {
        use std::os::unix::fs::{symlink, PermissionsExt};
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join(FILE_NAME);
        std::fs::write(&path, "secret").unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o644)).unwrap();
        assert!(read(dir.path()).is_err());
        assert!(generate(dir.path()).is_err());
        assert_eq!(
            client_credential(Some("explicit".into()), None, true, dir.path())
                .unwrap()
                .as_deref(),
            Some("explicit")
        );
        assert_eq!(
            client_credential(None, None, false, dir.path()).unwrap(),
            None
        );
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600)).unwrap();
        assert_eq!(
            client_credential(None, Some(path.to_str().unwrap().into()), false, dir.path())
                .unwrap()
                .as_deref(),
            Some("secret")
        );
        let second = tempfile::tempdir().unwrap();
        symlink(&path, second.path().join(FILE_NAME)).unwrap();
        assert!(generate(second.path()).is_err());
    }

    #[test]
    #[cfg(unix)]
    fn private_and_reused() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let first = generate(dir.path()).unwrap();
        assert_eq!(first.len(), 64);
        assert_eq!(generate(dir.path()).unwrap(), first);
        assert_eq!(
            std::fs::metadata(dir.path().join(FILE_NAME))
                .unwrap()
                .permissions()
                .mode()
                & 0o777,
            0o600
        );
        assert_eq!(
            client_credential(None, None, true, dir.path()).unwrap(),
            Some(first)
        );
        assert_eq!(
            client_credential(None, None, false, dir.path()).unwrap(),
            None
        );
    }
    /// With multi-user mode the prompt offers only generate and abort and says
    /// why; without it `o` stays the open-mode choice and Enter generates.
    #[test]
    fn multi_user_prompt_offers_no_open_mode() {
        let mut prompt = Vec::new();
        let refused = ask_credential_choice(true, &b"o\n"[..], &mut prompt).unwrap_err();
        assert!(refused.to_string().contains("unavailable"), "{refused}");
        let text = String::from_utf8(prompt).unwrap();
        assert!(text.contains("Multi-user"), "{text}");
        assert!(!text.contains("[O]pen"), "{text}");
        assert!(matches!(
            ask_credential_choice(true, &b"\n"[..], Vec::new()).unwrap(),
            Choice::Generate
        ));
        assert!(ask_credential_choice(true, &b""[..], Vec::new()).is_err());

        let mut prompt = Vec::new();
        assert!(matches!(
            ask_credential_choice(false, &b"o\n"[..], &mut prompt).unwrap(),
            Choice::Open
        ));
        let text = String::from_utf8(prompt).unwrap();
        assert!(text.contains("[O]pen"), "{text}");
    }

    #[test]
    fn non_tty_still_refuses() {
        let dir = tempfile::tempdir().unwrap();
        let mut config = rust_executor::config::Ad4mConfig {
            app_data_path: Some(dir.path().to_str().unwrap().into()),
            ..Default::default()
        };
        assert_eq!(
            bootstrap(&mut config, false, false)
                .unwrap_err()
                .to_string(),
            rust_executor::config::NO_ADMIN_CREDENTIAL_ERROR
        );
        assert!(!dir.path().join(FILE_NAME).exists());
        #[cfg(unix)]
        {
            bootstrap(&mut config, true, false).unwrap();
            assert!(config.admin_credential.is_some());
            config.admin_credential = None;
            bootstrap(&mut config, false, false).unwrap();
            assert!(config.admin_credential.is_some());
        }
        #[cfg(not(unix))]
        assert!(bootstrap(&mut config, true, false)
            .unwrap_err()
            .to_string()
            .contains("Unix file permissions"));
    }
}
