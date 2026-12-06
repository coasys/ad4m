//! The executor's config file: the settings a headless `ad4m-executor run
//! --config <path>` and the launcher (`~/.ad4m/launcher-state.json`) share,
//! with the launcher's key names, and the one mapping from them to
//! [`Ad4mConfig`].
//!
//! ```text
//!  config file (JSON) ─┐
//!  AD4M_* env, flags ──┼─ cli merges ─> ExecutorConfigFile ─┐
//!  launcher state ─────┘                                    ├─ to_ad4m_config ─> Ad4mConfig
//!  AD4M_*_FILE, AD4M_SMTP_PASSWORD ─> ExecutorSecrets ──────┘
//! ```
//!
//! The file holds no secret of the executor's own, only paths to them: an
//! inline `admin_credential` or `smtp_config.password` fails the parse, and so
//! does any other key this module does not know. (The two exceptions are in
//! `sfu_ice_servers`: a TURN `credential`, which `sfu.getConfig` hands to every
//! member who calls through this executor, and a relay's shared `secret`, from
//! which it mints each member's credential.) That check lives in
//! [`ExecutorConfigFile::parse`], not on the types: the launcher reads its
//! `launcher-state.json` through [`MultiUserSettings`] and [`TlsSettings`]
//! too, and must keep reading a file a later launcher added keys to.
//!
//! No string value may be empty or only whitespace. A secret must not be
//! empty, and a secret file must not be readable by
//! group or others (mode 0600 or 0400).

use crate::ai_service::endpoints::config::{
    AiDefaultsSetting, AiEndpointSetting, AiModelSetting, AiSettings,
};
use crate::config::{Ad4mConfig, SmtpConfig, TlsConfig, DEFAULT_PORT};
use crate::secret::Secret;
use crate::sfu::IceServerSetting;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::fmt;
use std::path::{Path, PathBuf};

/// Why a config file or a secret could not be used. The messages name files
/// and variables, never a secret's value.
#[derive(Debug)]
pub enum ConfigFileError {
    Read {
        path: PathBuf,
        error: std::io::Error,
    },
    Parse {
        path: PathBuf,
        error: serde_json::Error,
    },
    InlineSecret {
        path: PathBuf,
        message: &'static str,
    },
    SecretFileMode {
        path: PathBuf,
        mode: u32,
    },
    ConflictingSecretSources {
        value_var: String,
        file_var: String,
    },
    UnknownKey {
        path: PathBuf,
        key: String,
    },
    /// `sfu_ice_servers` has the wrong shape. serde's message would quote the
    /// value, which may hold a TURN credential or secret, so this one names only the key.
    IceServersShape {
        path: PathBuf,
    },
    /// A string value that is empty or only whitespace.
    EmptyValue {
        path: PathBuf,
        key: String,
    },
    /// `source` names the variable or file.
    EmptySecret {
        source: String,
    },
    MissingSmtpPassword,
    TlsPortOverflow,
    /// `variable` would carry the custody credential: refused, it comes only from stdin.
    CustodyCredentialInEnvironment {
        variable: &'static str,
    },
    /// The storage secret read from `source` (a file) is not 64 hex characters.
    InvalidStorageSecret {
        source: String,
        reason: String,
    },
    /// `AD4M_STORAGE_SECRET` is set: the storage secret comes only from a file, the shell that
    /// embeds the executor, or `storage.unlock`.
    StorageSecretInEnvironment,
    /// A `sfu_ice_servers` URL holds a user name or password
    /// (`turn:user:pass@host`). ICE URLs have no such part (RFC 7064, 7065),
    /// browsers refuse it, and it would escape redaction.
    IceServerUrlUserinfo,
    /// A `sfu_ice_servers` entry has a `secret` and also a `username` or
    /// `credential`: one would silently replace the other.
    IceServerSecretWithCredential,
}

impl fmt::Display for ConfigFileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Read { path, error } => write!(f, "cannot read {}: {}", path.display(), error),
            Self::Parse { path, error } => {
                write!(f, "invalid config file {}: {}", path.display(), error)
            }
            Self::InlineSecret { path, message } => {
                write!(f, "invalid config file {}: {}", path.display(), message)
            }
            Self::IceServersShape { path } => write!(
                f,
                "invalid config file {}: `sfu_ice_servers` is {}",
                path.display(),
                ICE_SERVERS_SHAPE
            ),
            Self::SecretFileMode { path, mode } => write!(
                f,
                "secret file {} has mode {:04o}; it must not be readable by group or others \
                 (chmod 600)",
                path.display(),
                mode
            ),
            Self::ConflictingSecretSources {
                value_var,
                file_var,
            } => write!(f, "both {value_var} and {file_var} are set; set only one"),
            Self::UnknownKey { path, key } => {
                write!(
                    f,
                    "invalid config file {}: unknown key `{key}`",
                    path.display()
                )
            }
            Self::EmptyValue { path, key } => write!(
                f,
                "invalid config file {}: `{key}` is empty or only whitespace; give it a value",
                path.display()
            ),
            Self::EmptySecret { source } => write!(f, "the secret in {source} is empty"),
            Self::MissingSmtpPassword => write!(
                f,
                "smtp_config is enabled but no SMTP password is set: use \
                 smtp_config.password_file, AD4M_SMTP_PASSWORD_FILE or AD4M_SMTP_PASSWORD"
            ),
            Self::TlsPortOverflow => write!(
                f,
                "tls_config.tls_port is unset and port + 1 is above 65535; set tls_port"
            ),
            Self::CustodyCredentialInEnvironment { variable } => f.write_str(
                &crate::config::custody_credential_in_environment_error(variable),
            ),
            Self::InvalidStorageSecret { source, reason } => {
                write!(f, "the storage secret in {source} is not usable: {reason}")
            }
            Self::StorageSecretInEnvironment => write!(
                f,
                "{} is set; the storage secret is not read from the environment: put it in a \
                 file (mode 0600) on another disk and set {}, or unlock with \
                 `ad4m-executor storage unlock`",
                crate::at_rest::secret_source::SECRET_VALUE_VAR,
                crate::at_rest::secret_source::SECRET_FILE_VAR
            ),
            Self::IceServerUrlUserinfo => write!(
                f,
                "a sfu_ice_servers URL holds a user name or password; \
                 put them in `username` and `credential`"
            ),
            Self::IceServerSecretWithCredential => write!(
                f,
                "a sfu_ice_servers entry has `secret` and also `username` or `credential`; \
                 give `secret` alone, or `username` and `credential`"
            ),
        }
    }
}

impl std::error::Error for ConfigFileError {}

impl ConfigFileError {
    fn at(self, file: &Path) -> Self {
        match self {
            Self::Parse { error, .. } => Self::Parse {
                path: file.to_path_buf(),
                error,
            },
            Self::InlineSecret { message, .. } => Self::InlineSecret {
                path: file.to_path_buf(),
                message,
            },
            Self::UnknownKey { key, .. } => Self::UnknownKey {
                path: file.to_path_buf(),
                key,
            },
            Self::IceServersShape { .. } => Self::IceServersShape {
                path: file.to_path_buf(),
            },
            Self::EmptyValue { key, .. } => Self::EmptyValue {
                path: file.to_path_buf(),
                key,
            },
            other => other,
        }
    }
}

/// `multi_user_config.tls_config`: the HTTPS/WSS listener.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct TlsSettings {
    pub enabled: bool,
    pub cert_file_path: String,
    pub key_file_path: String,
    /// Defaults to `port + 1`.
    pub tls_port: Option<u16>,
}

/// `multi_user_config.smtp_config`: the mail account verification emails
/// are sent from. The password is not a field: it comes from
/// `password_file` or the environment (see [`ExecutorSecrets::from_env`]).
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct SmtpSettings {
    pub enabled: bool,
    pub host: String,
    pub port: u16,
    pub username: String,
    pub from_address: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub password_file: Option<String>,
}

/// `multi_user_config`. Generic over the SMTP shape because the launcher
/// keeps its own keyring-encrypted password inside `smtp_config`; the
/// config file uses [`SmtpSettings`].
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct MultiUserSettings<Smtp = SmtpSettings> {
    pub enabled: bool,
    pub smtp_config: Option<Smtp>,
    pub tls_config: Option<TlsSettings>,
}

/// What `sfu_ice_servers` must be, for errors that may not quote its value.
const ICE_SERVERS_SHAPE: &str =
    "not a JSON array of {urls, username?, credential?, secret?} objects";

/// The JSON array `--sfu-ice-servers` / `AD4M_SFU_ICE_SERVERS` takes: the
/// file's `sfu_ice_servers`, with the file's refusal of unknown keys and blank
/// strings. No error quotes a value, which may be a credential.
pub fn parse_ice_servers(json: &str) -> Result<Vec<IceServerSetting>, String> {
    let value: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
    if let Some(key) = first_blank_string(&value, "") {
        return Err(format!("`{key}` is empty or only whitespace"));
    }
    let mut unknown = None;
    let servers = serde_ignored::deserialize(value, |path| {
        unknown.get_or_insert_with(|| key_path(&path));
    })
    // serde's own message quotes the value it refused.
    .map_err(|_| ICE_SERVERS_SHAPE.to_string())?;
    match unknown {
        Some(key) => Err(format!("unknown key `{key}`")),
        None => Ok(servers),
    }
}

/// The config file. Every key is optional; an unset key keeps the
/// executor's default.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
pub struct ExecutorConfigFile {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub app_data_path: Option<String>,
    /// The HTTP/WS RPC port (default 12000).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub port: Option<u16>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hc_admin_port: Option<u16>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hc_app_port: Option<u16>,
    /// Bind the plain RPC port to 127.0.0.1 (default true). With TLS the
    /// plain port is loopback-only regardless.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub localhost: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub run_dapp_server: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub auto_permit_cap_requests: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub multi_user_config: Option<MultiUserSettings>,
    /// Log level per crate, over the defaults. `RUST_LOG` overrides it.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub log_config: Option<HashMap<String, String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mcp_enabled: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mcp_port: Option<u16>,
    /// IP the SFU's UDP socket binds to, e.g. the machine's LAN address.
    /// Unset: loopback and the LAN address, both offered.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sfu_bind_addr: Option<String>,
    /// UDP port the SFU binds. Unset: a free port, chosen at each start. Set
    /// it to forward the port from a router; the executor refuses to start
    /// when it is taken.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sfu_udp_port: Option<u16>,
    /// Public IP the SFU offers callers next to its bind address, when it
    /// sits behind NAT. Unset: the address the STUN probe reports.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sfu_public_addr: Option<String>,
    /// STUN server (`host:port`) the SFU asks once at startup for its public
    /// address. Unset: no probe.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sfu_stun_server: Option<String>,
    /// ICE servers (STUN and TURN) callers get from `sfu.getConfig`, for mesh
    /// and SFU calls. Unset: none, and the SDK uses public STUN.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sfu_ice_servers: Option<Vec<IceServerSetting>>,
    /// `identity.storeUrl` and `identity.storeKeys`: the identity store the agent language
    /// reaches and the keys its heads must be signed by.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub identity: Option<IdentityFileSettings>,
    /// The folder of the executor's own rotated log files. Unset: stdout.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub log_dir: Option<String>,
    /// The origins clients reach this executor at (`scheme://host[:port]`, e.g.
    /// `https://ad4m.example.org`). A key login or a session renewal is accepted only when its
    /// signed statement's `audience` is one of them. Unset on a loopback-only listener: this
    /// executor's own loopback origins (`http://127.0.0.1:<port>`, `http://localhost:<port>`,
    /// `http://[::1]:<port>`). That restricts the origin the statement names, not where the
    /// caller is. Unset on a network listener (TLS, or `localhost` off): no accepted audience,
    /// so key login is refused until this is set.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub public_origins: Option<Vec<String>>,
    /// Accept a storage secret file (`AD4M_STORAGE_SECRET_FILE`) on the same disk as the data
    /// folder. Whoever takes that disk then has both, so the status reports the data as not
    /// encrypted at rest. Default false: such a file is refused.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub allow_secret_on_data_disk: Option<bool>,
    /// AI endpoints registered at startup, by name. A key comes from the
    /// environment variable an entry's `api_key_env` names.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ai_endpoints: Option<Vec<AiEndpointSetting>>,
    /// AI models registered at startup, by name, on an endpoint named in
    /// `ai_endpoints` (or registered before).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ai_models: Option<Vec<AiModelSetting>>,
    /// The default model per type (`llm`, `embedding`, `transcription`), by name.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ai_defaults: Option<AiDefaultsSetting>,
    /// The per-user store of local AI runtimes and models (`ai.localInstall`).
    /// Unset: the user's data directory, `ad4m/local-ai`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub local_ai_dir: Option<String>,
    /// Start the installed local AI runtimes with the executor. Unset: true. It never
    /// installs or downloads anything: only `ai.localInstall`, `ad4m-executor local-ai
    /// install` and the Docker image's `INCLUDE_MODELS` do.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub local_ai_autostart: Option<bool>,
    /// The device local AI runs its models on: `cpu`, `cuda`, `metal`, `vulkan` or `rocm`.
    /// Unset: the best one detected.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub local_ai_device: Option<crate::ai_service::local::hardware::Backend>,
}

/// `identity` in the config file.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IdentityFileSettings {
    /// The identity store's base URL, e.g. `https://store.ad4m.dev`. Unset: the store the
    /// network's seed names (`identityStore`), else none.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub store_url: Option<String>,
    /// The store's head keys (Ed25519 multikeys, `z6Mk…`). Unset: the seed's store keys when
    /// `storeUrl` is unset too, else none (`identity::IdentitySettings::from_config`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub store_keys: Option<Vec<String>>,
    /// Let a DID URL's `src` reach loopback and private addresses (tests, local development).
    /// Off by default: on a server a `src` comes from untrusted input.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub allow_private_src: Option<bool>,
}

/// Secret keys someone may paste into the config file, as JSON pointers,
/// with where the secret belongs instead. Checked before parsing so the
/// error says why, not just "unknown field".
pub(crate) const INLINE_SECRETS: &[(&str, &str)] = &[
    (
        "/admin_credential",
        "admin_credential is not allowed in the config file; set \
         AD4M_ADMIN_CREDENTIAL_FILE or AD4M_ADMIN_CREDENTIAL",
    ),
    (
        "/multi_user_config/smtp_config/password",
        "smtp_config.password is not allowed in the config file; put the password in a \
         file and set smtp_config.password_file or AD4M_SMTP_PASSWORD_FILE",
    ),
    (
        "/custody_credential",
        "custody_credential is not allowed in the config file; with --custody-channel the \
         custody service writes it as the first line of the executor's stdin",
    ),
    (
        "/storage_secret",
        "storage_secret is not allowed in the config file; put it in a file (mode 0600) on \
         another disk than the data folder and set AD4M_STORAGE_SECRET_FILE, or unlock with \
         `ad4m-executor storage unlock`",
    ),
    (
        "/custodyCredential",
        "custody_credential is not allowed in the config file; with --custody-channel the \
         custody service writes it as the first line of the executor's stdin",
    ),
];

/// The secret values, resolved outside the config file. `Debug` shows only
/// which ones are set.
#[derive(Clone, Default)]
pub struct ExecutorSecrets {
    pub admin_credential: Option<Secret>,
    pub smtp_password: Option<String>,
    /// Retired: an agent made before the keyring is unlocked with it once, which puts its
    /// passphrase in the keyring; after that the file is not read.
    pub unlock_passphrase: Option<String>,
    /// The operator secret that opens the keyring (`AD4M_STORAGE_SECRET_FILE`).
    pub storage_secret: Option<crate::at_rest::StorageSecret>,
}

impl fmt::Debug for ExecutorSecrets {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let shown = |s: &Option<String>| s.as_ref().map(|_| REDACTED);
        f.debug_struct("ExecutorSecrets")
            .field(
                "admin_credential",
                &self.admin_credential.as_ref().map(|_| REDACTED),
            )
            .field("smtp_password", &shown(&self.smtp_password))
            .field("unlock_passphrase", &shown(&self.unlock_passphrase))
            .field(
                "storage_secret",
                &self.storage_secret.as_ref().map(|_| REDACTED),
            )
            .finish()
    }
}

pub const REDACTED: &str = "<redacted>";

impl ExecutorSecrets {
    /// Reads the secrets from the environment (`env` is `std::env::var`
    /// in production), falling back to the config file's
    /// `smtp_config.password_file`:
    ///
    /// | secret | value variable | file variable | config key |
    /// |---|---|---|---|
    /// | admin credential | `AD4M_ADMIN_CREDENTIAL` | `AD4M_ADMIN_CREDENTIAL_FILE` | |
    /// | SMTP password | `AD4M_SMTP_PASSWORD` | `AD4M_SMTP_PASSWORD_FILE` | `smtp_config.password_file` |
    /// | unlock passphrase (retired) | | `AD4M_UNLOCK_PASSPHRASE_FILE` | |
    /// | storage secret | | `AD4M_STORAGE_SECRET_FILE` | |
    ///
    /// The storage secret is 64 hex characters; `AD4M_STORAGE_SECRET` set is an error, the
    /// environment is readable by the user's other processes.
    ///
    /// Setting both variables of one secret is an error. The custody credential is not here: it
    /// comes only from stdin ([`crate::config::read_custody_credential`]), and
    /// `AD4M_CUSTODY_CREDENTIAL` or `AD4M_CUSTODY_CREDENTIAL_FILE` set is an error.
    pub fn from_env(
        env: impl Fn(&str) -> Option<String>,
        file: &ExecutorConfigFile,
    ) -> Result<Self, ConfigFileError> {
        let smtp_password_file = file
            .multi_user_config
            .as_ref()
            .and_then(|m| m.smtp_config.as_ref())
            .and_then(|s| s.password_file.as_deref());
        if let Some(variable) = crate::config::CUSTODY_CREDENTIAL_VARIABLES
            .into_iter()
            .find(|variable| env(variable).is_some())
        {
            return Err(ConfigFileError::CustodyCredentialInEnvironment { variable });
        }
        if env(crate::at_rest::secret_source::SECRET_VALUE_VAR).is_some() {
            return Err(ConfigFileError::StorageSecretInEnvironment);
        }
        let storage_secret = env(crate::at_rest::secret_source::SECRET_FILE_VAR)
            .map(|path| crate::at_rest::StorageSecret::read_file(Path::new(&path)))
            .transpose()?;
        Ok(ExecutorSecrets {
            storage_secret,
            admin_credential: secret_from_env(
                &env,
                Some("AD4M_ADMIN_CREDENTIAL"),
                "AD4M_ADMIN_CREDENTIAL_FILE",
                None,
            )?
            .map(Secret::from),
            smtp_password: secret_from_env(
                &env,
                Some("AD4M_SMTP_PASSWORD"),
                "AD4M_SMTP_PASSWORD_FILE",
                smtp_password_file,
            )?,
            unlock_passphrase: secret_from_env(&env, None, "AD4M_UNLOCK_PASSPHRASE_FILE", None)?,
        })
    }
}

fn secret_from_env(
    env: &impl Fn(&str) -> Option<String>,
    value_var: Option<&str>,
    file_var: &str,
    config_file_path: Option<&str>,
) -> Result<Option<String>, ConfigFileError> {
    let value = value_var.and_then(env);
    let file = env(file_var);
    match (value, file) {
        (Some(_), Some(_)) => Err(ConfigFileError::ConflictingSecretSources {
            value_var: value_var.unwrap_or_default().to_string(),
            file_var: file_var.to_string(),
        }),
        (Some(value), None) if value.is_empty() => Err(ConfigFileError::EmptySecret {
            source: value_var.unwrap_or_default().to_string(),
        }),
        (Some(value), None) => Ok(Some(value)),
        (None, Some(path)) => read_secret_file(Path::new(&path)).map(Some),
        (None, None) => config_file_path
            .map(|path| read_secret_file(Path::new(path)))
            .transpose(),
    }
}

/// `std::env::var` as the lookup [`ExecutorSecrets::from_env`] takes, with one difference: a
/// custody credential variable ([`crate::config::CUSTODY_CREDENTIAL_VARIABLES`]) set to a
/// non-Unicode value reads as set (lossy), not as unset, so the start still refuses it. The
/// value of those variables is never used.
pub fn process_env(name: &str) -> Option<String> {
    if crate::config::CUSTODY_CREDENTIAL_VARIABLES.contains(&name) {
        return std::env::var_os(name).map(|value| value.to_string_lossy().into_owned());
    }
    std::env::var(name).ok()
}

/// Reads a secret from `path`, which must not be readable by group or
/// others. One trailing newline (`\n` or `\r\n`) is dropped, so
/// `echo secret > file` works; what is left must not be empty.
pub fn read_secret_file(path: &Path) -> Result<String, ConfigFileError> {
    let read_error = |error| ConfigFileError::Read {
        path: path.to_path_buf(),
        error,
    };
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = std::fs::metadata(path)
            .map_err(read_error)?
            .permissions()
            .mode()
            & 0o777;
        if mode & 0o077 != 0 {
            return Err(ConfigFileError::SecretFileMode {
                path: path.to_path_buf(),
                mode,
            });
        }
    }
    let mut secret = std::fs::read_to_string(path).map_err(read_error)?;
    if secret.ends_with('\n') {
        secret.pop();
        if secret.ends_with('\r') {
            secret.pop();
        }
    }
    if secret.is_empty() {
        return Err(ConfigFileError::EmptySecret {
            source: path.display().to_string(),
        });
    }
    Ok(secret)
}

/// A key's path in the file, `multi_user_config.tls_config.tls_prot`.
fn key_path(path: &serde_ignored::Path) -> String {
    use serde_ignored::Path;
    let join = |parent: &Path, key: &dyn fmt::Display| match key_path(parent) {
        parent if parent.is_empty() => key.to_string(),
        parent => format!("{parent}.{key}"),
    };
    match path {
        Path::Root => String::new(),
        Path::Seq { parent, index } => join(parent, index),
        Path::Map { parent, key } => join(parent, key),
        Path::Some { parent }
        | Path::NewtypeStruct { parent }
        | Path::NewtypeVariant { parent } => key_path(parent),
    }
}

/// The dotted path of the first string value in `value` that is empty or
/// only whitespace. `at` is the path of `value` itself.
fn first_blank_string(value: &serde_json::Value, at: &str) -> Option<String> {
    let join = |key: &dyn fmt::Display| match at {
        "" => key.to_string(),
        at => format!("{at}.{key}"),
    };
    match value {
        serde_json::Value::String(text) if text.trim().is_empty() => Some(at.to_string()),
        serde_json::Value::Object(object) => object
            .iter()
            .find_map(|(key, value)| first_blank_string(value, &join(key))),
        serde_json::Value::Array(items) => items
            .iter()
            .enumerate()
            .find_map(|(index, value)| first_blank_string(value, &join(&index))),
        _ => None,
    }
}

impl ExecutorConfigFile {
    pub fn load(path: &Path) -> Result<Self, ConfigFileError> {
        let text = std::fs::read_to_string(path).map_err(|error| ConfigFileError::Read {
            path: path.to_path_buf(),
            error,
        })?;
        Self::parse(&text).map_err(|error| error.at(path))
    }

    /// Parses a config file's text: [`INLINE_SECRETS`] first, then the
    /// shape, rejecting any key the types do not know, at any depth, then
    /// any empty or whitespace-only string value (an unset key keeps the
    /// executor's default, an empty one would not).
    pub fn parse(text: &str) -> Result<Self, ConfigFileError> {
        let unlocated = |error| ConfigFileError::Parse {
            path: PathBuf::new(),
            error,
        };
        let json: serde_json::Value = serde_json::from_str(text).map_err(unlocated)?;
        if let Some((_, message)) = INLINE_SECRETS
            .iter()
            .find(|(pointer, _)| json.pointer(pointer).is_some())
        {
            return Err(ConfigFileError::InlineSecret {
                path: PathBuf::new(),
                message,
            });
        }
        let blank = first_blank_string(&json, "");
        // serde's shape error quotes the value; for ICE servers that may be a credential.
        let ice_servers_misshaped = json
            .get("sfu_ice_servers")
            .is_some_and(|servers| Option::<Vec<IceServerSetting>>::deserialize(servers).is_err());
        let mut unknown = None;
        let file = serde_ignored::deserialize(json, |path| {
            unknown.get_or_insert_with(|| key_path(&path));
        })
        .map_err(|error| match ice_servers_misshaped {
            true => ConfigFileError::IceServersShape {
                path: PathBuf::new(),
            },
            false => unlocated(error),
        })?;
        if let Some(key) = unknown {
            return Err(ConfigFileError::UnknownKey {
                path: PathBuf::new(),
                key,
            });
        }
        match blank {
            Some(key) => Err(ConfigFileError::EmptyValue {
                path: PathBuf::new(),
                key,
            }),
            None => Ok(file),
        }
    }

    /// The executor config these settings and secrets describe. A key the
    /// file does not set stays unset, and `run` gives it its default (see
    /// [`Ad4mConfig::prepare`]); the TLS port defaults to `port + 1`.
    pub fn to_ad4m_config(&self, secrets: &ExecutorSecrets) -> Result<Ad4mConfig, ConfigFileError> {
        let ice_servers = || self.sfu_ice_servers.iter().flatten();
        if ice_servers()
            .flat_map(|server| &server.urls)
            .any(|url| url.contains('@'))
        {
            return Err(ConfigFileError::IceServerUrlUserinfo);
        }
        if ice_servers().any(|server| {
            server.secret.is_some() && (server.username.is_some() || server.credential.is_some())
        }) {
            return Err(ConfigFileError::IceServerSecretWithCredential);
        }
        let multi_user = self.multi_user_config.as_ref();

        let tls = match multi_user.and_then(|m| m.tls_config.as_ref()) {
            Some(tls) if tls.enabled => {
                let tls_port = match tls.tls_port {
                    Some(port) => port,
                    None => self
                        .port
                        .unwrap_or(DEFAULT_PORT)
                        .checked_add(1)
                        .ok_or(ConfigFileError::TlsPortOverflow)?,
                };
                Some(TlsConfig {
                    cert_file_path: tls.cert_file_path.clone(),
                    key_file_path: tls.key_file_path.clone(),
                    tls_port,
                })
            }
            _ => None,
        };

        let smtp_config = match multi_user.and_then(|m| m.smtp_config.as_ref()) {
            Some(smtp) => {
                let password = match (&secrets.smtp_password, smtp.enabled) {
                    (Some(password), _) => password.clone(),
                    (None, false) => String::new(),
                    (None, true) => return Err(ConfigFileError::MissingSmtpPassword),
                };
                Some(SmtpConfig {
                    enabled: smtp.enabled,
                    host: smtp.host.clone(),
                    port: smtp.port,
                    username: smtp.username.clone(),
                    password,
                    from_address: smtp.from_address.clone(),
                })
            }
            None => None,
        };

        Ok(Ad4mConfig {
            app_data_path: self.app_data_path.clone(),
            port: self.port,
            hc_admin_port: self.hc_admin_port,
            hc_app_port: self.hc_app_port,
            localhost: self.localhost,
            run_dapp_server: self.run_dapp_server,
            auto_permit_cap_requests: self.auto_permit_cap_requests,
            tls,
            enable_multi_user: multi_user.map(|m| m.enabled),
            smtp_config,
            log_config: self.log_config.clone(),
            enable_mcp: self.mcp_enabled,
            mcp_port: self.mcp_port,
            sfu_bind_addr: self.sfu_bind_addr.clone(),
            sfu_udp_port: self.sfu_udp_port,
            sfu_public_addr: self.sfu_public_addr.clone(),
            sfu_stun_server: self.sfu_stun_server.clone(),
            sfu_ice_servers: self.sfu_ice_servers.clone(),
            identity_store_url: self.identity.as_ref().and_then(|i| i.store_url.clone()),
            identity_store_keys: self.identity.as_ref().and_then(|i| i.store_keys.clone()),
            identity_allow_private_src: self.identity.as_ref().and_then(|i| i.allow_private_src),
            log_dir: self.log_dir.clone(),
            public_origins: self.public_origins.clone(),
            ai_settings: (self.ai_endpoints.is_some()
                || self.ai_models.is_some()
                || self.ai_defaults.is_some())
            .then(|| AiSettings {
                endpoints: self.ai_endpoints.clone().unwrap_or_default(),
                models: self.ai_models.clone().unwrap_or_default(),
                defaults: self.ai_defaults.clone().unwrap_or_default(),
            }),
            local_ai_dir: self.local_ai_dir.clone(),
            local_ai_autostart: self.local_ai_autostart,
            local_ai_device: self.local_ai_device,
            admin_credential: secrets.admin_credential.clone(),
            storage_secret: secrets.storage_secret.clone(),
            allow_secret_on_data_disk: self.allow_secret_on_data_disk,
            ..Ad4mConfig::unprepared()
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(json: &str) -> Result<ExecutorConfigFile, ConfigFileError> {
        ExecutorConfigFile::parse(json)
    }

    /// `log_dir` reaches the executor's config.
    #[test]
    fn log_dir_reaches_the_executor_config() {
        let config = parse(r#"{"log_dir": "/data/adam/logs"}"#)
            .unwrap()
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap();
        assert_eq!(config.log_dir.as_deref(), Some("/data/adam/logs"));
    }

    /// `identity.storeUrl` and `identity.storeKeys` reach the executor's config.
    #[test]
    fn identity_keys_reach_the_executor_config() {
        let file = parse(
            r#"{"identity": {"storeUrl": "http://127.0.0.1:8080",
                "storeKeys": ["z6MkA", "z6MkB"], "allowPrivateSrc": true}}"#,
        )
        .unwrap();
        let config = file.to_ad4m_config(&ExecutorSecrets::default()).unwrap();
        assert_eq!(
            config.identity_store_url.as_deref(),
            Some("http://127.0.0.1:8080")
        );
        assert_eq!(
            config.identity_store_keys,
            Some(vec!["z6MkA".to_string(), "z6MkB".to_string()])
        );
        assert_eq!(config.identity_allow_private_src, Some(true));
        assert!(parse(r#"{"identity": {"storeUrls": "x"}}"#).is_err());
        let unset = parse("{}")
            .unwrap()
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap();
        assert_eq!(unset.identity_store_url, None);
        assert_eq!(unset.identity_store_keys, None);
        assert_eq!(unset.identity_allow_private_src, None);
    }

    /// `public_origins` reaches the executor's config.
    #[test]
    fn public_origins_reach_the_executor_config() {
        let file = parse(r#"{"public_origins": ["https://ad4m.example.org"]}"#).unwrap();
        let config = file.to_ad4m_config(&ExecutorSecrets::default()).unwrap();
        assert_eq!(
            config.public_origins,
            Some(vec!["https://ad4m.example.org".to_string()])
        );
        let unset = parse("{}")
            .unwrap()
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap();
        assert_eq!(unset.public_origins, None);
    }

    /// The SFU keys an operator behind NAT sets reach the executor's config.
    #[test]
    fn sfu_keys_reach_the_executor_config() {
        let file = parse(
            r#"{"sfu_bind_addr": "192.168.0.10", "sfu_udp_port": 40000,
                "sfu_public_addr": "198.51.100.7", "sfu_stun_server": "stun.l.google.com:19302"}"#,
        )
        .unwrap();
        let config = file.to_ad4m_config(&ExecutorSecrets::default()).unwrap();
        assert_eq!(config.sfu_bind_addr.as_deref(), Some("192.168.0.10"));
        assert_eq!(config.sfu_udp_port, Some(40000));
        assert_eq!(config.sfu_public_addr.as_deref(), Some("198.51.100.7"));
        assert_eq!(
            config.sfu_stun_server.as_deref(),
            Some("stun.l.google.com:19302")
        );

        let unset = parse("{}")
            .unwrap()
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap();
        assert_eq!(unset.sfu_udp_port, None);
        assert_eq!(unset.sfu_public_addr, None);
    }

    /// `sfu_ice_servers` reaches the executor's config; a misspelt key inside a
    /// server entry is refused like any other, and so is a blank value.
    #[test]
    fn sfu_ice_servers_reach_the_executor_config() {
        let file = parse(
            r#"{"sfu_ice_servers": [
                {"urls": ["stun:stun.example.org:3478"]},
                {"urls": ["turn:turn.example.org:3478", "turns:turn.example.org:5349"],
                 "username": "caller", "credential": "turn-secret"}]}"#,
        )
        .unwrap();
        let config = file.to_ad4m_config(&ExecutorSecrets::default()).unwrap();
        assert_eq!(
            config.sfu_ice_servers,
            Some(vec![
                IceServerSetting {
                    urls: vec!["stun:stun.example.org:3478".into()],
                    username: None,
                    credential: None,
                    secret: None,
                },
                IceServerSetting {
                    urls: vec![
                        "turn:turn.example.org:3478".into(),
                        "turns:turn.example.org:5349".into(),
                    ],
                    username: Some("caller".into()),
                    credential: Some("turn-secret".into()),
                    secret: None,
                },
            ])
        );
        assert_eq!(
            parse("{}")
                .unwrap()
                .to_ad4m_config(&ExecutorSecrets::default())
                .unwrap()
                .sfu_ice_servers,
            None
        );

        let misspelt = parse(r#"{"sfu_ice_servers": [{"urls": ["turn:t"], "credentail": "c"}]}"#);
        assert!(
            matches!(misspelt, Err(ConfigFileError::UnknownKey { ref key, .. }) if key.contains("credentail")),
            "{misspelt:?}"
        );
        let blank = parse(r#"{"sfu_ice_servers": [{"urls": [" "]}]}"#);
        assert!(
            matches!(blank, Err(ConfigFileError::EmptyValue { .. })),
            "{blank:?}"
        );

        // The array quoted by mistake: the error names the key, never the credential.
        let quoted = parse(
            r#"{"sfu_ice_servers": "[{\"urls\":[\"turn:t\"],\"credential\":\"turn-secret\"}]"}"#,
        )
        .unwrap_err()
        .at(Path::new("/etc/ad4m.json"));
        assert!(
            matches!(quoted, ConfigFileError::IceServersShape { .. }),
            "{quoted:?}"
        );
        let shown = format!("{quoted} {quoted:?}");
        assert!(shown.contains("sfu_ice_servers"), "{shown}");
        assert!(!shown.contains("turn-secret"), "{shown}");

        // A relay quick-start's `turn:user:pass@host` URL: refused, the password never shown.
        let userinfo = parse(
            r#"{"sfu_ice_servers": [{"urls": ["turn:caller:turn-secret@turn.example.org:3478"]}]}"#,
        )
        .unwrap()
        .to_ad4m_config(&ExecutorSecrets::default())
        .unwrap_err();
        assert!(
            matches!(userinfo, ConfigFileError::IceServerUrlUserinfo),
            "{userinfo:?}"
        );
        let shown = format!("{userinfo} {userinfo:?}");
        assert!(!shown.contains("turn-secret"), "{shown}");
    }

    /// An entry may carry the relay's `secret` instead of `username` and
    /// `credential`; with either of them beside it the config is refused, and no
    /// error or `Debug` output holds the secret.
    #[test]
    fn an_ice_server_secret_is_accepted_alone_and_refused_beside_a_credential() {
        let convert = |json: &str| {
            parse(json)
                .unwrap()
                .to_ad4m_config(&ExecutorSecrets::default())
        };
        let accepted = r#"{"sfu_ice_servers": [
            {"urls": ["turns:turn.example.org:443"], "secret": "shared-relay-secret"}]}"#;
        let file = parse(accepted).unwrap();
        let config = convert(accepted).unwrap();
        let servers = config.sfu_ice_servers.as_ref().unwrap();
        assert_eq!(
            servers[0].secret.as_ref().unwrap().expose(),
            "shared-relay-secret"
        );
        for shown in [format!("{file:?}"), format!("{config:?}")] {
            assert!(!shown.contains("shared-relay-secret"), "{shown}");
        }

        for beside in [
            r#""username": "caller""#,
            r#""credential": "turn-password""#,
            r#""username": "caller", "credential": "turn-password""#,
        ] {
            let error = convert(&format!(
                r#"{{"sfu_ice_servers": [{{"urls": ["turn:t"], "secret": "shared-relay-secret", {beside}}}]}}"#
            ))
            .unwrap_err();
            assert!(
                matches!(error, ConfigFileError::IceServerSecretWithCredential),
                "{error:?}"
            );
            let shown = format!("{error} {error:?}");
            assert!(shown.contains("sfu_ice_servers"), "{shown}");
            assert!(!shown.contains("shared-relay-secret"), "{shown}");
            assert!(!shown.contains("turn-password"), "{shown}");
        }

        // A secret of the wrong type: the shape error names the key only.
        let misshaped =
            parse(r#"{"sfu_ice_servers": [{"urls": "turn:t", "secret": "shared-relay-secret"}]}"#)
                .unwrap_err();
        assert!(
            matches!(misshaped, ConfigFileError::IceServersShape { .. }),
            "{misshaped:?}"
        );
        let shown = format!("{misshaped} {misshaped:?}");
        assert!(!shown.contains("shared-relay-secret"), "{shown}");

        let blank = parse(r#"{"sfu_ice_servers": [{"urls": ["turn:t"], "secret": " "}]}"#);
        assert!(
            matches!(blank, Err(ConfigFileError::EmptyValue { .. })),
            "{blank:?}"
        );
    }

    /// The AI keys reach the executor config; a key itself has no place in the file.
    #[test]
    fn ai_keys_reach_the_executor_config_and_an_inline_key_is_refused() {
        let file = parse(
            r#"{"ai_endpoints": [{"name": "openai", "kind": "OPEN_AI",
                  "base_url": "https://api.openai.com/v1", "api_key_env": "OPENAI_API_KEY"}],
                "ai_models": [{"name": "gpt", "model_type": "LLM", "endpoint": "openai",
                  "remote_model": "gpt-5"}],
                "ai_defaults": {"llm": "gpt"}}"#,
        )
        .unwrap();
        let ai = file
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap()
            .ai_settings
            .expect("set");
        assert_eq!(
            ai.endpoints[0].api_key_env.as_deref(),
            Some("OPENAI_API_KEY")
        );
        assert_eq!(ai.models[0].endpoint, "openai");
        assert_eq!(ai.defaults.llm.as_deref(), Some("gpt"));
        assert!(parse("{}")
            .unwrap()
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap()
            .ai_settings
            .is_none());

        let inline = parse(
            r#"{"ai_endpoints": [{"name": "openai", "kind": "OPEN_AI",
                  "base_url": "https://api.openai.com/v1", "api_key": "sk-inline"}]}"#,
        );
        assert!(
            matches!(inline, Err(ConfigFileError::UnknownKey { ref key, .. }) if key.contains("api_key")),
            "{inline:?}"
        );
    }

    /// An endpoint URL with a user name or password in it is refused, naming the reason.
    #[test]
    fn an_ai_endpoint_url_with_credentials_is_refused() {
        let refused = parse(
            r#"{"ai_endpoints": [{"name": "openai", "kind": "OPEN_AI",
                  "base_url": "https://alice:hunter2@api.openai.com/v1"}]}"#,
        );
        let message = format!("{}", refused.unwrap_err());
        assert!(message.contains("user name or password"), "{message}");
        assert!(!message.contains("hunter2"), "{message}");
    }

    #[test]
    fn an_out_of_range_sfu_udp_port_is_refused() {
        assert!(parse(r#"{"sfu_udp_port": 70000}"#).is_err());
    }

    /// The local AI device is one of the backends a runtime build is made for.
    #[test]
    fn local_ai_device_names_a_backend_or_is_refused() {
        use crate::ai_service::local::hardware::Backend;
        for (name, backend) in [
            ("cpu", Backend::Cpu),
            ("cuda", Backend::Cuda),
            ("metal", Backend::Metal),
            ("vulkan", Backend::Vulkan),
            ("rocm", Backend::Rocm),
        ] {
            let config = parse(&format!(r#"{{"local_ai_device": "{name}"}}"#))
                .unwrap()
                .to_ad4m_config(&ExecutorSecrets::default())
                .unwrap();
            assert_eq!(config.local_ai_device, Some(backend), "{name}");
        }
        for wrong in [r#""gpu""#, r#""CUDA""#, r#""auto""#, "1"] {
            assert!(
                parse(&format!(r#"{{"local_ai_device": {wrong}}}"#)).is_err(),
                "{wrong} is not a device"
            );
        }
    }

    fn scratch_dir(name: &str) -> PathBuf {
        let dir =
            std::env::temp_dir().join(format!("ad4m-config-file-{}-{}", name, std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        std::fs::create_dir_all(&dir).unwrap();
        dir
    }

    #[cfg(unix)]
    fn write_secret(path: &Path, content: &str, mode: u32) {
        use std::os::unix::fs::PermissionsExt;
        std::fs::write(path, content).unwrap();
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(mode)).unwrap();
    }

    const SMTP_FILE: &str = r#"{
        "port": 12400,
        "multi_user_config": {
            "enabled": true,
            "tls_config": null,
            "smtp_config": {
                "enabled": true, "host": "smtp.example", "port": 465,
                "username": "ad4m@example", "from_address": "ad4m@example"
            }
        }
    }"#;

    /// The launcher (`ui/src-tauri`, whose own tests CI does not run) reads
    /// `multi_user_config` and both `tls_config` keys of
    /// `launcher-state.json` through these types. This is that file's
    /// shape on a running node, SMTP password encrypted, values made up.
    #[test]
    fn the_shared_types_read_the_launcher_state_shape() {
        let launcher_state: serde_json::Value = serde_json::from_str(
            r#"{
                "agent_list": [{"name": "Main Net", "path": "/home/op/.ad4m", "bootstrap": null}],
                "selected_agent": {"name": "Main Net", "path": "/home/op/.ad4m", "bootstrap": null},
                "log_config": {"rust_executor": "info", "holochain": "warn"},
                "tls_config": {"enabled": true, "cert_file_path": "/c", "key_file_path": "/k",
                               "tls_port": 12100},
                "multi_user_config": {
                    "enabled": true,
                    "smtp_config": {"host": "smtp.example.org", "port": 465, "username": "u",
                                    "password": "bm9uY2VjaXBoZXJ0ZXh0", "from_address": "f"},
                    "tls_config": {"enabled": true, "cert_file_path": "/c", "key_file_path": "/k",
                                   "tls_port": 12100}
                },
                "mcp_enabled": true,
                "mcp_port": 3001
            }"#,
        )
        .unwrap();
        let multi_user: MultiUserSettings<serde_json::Value> =
            serde_json::from_value(launcher_state["multi_user_config"].clone()).unwrap();
        assert!(multi_user.enabled);
        assert_eq!(multi_user.tls_config.unwrap().tls_port, Some(12100));
        let legacy: TlsSettings =
            serde_json::from_value(launcher_state["tls_config"].clone()).unwrap();
        assert_eq!(legacy.cert_file_path, "/c");
        let log_config: HashMap<String, String> =
            serde_json::from_value(launcher_state["log_config"].clone()).unwrap();
        assert_eq!(log_config["holochain"], "warn");
    }

    /// `launcher-state.json` written by a later launcher may carry keys this
    /// version does not know. The launcher must still read it: a failed
    /// parse makes `LauncherState::load` fall back to the default state,
    /// and the next save overwrites the file.
    #[test]
    fn the_shared_types_accept_keys_they_do_not_know() {
        let multi_user: MultiUserSettings<serde_json::Value> = serde_json::from_str(
            r#"{"enabled": true, "smtp_config": null, "future_key": 1,
                "tls_config": {"enabled": true, "cert_file_path": "/c", "key_file_path": "/k",
                               "tls_port": 12100, "future_tls_key": "x"}}"#,
        )
        .expect("unknown multi_user_config keys are ignored");
        assert_eq!(multi_user.tls_config.unwrap().tls_port, Some(12100));
    }

    #[test]
    fn an_unknown_nested_key_in_the_config_file_is_rejected() {
        for (json, key) in [
            (
                r#"{"multi_user_config": {"enabled": true, "tls": null}}"#,
                "multi_user_config.tls",
            ),
            (
                r#"{"multi_user_config": {"enabled": true, "tls_config":
                    {"enabled": false, "cert_file_path": "", "key_file_path": "",
                     "tls_prot": 1}}}"#,
                "multi_user_config.tls_config.tls_prot",
            ),
            (
                &SMTP_FILE.replace(r#""port": 465,"#, r#""port": 465, "hots": "x","#),
                "multi_user_config.smtp_config.hots",
            ),
        ] {
            let err = parse(json).unwrap_err().to_string();
            assert!(err.contains(&format!("unknown key `{key}`")), "{err}");
        }
    }

    /// `"app_data_path": ""` would parse and keep the executor's default
    /// unapplied (`prepare()` fills in only `None`), so an empty or
    /// whitespace-only string is an error that names its key, at any depth.
    #[test]
    fn an_empty_or_whitespace_only_string_value_is_rejected() {
        let tls = |cert: &str| {
            format!(
                r#"{{"multi_user_config": {{"enabled": true, "smtp_config": null,
                    "tls_config": {{"enabled": true, "cert_file_path": "{cert}",
                                   "key_file_path": "/k", "tls_port": null}}}}}}"#
            )
        };
        for blank in ["", " ", "\t", " \n "] {
            let blank_json = serde_json::to_string(blank).unwrap();
            for (json, key) in [
                (
                    format!(r#"{{"app_data_path": {blank_json}}}"#),
                    "app_data_path",
                ),
                (
                    tls(blank_json.trim_matches('"')),
                    "multi_user_config.tls_config.cert_file_path",
                ),
                (
                    SMTP_FILE.replace(r#""smtp.example""#, &blank_json),
                    "multi_user_config.smtp_config.host",
                ),
                (
                    format!(r#"{{"log_config": {{"holochain": {blank_json}}}}}"#),
                    "log_config.holochain",
                ),
            ] {
                let err = parse(&json)
                    .err()
                    .unwrap_or_else(|| panic!("{key} = {blank:?} parsed"))
                    .to_string();
                assert!(
                    err.contains(&format!("`{key}`")),
                    "{key} = {blank:?}: {err}"
                );
                assert!(err.contains("empty"), "{key} = {blank:?}: {err}");
            }
        }
        assert!(parse(&tls("/c")).is_ok());
    }

    #[test]
    fn an_inline_smtp_password_is_rejected() {
        let err = parse(&SMTP_FILE.replace(r#""port": 465,"#, r#""port": 465, "password": "x","#))
            .unwrap_err()
            .to_string();
        assert!(err.contains("smtp_config.password is not allowed"), "{err}");
    }

    #[test]
    fn an_inline_admin_credential_is_rejected() {
        let err = parse(r#"{"admin_credential": "x"}"#)
            .unwrap_err()
            .to_string();
        assert!(err.contains("admin_credential is not allowed"), "{err}");
    }

    /// The custody credential is no config key: it comes only from stdin. A pasted one stops
    /// the start with the reason, and `runtime.config` leaves it out of its echo.
    #[test]
    fn an_inline_custody_credential_is_rejected_and_never_echoed() {
        let err = parse(r#"{"custody_credential": "pasted-custody"}"#)
            .unwrap_err()
            .to_string();
        assert!(err.contains("custody_credential is not allowed"), "{err}");
        assert!(err.contains("stdin"), "{err}");
        assert!(!err.contains("pasted-custody"), "{err}");

        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("config.json");
        std::fs::write(
            &file,
            r#"{"port": 4000, "custody_credential": "pasted-custody"}"#,
        )
        .unwrap();
        let echoed = crate::config_rpc::runtime_config(Some(&file), &[]).unwrap();
        assert!(!echoed.values.contains_key("custody_credential"));
        assert_eq!(echoed.values["port"], 4000);

        // The spelling of the executor's own JSON config is refused and left out as well.
        let err = parse(r#"{"custodyCredential": "pasted-custody"}"#)
            .unwrap_err()
            .to_string();
        assert!(err.contains("custody_credential is not allowed"), "{err}");
        assert!(!err.contains("pasted-custody"), "{err}");
        std::fs::write(
            &file,
            r#"{"port": 4000, "custodyCredential": "pasted-custody"}"#,
        )
        .unwrap();
        let echoed = crate::config_rpc::runtime_config(Some(&file), &[]).unwrap();
        assert!(!echoed.values.contains_key("custodyCredential"));
        assert_eq!(echoed.values["port"], 4000);
    }

    /// A storage secret pasted into the config file stops the start, names where it belongs,
    /// and is never echoed.
    #[test]
    fn a_config_file_carrying_the_storage_secret_is_refused() {
        let err = parse(&format!(r#"{{"storage_secret": "{}"}}"#, "ab".repeat(32)))
            .unwrap_err()
            .to_string();
        assert!(err.contains("storage_secret is not allowed"), "{err}");
        assert!(err.contains("AD4M_STORAGE_SECRET_FILE"), "{err}");
        assert!(!err.contains("abab"), "{err}");
    }

    /// The storage secret comes from `AD4M_STORAGE_SECRET_FILE`, never from a variable that
    /// holds it; `allow_secret_on_data_disk` and the secret reach the executor's config.
    #[cfg(unix)]
    #[test]
    fn the_storage_secret_comes_from_its_file_and_not_the_environment() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("storage-secret");
        write_secret(&path, &format!("{}\n", "0f".repeat(32)), 0o600);
        let file = parse(r#"{"allow_secret_on_data_disk": true}"#).unwrap();
        let path_text = path.to_string_lossy().into_owned();
        let env = |name: &str| (name == "AD4M_STORAGE_SECRET_FILE").then(|| path_text.clone());
        let secrets = ExecutorSecrets::from_env(env, &file).unwrap();
        let secret = secrets.storage_secret.as_ref().expect("read from the file");
        assert_eq!(secret.bytes(), &[0x0f; 32]);
        assert_eq!(secret.file.as_deref(), Some(path.as_path()));
        assert!(!format!("{secrets:?}").contains("0f0f"));
        let config = file.to_ad4m_config(&secrets).unwrap();
        assert_eq!(config.allow_secret_on_data_disk, Some(true));
        assert!(config.storage_secret.is_some());
        let json = serde_json::to_string(&config).unwrap();
        assert!(!json.contains("storageSecret"), "never serialised: {json}");

        let env = |name: &str| (name == "AD4M_STORAGE_SECRET").then(|| "0f".repeat(32));
        let err = ExecutorSecrets::from_env(env, &file).unwrap_err();
        assert!(matches!(err, ConfigFileError::StorageSecretInEnvironment));
        assert!(
            err.to_string().contains("AD4M_STORAGE_SECRET_FILE"),
            "{err}"
        );

        write_secret(&path, "not hex at all\n", 0o600);
        let env = |name: &str| (name == "AD4M_STORAGE_SECRET_FILE").then(|| path_text.clone());
        let err = ExecutorSecrets::from_env(env, &file)
            .unwrap_err()
            .to_string();
        assert!(err.contains("64 hex"), "{err}");
        assert!(!err.contains("not hex at all"), "{err}");
    }

    #[test]
    fn an_unknown_key_is_rejected() {
        let err = parse(r#"{"mcp_prot": 3003}"#).unwrap_err().to_string();
        assert!(err.contains("unknown key `mcp_prot`"), "{err}");
    }

    #[test]
    fn smtp_settings_and_the_password_reach_ad4m_config() {
        let file = parse(SMTP_FILE).unwrap();
        let secrets = ExecutorSecrets {
            smtp_password: Some("pw".into()),
            ..Default::default()
        };
        let config = file.to_ad4m_config(&secrets).unwrap();
        let smtp = config.smtp_config.expect("smtp_config is set");
        assert_eq!(
            (
                smtp.enabled,
                smtp.host.as_str(),
                smtp.port,
                smtp.password.as_str()
            ),
            (true, "smtp.example", 465, "pw")
        );
        assert_eq!(config.enable_multi_user, Some(true));
        assert_eq!(config.port, Some(12400));
    }

    #[test]
    fn enabled_smtp_without_a_password_is_an_error() {
        let file = parse(SMTP_FILE).unwrap();
        assert!(matches!(
            file.to_ad4m_config(&ExecutorSecrets::default()),
            Err(ConfigFileError::MissingSmtpPassword)
        ));
    }

    #[test]
    fn the_tls_port_defaults_to_the_main_port_plus_one() {
        let file = parse(
            r#"{"port": 12400, "multi_user_config": {"enabled": false, "smtp_config": null,
                "tls_config": {"enabled": true, "cert_file_path": "c", "key_file_path": "k",
                               "tls_port": null}}}"#,
        )
        .unwrap();
        let tls = file
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap()
            .tls
            .unwrap();
        assert_eq!(tls.tls_port, 12401);

        let mut disabled = file.clone();
        disabled
            .multi_user_config
            .as_mut()
            .unwrap()
            .tls_config
            .as_mut()
            .unwrap()
            .enabled = false;
        assert!(disabled
            .to_ad4m_config(&ExecutorSecrets::default())
            .unwrap()
            .tls
            .is_none());
    }

    #[cfg(unix)]
    #[test]
    fn a_secret_file_readable_by_others_is_rejected() {
        let dir = scratch_dir("mode");
        let path = dir.join("secret");
        for mode in [0o644, 0o640, 0o604, 0o660] {
            write_secret(&path, "s3cret\n", mode);
            let err = read_secret_file(&path).unwrap_err();
            assert!(
                matches!(err, ConfigFileError::SecretFileMode { mode: m, .. } if m == mode),
                "{mode:o}: {err}"
            );
            assert!(!err.to_string().contains("s3cret"));
        }
        for mode in [0o600, 0o400] {
            write_secret(&path, "s3cret\n", mode);
            assert_eq!(read_secret_file(&path).unwrap(), "s3cret", "{mode:o}");
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_secret_file_loses_exactly_one_trailing_newline() {
        let dir = scratch_dir("newline");
        let path = dir.join("secret");
        for (content, expected) in [
            ("a", "a"),
            ("a\n", "a"),
            ("a\r\n", "a"),
            ("a\n\n", "a\n"),
            (" a \n", " a "),
        ] {
            write_secret(&path, content, 0o600);
            assert_eq!(read_secret_file(&path).unwrap(), expected, "{content:?}");
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    /// An empty admin credential matches the empty token an unauthenticated
    /// client sends, so an empty secret is an error wherever it is read.
    #[cfg(unix)]
    #[test]
    fn an_empty_secret_is_an_error() {
        let dir = scratch_dir("empty");
        let path = dir.join("secret");
        for content in ["", "\n", "\r\n"] {
            write_secret(&path, content, 0o600);
            let err = read_secret_file(&path)
                .err()
                .unwrap_or_else(|| panic!("{content:?} is not a secret"));
            assert!(err.to_string().contains("is empty"), "{err}");
        }

        let file = ExecutorConfigFile::default();
        let path = path.to_string_lossy().into_owned();
        for (var, value) in [
            ("AD4M_ADMIN_CREDENTIAL_FILE", path.as_str()),
            ("AD4M_ADMIN_CREDENTIAL", ""),
            ("AD4M_SMTP_PASSWORD", ""),
            ("AD4M_UNLOCK_PASSPHRASE_FILE", path.as_str()),
        ] {
            let env = |name: &str| (name == var).then(|| value.to_string());
            let err = ExecutorSecrets::from_env(env, &file)
                .err()
                .unwrap_or_else(|| panic!("empty {var} is accepted"));
            assert!(err.to_string().contains("is empty"), "{var}: {err}");
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn secrets_come_from_the_environment_before_the_config_file() {
        let dir = scratch_dir("env");
        let from_config = dir.join("smtp-from-config");
        let from_env = dir.join("smtp-from-env");
        let unlock = dir.join("unlock");
        write_secret(&from_config, "config-pw\n", 0o600);
        write_secret(&from_env, "env-file-pw\n", 0o400);
        write_secret(&unlock, "passphrase\n", 0o600);
        let mut file = parse(SMTP_FILE).unwrap();
        file.multi_user_config
            .as_mut()
            .unwrap()
            .smtp_config
            .as_mut()
            .unwrap()
            .password_file = Some(from_config.to_string_lossy().into_owned());

        let env_of = |vars: Vec<(&'static str, String)>| {
            move |name: &str| {
                vars.iter()
                    .find(|(k, _)| *k == name)
                    .map(|(_, v)| v.clone())
            }
        };

        let secrets = ExecutorSecrets::from_env(env_of(vec![]), &file).unwrap();
        assert_eq!(secrets.smtp_password.as_deref(), Some("config-pw"));
        assert!(secrets.admin_credential.is_none());
        assert_eq!(secrets.unlock_passphrase, None);

        // The custody credential never comes from the environment: either variable set is an
        // error that names it, and never echoes the value.
        for variable in crate::config::CUSTODY_CREDENTIAL_VARIABLES {
            let error =
                ExecutorSecrets::from_env(env_of(vec![(variable, "custody".to_string())]), &file)
                    .expect_err("the custody credential in the environment is refused");
            let message = error.to_string();
            assert!(message.contains(variable), "{message}");
            assert!(message.contains("first line of stdin"), "{message}");
            assert!(!message.contains("\"custody\""), "{message}");
        }

        // A non-Unicode value is still a set variable.
        #[cfg(unix)]
        {
            use std::os::unix::ffi::OsStrExt;
            for variable in crate::config::CUSTODY_CREDENTIAL_VARIABLES {
                std::env::set_var(variable, std::ffi::OsStr::from_bytes(b"cus\xFFtody"));
                let error = ExecutorSecrets::from_env(process_env, &file);
                std::env::remove_var(variable);
                let message = error
                    .expect_err("a non-Unicode custody variable is refused")
                    .to_string();
                assert!(message.contains(variable), "{message}");
            }
        }

        let path = |p: &PathBuf| p.to_string_lossy().into_owned();
        let secrets = ExecutorSecrets::from_env(
            env_of(vec![
                ("AD4M_SMTP_PASSWORD_FILE", path(&from_env)),
                ("AD4M_UNLOCK_PASSPHRASE_FILE", path(&unlock)),
                ("AD4M_ADMIN_CREDENTIAL_FILE", path(&unlock)),
            ]),
            &file,
        )
        .unwrap();
        assert_eq!(secrets.smtp_password.as_deref(), Some("env-file-pw"));
        assert_eq!(secrets.unlock_passphrase.as_deref(), Some("passphrase"));
        assert!(secrets
            .admin_credential
            .as_ref()
            .is_some_and(|c| c.expose_for_compare("passphrase")));

        let secrets = ExecutorSecrets::from_env(
            env_of(vec![("AD4M_SMTP_PASSWORD", "env-pw".to_string())]),
            &file,
        )
        .unwrap();
        assert_eq!(secrets.smtp_password.as_deref(), Some("env-pw"));

        let err = ExecutorSecrets::from_env(
            env_of(vec![
                ("AD4M_SMTP_PASSWORD", "env-pw".to_string()),
                ("AD4M_SMTP_PASSWORD_FILE", path(&from_env)),
            ]),
            &file,
        )
        .unwrap_err();
        assert!(matches!(
            err,
            ConfigFileError::ConflictingSecretSources { .. }
        ));

        let debug = format!("{secrets:?}");
        assert!(!debug.contains("env-pw"), "{debug}");
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
