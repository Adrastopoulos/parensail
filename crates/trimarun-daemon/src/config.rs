use std::collections::HashMap;
use std::fs;
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use trimarun_protocol::{EffortLevel, HarnessId, PermissionMode};

use crate::gateway::GatewayProfileConfig;

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct HarnessProfileConfig {
    pub executable: Option<String>,
    pub args: Option<Vec<String>>,
    /// Direct static base URL (e.g. `http://127.0.0.1:8785`) or omitted for native sign-in.
    pub base_url: Option<String>,
    /// Optional reference to a named entry under `[gateways.<name>]` for dynamic auth proxying.
    pub gateway: Option<String>,
    pub api_key_env: Option<String>,
    pub api_key_file: Option<String>,
    pub model: Option<String>,
    pub effort: Option<EffortLevel>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MobileConfig {
    #[serde(default)]
    pub enabled: bool,
    #[serde(default)]
    pub bind_addr: Option<String>,
    #[serde(default = "default_mobile_port")]
    pub port: u16,
    #[serde(default)]
    pub public_host: Option<String>,
}

fn default_mobile_port() -> u16 {
    7842
}

impl Default for MobileConfig {
    fn default() -> Self {
        Self {
            enabled: false,
            bind_addr: None,
            port: default_mobile_port(),
            public_host: None,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TrimarunConfig {
    #[serde(default = "default_data_dir")]
    pub data_dir: PathBuf,
    #[serde(default)]
    pub tcp_addr: Option<String>,
    #[serde(default)]
    pub mobile: MobileConfig,
    #[serde(default = "default_harness")]
    pub default_harness: HarnessId,
    #[serde(default = "default_mode")]
    pub default_mode: PermissionMode,
    #[serde(default)]
    pub gateways: HashMap<String, GatewayProfileConfig>,
    #[serde(default)]
    pub profiles: HashMap<HarnessId, HarnessProfileConfig>,
}

fn default_harness() -> HarnessId {
    HarnessId::Claude
}

fn default_mode() -> PermissionMode {
    PermissionMode::Workspace
}

pub fn default_data_dir() -> PathBuf {
    if let Ok(custom) = std::env::var("TRIMARUN_DATA_DIR")
        && !custom.trim().is_empty()
    {
        return PathBuf::from(custom);
    }
    dirs::data_local_dir()
        .unwrap_or_else(|| {
            dirs::home_dir()
                .unwrap_or_else(|| PathBuf::from("/tmp"))
                .join(".local/share")
        })
        .join("trimarun")
}

pub fn default_config_path() -> PathBuf {
    if let Ok(custom) = std::env::var("TRIMARUN_CONFIG")
        && !custom.trim().is_empty()
    {
        return PathBuf::from(custom);
    }
    let dir = dirs::config_dir()
        .unwrap_or_else(|| {
            dirs::home_dir()
                .unwrap_or_else(|| PathBuf::from("/tmp"))
                .join(".config")
        })
        .join("trimarun");
    let toml_path = dir.join("config.toml");
    if toml_path.exists() {
        return toml_path;
    }
    let json_path = dir.join("config.json");
    if json_path.exists() {
        return json_path;
    }
    toml_path
}

impl Default for TrimarunConfig {
    fn default() -> Self {
        let mut profiles = HashMap::new();
        profiles.insert(HarnessId::Claude, HarnessProfileConfig::default());
        profiles.insert(HarnessId::Codex, HarnessProfileConfig::default());
        profiles.insert(
            HarnessId::Agy,
            HarnessProfileConfig {
                args: Some(vec!["acp".to_string()]),
                ..Default::default()
            },
        );
        Self {
            data_dir: default_data_dir(),
            tcp_addr: None,
            mobile: MobileConfig::default(),
            default_harness: HarnessId::Claude,
            default_mode: PermissionMode::Workspace,
            gateways: HashMap::new(),
            profiles,
        }
    }
}

impl TrimarunConfig {
    pub fn load(path: Option<&Path>) -> Result<Self> {
        let config_path = path.map(PathBuf::from).unwrap_or_else(default_config_path);
        let mut cfg = if config_path.exists() {
            let text = fs::read_to_string(&config_path)
                .with_context(|| format!("failed to read config at {}", config_path.display()))?;
            let is_json = config_path
                .extension()
                .and_then(|e| e.to_str())
                .is_some_and(|e| e.eq_ignore_ascii_case("json"));
            if is_json {
                serde_json::from_str::<TrimarunConfig>(&text)
                    .with_context(|| format!("invalid JSON in {}", config_path.display()))?
            } else {
                toml::from_str::<TrimarunConfig>(&text)
                    .with_context(|| format!("invalid TOML in {}", config_path.display()))?
            }
        } else {
            TrimarunConfig::default()
        };

        if let Ok(dir) = std::env::var("TRIMARUN_DATA_DIR")
            && !dir.trim().is_empty()
        {
            cfg.data_dir = PathBuf::from(dir);
        }
        if let Ok(addr) = std::env::var("TRIMARUN_TCP_ADDR")
            && !addr.trim().is_empty()
        {
            cfg.tcp_addr = Some(addr);
        }
        if let Ok(h) = std::env::var("TRIMARUN_HARNESS")
            && let Some(id) = HarnessId::parse(&h)
        {
            cfg.default_harness = id;
        }
        if let Ok(m) = std::env::var("TRIMARUN_MODE")
            && let Some(mode) = PermissionMode::parse(&m)
        {
            cfg.default_mode = mode;
        }
        if let Ok(url) = std::env::var("TRIMARUN_CLAUDE_BASE_URL")
            && !url.trim().is_empty()
        {
            cfg.profiles.entry(HarnessId::Claude).or_default().base_url = Some(url);
        }
        if let Ok(url) = std::env::var("TRIMARUN_CODEX_BASE_URL")
            && !url.trim().is_empty()
        {
            cfg.profiles.entry(HarnessId::Codex).or_default().base_url = Some(url);
        }
        if let Ok(v) = std::env::var("TRIMARUN_MOBILE")
            && matches!(v.trim(), "1" | "true" | "yes" | "on")
        {
            cfg.mobile.enabled = true;
        }
        if let Ok(b) = std::env::var("TRIMARUN_MOBILE_BIND")
            && !b.trim().is_empty()
        {
            cfg.mobile.bind_addr = Some(b);
        }
        if let Ok(p) = std::env::var("TRIMARUN_MOBILE_PORT")
            && let Ok(port) = p.trim().parse::<u16>()
        {
            cfg.mobile.port = port;
        }
        if let Ok(h) = std::env::var("TRIMARUN_MOBILE_HOST")
            && !h.trim().is_empty()
        {
            cfg.mobile.public_host = Some(h);
        }
        cfg.profiles.entry(HarnessId::Claude).or_default();
        cfg.profiles.entry(HarnessId::Codex).or_default();
        cfg.profiles
            .entry(HarnessId::Agy)
            .or_insert_with(|| HarnessProfileConfig {
                args: Some(vec!["acp".to_string()]),
                ..Default::default()
            });

        fs::create_dir_all(&cfg.data_dir)?;
        let _ = fs::set_permissions(&cfg.data_dir, fs::Permissions::from_mode(0o700));
        Ok(cfg)
    }

    pub fn socket_path(&self) -> PathBuf {
        self.data_dir.join("trimarund.sock")
    }

    pub fn db_path(&self) -> PathBuf {
        self.data_dir.join("trimarun.sqlite")
    }

    pub fn worktrees_dir(&self) -> PathBuf {
        self.data_dir.join("worktrees")
    }

    pub fn mobile_token_path(&self) -> PathBuf {
        self.data_dir.join("mobile.token")
    }

    pub fn plugins_dir(&self) -> PathBuf {
        if let Ok(custom) = std::env::var("TRIMARUN_PLUGINS_DIR")
            && !custom.trim().is_empty()
        {
            return PathBuf::from(custom);
        }
        trimarun_plugins::PluginManager::default_plugins_dir()
    }

    pub fn profile(&self, harness: HarnessId) -> HarnessProfileConfig {
        self.profiles.get(&harness).cloned().unwrap_or_default()
    }
}

pub fn efforts_for(harness: HarnessId) -> Vec<EffortLevel> {
    match harness {
        HarnessId::Claude | HarnessId::Agy => vec![
            EffortLevel::Low,
            EffortLevel::Medium,
            EffortLevel::High,
            EffortLevel::XHigh,
            EffortLevel::Max,
        ],
        HarnessId::Codex => vec![
            EffortLevel::Low,
            EffortLevel::Medium,
            EffortLevel::High,
            EffortLevel::XHigh,
        ],
    }
}

fn is_executable(path: &Path) -> bool {
    match fs::metadata(path) {
        Ok(meta) => meta.is_file() && (meta.permissions().mode() & 0o111 != 0),
        Err(_) => false,
    }
}

pub fn expand_tilde(path: &str) -> PathBuf {
    if let Some(rest) = path.strip_prefix("~/")
        && let Some(home) = dirs::home_dir()
    {
        return home.join(rest);
    }
    PathBuf::from(path)
}

pub fn find_executable(binary_name: &str, configured: Option<&str>) -> Option<PathBuf> {
    if let Some(explicit) = configured {
        let p = expand_tilde(explicit);
        return if is_executable(&p) { Some(p) } else { None };
    }
    let mut dirs_to_search: Vec<PathBuf> = Vec::new();
    if let Ok(path_env) = std::env::var("PATH") {
        for part in path_env.split(':') {
            if !part.is_empty() {
                dirs_to_search.push(PathBuf::from(part));
            }
        }
    }
    if let Some(home) = dirs::home_dir() {
        dirs_to_search.push(home.join(".local/bin"));
        dirs_to_search.push(home.join(".cargo/bin"));
    }
    dirs_to_search.push(PathBuf::from("/opt/homebrew/bin"));
    dirs_to_search.push(PathBuf::from("/usr/local/bin"));

    for dir in dirs_to_search {
        let candidate = dir.join(binary_name);
        if is_executable(&candidate) {
            return Some(candidate);
        }
    }
    None
}

pub fn resolve_api_key(profile: &HarnessProfileConfig) -> Option<String> {
    if let Some(env_name) = &profile.api_key_env
        && let Ok(val) = std::env::var(env_name)
    {
        let trimmed = val.trim().to_string();
        if !trimmed.is_empty() {
            return Some(trimmed);
        }
    }
    if let Some(file_path) = &profile.api_key_file {
        let p = expand_tilde(file_path);
        if let Ok(content) = fs::read_to_string(p) {
            let trimmed = content.trim().to_string();
            if !trimmed.is_empty() {
                return Some(trimmed);
            }
        }
    }
    None
}
