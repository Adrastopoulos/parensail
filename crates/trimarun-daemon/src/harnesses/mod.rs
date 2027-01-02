pub mod acp;
pub mod acp_client;
pub mod claude;
pub mod claude_events;
pub mod codex;
pub mod codex_events;
pub mod custom;
pub mod driver;
pub mod process_group;

use std::path::{Path, PathBuf};

use anyhow::{Result, anyhow};
use trimarun_protocol::{HarnessId, HarnessInfo};

use crate::config::{
    HarnessProfileConfig, TrimarunConfig, efforts_for, find_executable, resolve_api_key,
};

pub use driver::{
    ApprovalPrompt, BoxFuture, HarnessDriver, LiveHarnessDriver, SteerCommand, ToolEvent,
    TurnOutcome, TurnRequest, TurnSink,
};

pub fn binary_name(harness: HarnessId) -> &'static str {
    match harness {
        HarnessId::Claude => "claude",
        HarnessId::Codex => "codex",
        HarnessId::Agy => "agy",
    }
}

pub fn scope_key(
    cwd: &Path,
    harness: HarnessId,
    base_url: Option<&str>,
    executable: &Path,
) -> String {
    let raw = format!(
        "{}|{}|{}|{}",
        cwd.to_string_lossy(),
        harness.as_str(),
        base_url.unwrap_or("native"),
        executable.to_string_lossy()
    );
    uuid::Uuid::new_v5(&uuid::Uuid::NAMESPACE_URL, raw.as_bytes()).to_string()
}

pub fn agent_home_dir(
    cfg: &TrimarunConfig,
    harness: HarnessId,
    base_url: Option<&str>,
    aside: bool,
) -> Result<PathBuf> {
    if base_url.is_none() {
        let home = dirs::home_dir().ok_or_else(|| anyhow!("cannot determine home directory"))?;
        return Ok(home);
    }
    if aside {
        let dir = cfg
            .data_dir
            .join("scratch")
            .join(format!("aside-{}", uuid::Uuid::new_v4()));
        std::fs::create_dir_all(&dir)?;
        return Ok(dir);
    }
    let key = uuid::Uuid::new_v5(
        &uuid::Uuid::NAMESPACE_URL,
        format!("{}|{}", harness.as_str(), base_url.unwrap_or("")).as_bytes(),
    );
    let dir = cfg
        .data_dir
        .join("clients")
        .join(format!("{}-{key}", harness.as_str()));
    std::fs::create_dir_all(&dir)?;
    Ok(dir)
}

pub fn resolve_harness_profile(
    cfg: &TrimarunConfig,
    harness: HarnessId,
) -> Result<(PathBuf, HarnessProfileConfig, Option<String>)> {
    let profile = cfg.profile(harness);
    let exe = find_executable(binary_name(harness), profile.executable.as_deref()).ok_or_else(
        || {
            anyhow!(
                "{} (`{}`) is not installed or not executable. Install it or set profiles.{}.executable.",
                harness.title(),
                binary_name(harness),
                harness.as_str()
            )
        },
    )?;
    let api_key = resolve_api_key(&profile);
    Ok((exe, profile, api_key))
}

async fn probe_version(exe: &Path) -> Option<String> {
    let output = tokio::time::timeout(
        std::time::Duration::from_secs(3),
        tokio::process::Command::new(exe).arg("--version").output(),
    )
    .await
    .ok()?
    .ok()?;
    if !output.status.success() {
        return None;
    }
    let text = String::from_utf8_lossy(&output.stdout);
    text.lines().next().map(|l| l.trim().to_string())
}

pub async fn detect_harnesses(cfg: &TrimarunConfig) -> Vec<HarnessInfo> {
    let mut infos = Vec::new();
    for id in HarnessId::all() {
        let profile = cfg.profile(id);
        let exe = find_executable(binary_name(id), profile.executable.as_deref());
        let version = match &exe {
            Some(p) => probe_version(p).await,
            None => None,
        };
        let default_model = profile
            .model
            .clone()
            .unwrap_or_else(|| "default".to_string());
        let api_key = resolve_api_key(&profile);
        let mut models = default_models_for(id, &default_model);
        if let Some(ref url) = profile.base_url {
            let discovered = crate::gateway::fetch_gateway_models(url, api_key.as_deref()).await;
            for m in discovered {
                let matches_family = match id {
                    HarnessId::Claude => {
                        m.starts_with("claude")
                            || m.starts_with("opus")
                            || m.starts_with("sonnet")
                            || m.starts_with("haiku")
                    }
                    HarnessId::Codex => {
                        m.starts_with("gpt")
                            || m.starts_with("codex")
                            || m.starts_with("o1")
                            || m.starts_with("o3")
                            || m.starts_with("o4")
                    }
                    HarnessId::Agy => m.starts_with("gemini") || m.starts_with("agy"),
                };
                if matches_family && !models.contains(&m) {
                    models.push(m);
                }
            }
        }
        infos.push(HarnessInfo {
            id,
            title: id.title().to_string(),
            installed: exe.is_some(),
            executable: exe.map(|p| p.to_string_lossy().into_owned()),
            version,
            base_url: profile.base_url.clone(),
            default_model,
            models,
            efforts: efforts_for(id),
        });
    }
    infos
}

fn default_models_for(harness: HarnessId, configured: &str) -> Vec<String> {
    let mut list = vec![configured.to_string()];
    let presets: &[&str] = match harness {
        HarnessId::Claude => &[
            "default",
            "claude-opus-5-6",
            "claude-sonnet-5-5",
            "claude-opus-4-6",
        ],
        HarnessId::Codex => &["default", "gpt-5.4", "gpt-5.3-codex", "o3"],
        HarnessId::Agy => &["default", "gemini-4-neon-high", "gemini-4-carbon-high"],
    };
    for m in presets {
        if !list.iter().any(|x| x == m) {
            list.push((*m).to_string());
        }
    }
    list
}
