use std::collections::HashMap;
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use anyhow::{Result, anyhow};
use base64::Engine;
use serde::{Deserialize, Serialize};
use tokio::process::Command;
use tokio::sync::Mutex;

use crate::config::expand_tilde;

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct OidcRefreshConfig {
    pub token_url: String,
    pub client_id: String,
    pub client_secret_env: Option<String>,
    pub refresh_token_env: Option<String>,
    pub refresh_token_file: Option<String>,
    #[serde(default)]
    pub scopes: Vec<String>,
    pub header_name: Option<String>,
    pub token_field: Option<String>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct GatewayProfileConfig {
    pub llm_upstream: String,
    pub mcp_upstream: Option<String>,
    pub header_command: Option<Vec<String>>,
    pub oidc: Option<OidcRefreshConfig>,
    #[serde(default)]
    pub static_headers: HashMap<String, String>,
    pub ttl_secs: Option<u64>,
}

impl GatewayProfileConfig {
    pub fn has_dynamic_auth(&self) -> bool {
        self.header_command.as_ref().is_some_and(|c| !c.is_empty())
            || self.oidc.is_some()
            || !self.static_headers.is_empty()
    }
}

#[derive(Debug, Clone)]
struct CachedHeaders {
    headers: Vec<(String, String)>,
    expires_at_secs: u64,
}

fn unix_now_secs() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs()
}

pub fn jwt_exp_secs(header_value: &str) -> Option<u64> {
    let token = header_value
        .trim()
        .strip_prefix("Bearer ")
        .or_else(|| header_value.trim().strip_prefix("bearer "))
        .unwrap_or(header_value.trim());
    let payload_b64 = token.split('.').nth(1)?;
    let decoded = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(payload_b64)
        .or_else(|_| base64::engine::general_purpose::URL_SAFE.decode(payload_b64))
        .ok()?;
    let json: serde_json::Value = serde_json::from_slice(&decoded).ok()?;
    json.get("exp").and_then(serde_json::Value::as_u64)
}

pub fn parse_header_lines(stdout: &str) -> Vec<(String, String)> {
    stdout
        .lines()
        .filter_map(|line| {
            let trimmed = line.trim();
            if trimmed.is_empty() || trimmed.starts_with('#') {
                return None;
            }
            let (name, val) = trimmed.split_once(':')?;
            let name = name.trim();
            let val = val.trim();
            if name.is_empty() || val.is_empty() {
                return None;
            }
            Some((name.to_string(), val.to_string()))
        })
        .collect()
}

pub struct HeaderSource {
    cfg: GatewayProfileConfig,
    http: reqwest::Client,
    cache: Mutex<Option<CachedHeaders>>,
}

impl HeaderSource {
    pub fn new(cfg: GatewayProfileConfig, http: reqwest::Client) -> Self {
        Self {
            cfg,
            http,
            cache: Mutex::new(None),
        }
    }

    pub async fn get_headers(&self, force_refresh: bool) -> Result<Vec<(String, String)>> {
        let mut guard = self.cache.lock().await;
        let now = unix_now_secs();
        if !force_refresh
            && let Some(ref cached) = *guard
            && now < cached.expires_at_secs
        {
            return Ok(cached.headers.clone());
        }

        let mut headers: Vec<(String, String)> = self
            .cfg
            .static_headers
            .iter()
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();

        let mut min_exp: Option<u64> = None;

        if let Some(ref cmd_args) = self.cfg.header_command
            && let Some((prog, args)) = cmd_args.split_first()
        {
            let output = tokio::time::timeout(
                Duration::from_secs(15),
                Command::new(prog).args(args).output(),
            )
            .await
            .map_err(|_| anyhow!("gateway header_command timed out"))??;
            if !output.status.success() {
                let stderr = String::from_utf8_lossy(&output.stderr);
                return Err(anyhow!(
                    "gateway header_command failed (exit {:?}): {}",
                    output.status.code(),
                    stderr.trim()
                ));
            }
            let parsed = parse_header_lines(&String::from_utf8_lossy(&output.stdout));
            for (k, v) in parsed {
                if let Some(exp) = jwt_exp_secs(&v) {
                    min_exp = Some(min_exp.map(|m| m.min(exp)).unwrap_or(exp));
                }
                headers.push((k, v));
            }
        }

        if let Some(ref oidc) = self.cfg.oidc {
            let (k, v, exp) = self.mint_oidc_header(oidc).await?;
            if let Some(e) = exp {
                min_exp = Some(min_exp.map(|m| m.min(e)).unwrap_or(e));
            }
            headers.push((k, v));
        }

        let ttl = self.cfg.ttl_secs.unwrap_or(300);
        let expires_at_secs = match min_exp {
            Some(exp) => exp.saturating_sub(60).max(now + 10),
            None => now + ttl,
        };
        *guard = Some(CachedHeaders {
            headers: headers.clone(),
            expires_at_secs,
        });
        Ok(headers)
    }

    async fn mint_oidc_header(
        &self,
        oidc: &OidcRefreshConfig,
    ) -> Result<(String, String, Option<u64>)> {
        let refresh_token = if let Some(ref env_name) = oidc.refresh_token_env {
            std::env::var(env_name)
                .ok()
                .filter(|s| !s.trim().is_empty())
        } else {
            None
        }
        .or_else(|| {
            oidc.refresh_token_file.as_ref().and_then(|p| {
                std::fs::read_to_string(expand_tilde(p))
                    .ok()
                    .map(|s| s.trim().to_string())
                    .filter(|s| !s.is_empty())
            })
        })
        .ok_or_else(|| anyhow!("OIDC refresh token not found in configured env or file"))?;

        let mut form: Vec<(&str, String)> = vec![
            ("grant_type", "refresh_token".to_string()),
            ("client_id", oidc.client_id.clone()),
            ("refresh_token", refresh_token),
        ];
        if let Some(ref secret_env) = oidc.client_secret_env
            && let Ok(secret) = std::env::var(secret_env)
            && !secret.trim().is_empty()
        {
            form.push(("client_secret", secret.trim().to_string()));
        }
        if !oidc.scopes.is_empty() {
            form.push(("scope", oidc.scopes.join(" ")));
        }

        let resp = self.http.post(&oidc.token_url).form(&form).send().await?;
        if !resp.status().is_success() {
            return Err(anyhow!(
                "OIDC token refresh failed with HTTP {}",
                resp.status().as_u16()
            ));
        }
        let body: serde_json::Value = resp.json().await?;
        let field = oidc.token_field.as_deref().unwrap_or("id_token");
        let token = body
            .get(field)
            .or_else(|| body.get("access_token"))
            .and_then(serde_json::Value::as_str)
            .ok_or_else(|| anyhow!("OIDC response missing `{field}`"))?;
        let header_name = oidc
            .header_name
            .clone()
            .unwrap_or_else(|| "Proxy-Authorization".to_string());
        let header_val = format!("Bearer {token}");
        let exp = jwt_exp_secs(&header_val).or_else(|| {
            body.get("expires_in")
                .and_then(serde_json::Value::as_u64)
                .map(|secs| unix_now_secs() + secs)
        });
        Ok((header_name, header_val, exp))
    }
}

pub async fn fetch_gateway_models(base_url: &str, api_key: Option<&str>) -> Vec<String> {
    let url = format!(
        "{}/v1/models",
        base_url.trim_end_matches('/').trim_end_matches("/v1")
    );
    let Ok(client) = reqwest::Client::builder()
        .timeout(Duration::from_secs(3))
        .build()
    else {
        return Vec::new();
    };
    let mut req = client.get(&url);
    if let Some(key) = api_key {
        req = req.header("Authorization", format!("Bearer {key}"));
    }
    let Ok(resp) = req.send().await else {
        return Vec::new();
    };
    if !resp.status().is_success() {
        return Vec::new();
    }
    let Ok(json) = resp.json::<serde_json::Value>().await else {
        return Vec::new();
    };
    json.get("data")
        .and_then(serde_json::Value::as_array)
        .map(|arr| {
            arr.iter()
                .filter_map(|item| item.get("id").and_then(serde_json::Value::as_str))
                .map(str::to_string)
                .collect()
        })
        .unwrap_or_default()
}
