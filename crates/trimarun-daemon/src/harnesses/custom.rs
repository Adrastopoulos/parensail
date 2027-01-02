use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_plugins::PluginManager;

use super::driver::{TurnOutcome, TurnRequest};

/// Executes a turn via a pluggable WebAssembly harness driver loaded by `PluginManager`.
pub fn run_plugin_harness_turn(
    plugins: &PluginManager,
    driver_id: &str,
    req: &TurnRequest,
) -> Result<TurnOutcome> {
    let payload = json!({
        "driver": driver_id,
        "cwd": req.cwd.to_string_lossy(),
        "model": req.model,
        "prompt": req.prompt,
        "resume_session_id": req.resume_session_id,
        "aside": req.aside,
    })
    .to_string();

    let raw = plugins.invoke_harness_driver(driver_id, &payload)?;
    let parsed: Value = serde_json::from_str(&raw)
        .map_err(|e| anyhow!("plugin harness `{driver_id}` returned invalid JSON: {e}"))?;

    Ok(TurnOutcome {
        session_id: parsed
            .get("session_id")
            .and_then(Value::as_str)
            .unwrap_or(driver_id)
            .to_string(),
        text: parsed
            .get("text")
            .and_then(Value::as_str)
            .unwrap_or("")
            .to_string(),
        usage: None,
        interrupted: parsed
            .get("interrupted")
            .and_then(Value::as_bool)
            .unwrap_or(false),
    })
}
