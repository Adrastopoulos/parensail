use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
use tokio::sync::{mpsc, watch};
use trimarun_protocol::PermissionMode;
use uuid::Uuid;

use super::codex_events::{CodexSessionState, handle_codex_message};
use super::driver::{SteerCommand, TurnOutcome, TurnRequest, TurnSink};
use super::process_group::{spawn_in_process_group, terminate_process_group};

const PROVIDER_NAME: &str = "trimarun";
const TOKEN_ENV: &str = "TRIMARUN_CODEX_TOKEN";

fn toml_value(val: &Value) -> String {
    match val {
        Value::Object(map) => {
            let pairs: Vec<String> = map
                .iter()
                .map(|(k, v)| {
                    format!(
                        "{}={}",
                        toml_value(&Value::String(k.clone())),
                        toml_value(v)
                    )
                })
                .collect();
            format!("{{{}}}", pairs.join(","))
        }
        Value::Array(items) => {
            let elems: Vec<String> = items.iter().map(toml_value).collect();
            format!("[{}]", elems.join(","))
        }
        Value::String(s) => serde_json::to_string(s).unwrap_or_else(|_| "\"\"".to_string()),
        other => other.to_string(),
    }
}

pub(crate) fn is_read_only(req: &TurnRequest) -> bool {
    req.aside || req.mode == PermissionMode::ReadOnly
}

fn build_codex_args(req: &TurnRequest) -> (Vec<String>, HashMap<String, String>) {
    let mut settings: Vec<(&str, Value)> = vec![
        ("check_for_update_on_startup", json!(false)),
        ("features.goals", json!(false)),
        (
            "tools.experimental_request_user_input.enabled",
            json!(false),
        ),
    ];

    let mut env = HashMap::new();
    let codex_home = if req.base_url.is_some() {
        req.agent_home.clone()
    } else {
        req.agent_home.join(".codex")
    };
    env.insert(
        "CODEX_HOME".to_string(),
        codex_home.to_string_lossy().into_owned(),
    );

    let mut args = vec![
        "app-server".to_string(),
        "--listen".to_string(),
        "stdio://".to_string(),
    ];

    if let Some(base_url) = &req.base_url {
        let mut provider = json!({
            "name": "Trimarun",
            "base_url": base_url.trim_end_matches('/'),
            "wire_api": "responses",
            "requires_openai_auth": false,
            "supports_websockets": false
        });
        if let Some(token) = &req.api_key {
            provider["env_key"] = json!(TOKEN_ENV);
            env.insert(TOKEN_ENV.to_string(), token.clone());
            settings.push(("shell_environment_policy.exclude", json!([TOKEN_ENV])));
        }
        settings.push(("model_provider", json!(PROVIDER_NAME)));
        for (k, v) in settings {
            args.push("-c".to_string());
            args.push(format!("{k}={}", toml_value(&v)));
        }
        args.push("-c".to_string());
        args.push(format!(
            "model_providers.{PROVIDER_NAME}={}",
            toml_value(&provider)
        ));
        for (k, v) in [
            ("cli_auth_credentials_store", json!("file")),
            ("analytics.enabled", json!(false)),
            ("feedback.enabled", json!(false)),
            ("features.apps", json!(false)),
            ("features.plugins", json!(false)),
        ] {
            args.push("-c".to_string());
            args.push(format!("{k}={}", toml_value(&v)));
        }
    } else {
        for (k, v) in settings {
            args.push("-c".to_string());
            args.push(format!("{k}={}", toml_value(&v)));
        }
    }

    if is_read_only(req) {
        for (k, v) in [
            ("features.hooks", json!(false)),
            ("web_search", json!("disabled")),
            ("agents.enabled", json!(false)),
        ] {
            args.push("-c".to_string());
            args.push(format!("{k}={}", toml_value(&v)));
        }
    }
    (args, env)
}

fn approval_policy(req: &TurnRequest) -> &'static str {
    if is_read_only(req) || req.mode == PermissionMode::Auto {
        "never"
    } else {
        "on-request"
    }
}

fn sandbox_policy(req: &TurnRequest) -> Value {
    if is_read_only(req) || matches!(req.mode, PermissionMode::Ask | PermissionMode::Symbolic) {
        json!({ "type": "readOnly" })
    } else {
        json!({
            "type": "workspaceWrite",
            "writableRoots": [req.cwd.to_string_lossy()],
            "networkAccess": false
        })
    }
}

pub(crate) async fn write_json_line(
    stdin: &mut tokio::process::ChildStdin,
    msg: &Value,
) -> Result<()> {
    let mut line = serde_json::to_string(msg)?;
    line.push('\n');
    stdin.write_all(line.as_bytes()).await?;
    stdin.flush().await?;
    Ok(())
}

async fn send_request_and_wait(
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    method: &str,
    params: Value,
) -> Result<Value> {
    let req_id = Uuid::new_v4().to_string();
    write_json_line(
        stdin,
        &json!({ "id": req_id, "method": method, "params": params }),
    )
    .await?;

    while let Some(line) = lines.next_line().await? {
        if line.trim().is_empty() {
            continue;
        }
        let Ok(msg) = serde_json::from_str::<Value>(&line) else {
            continue;
        };
        if msg.get("id").and_then(Value::as_str) == Some(req_id.as_str())
            && msg.get("method").is_none()
        {
            if let Some(err) = msg.get("error") {
                let err_msg = err
                    .get("message")
                    .and_then(Value::as_str)
                    .unwrap_or("Codex request failed");
                return Err(anyhow!("Codex `{method}` failed: {err_msg}"));
            }
            return Ok(msg.get("result").cloned().unwrap_or(Value::Null));
        }
    }
    Err(anyhow!("Codex exited while waiting for `{method}`"))
}

pub async fn run_turn(
    req: TurnRequest,
    sink: Arc<dyn TurnSink>,
    mut steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
    mut cancel_rx: watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    let (args, env) = build_codex_args(&req);
    let mut child = spawn_in_process_group(
        &req.executable.to_string_lossy(),
        &args,
        &req.cwd,
        &req.agent_home,
        &env,
    )?;

    let mut stdin = child
        .stdin
        .take()
        .ok_or_else(|| anyhow!("codex stdin unavailable"))?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| anyhow!("codex stdout unavailable"))?;
    let mut lines = BufReader::new(stdout).lines();

    let result = run_codex_session(
        &req,
        &sink,
        &mut stdin,
        &mut lines,
        &mut steer_rx,
        &mut cancel_rx,
    )
    .await;

    terminate_process_group(&mut child).await;
    result
}

async fn run_codex_session(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    steer_rx: &mut mpsc::UnboundedReceiver<SteerCommand>,
    cancel_rx: &mut watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    send_request_and_wait(
        stdin,
        lines,
        "initialize",
        json!({
            "clientInfo": { "name": "trimarun", "title": "Trimarun", "version": "2.0.0" },
            "capabilities": { "experimentalApi": true }
        }),
    )
    .await?;
    write_json_line(stdin, &json!({ "method": "initialized" })).await?;

    let mut thread_opts = json!({
        "cwd": req.cwd.to_string_lossy(),
        "approvalPolicy": approval_policy(req),
        "approvalsReviewer": "user",
        "sandbox": "read-only"
    });
    if req.model != "default" && !req.model.is_empty() {
        thread_opts["model"] = json!(req.model);
    }
    if req.base_url.is_some() {
        thread_opts["modelProvider"] = json!(PROVIDER_NAME);
    }
    if let Some(ref instr) = req.instructions
        && !instr.trim().is_empty()
    {
        thread_opts["developerInstructions"] = json!(instr);
    }

    let opened = if let Some(ref resume_id) = req.resume_session_id {
        let method = if req.aside {
            "thread/fork"
        } else {
            "thread/resume"
        };
        thread_opts["threadId"] = json!(resume_id);
        thread_opts["excludeTurns"] = json!(true);
        if req.aside {
            thread_opts["ephemeral"] = json!(true);
        }
        send_request_and_wait(stdin, lines, method, thread_opts).await?
    } else {
        thread_opts["ephemeral"] = json!(req.aside);
        send_request_and_wait(stdin, lines, "thread/start", thread_opts).await?
    };

    let native_thread_id = opened
        .pointer("/thread/id")
        .and_then(Value::as_str)
        .ok_or_else(|| anyhow!("Codex did not return a thread ID"))?
        .to_string();

    let reported_session_id = if req.aside {
        req.resume_session_id
            .clone()
            .unwrap_or_else(|| native_thread_id.clone())
    } else {
        native_thread_id.clone()
    };
    sink.on_session_id(reported_session_id.clone());

    let mut turn_params = json!({
        "threadId": native_thread_id,
        "input": [{ "type": "text", "text": req.prompt, "text_elements": [] }],
        "cwd": req.cwd.to_string_lossy(),
        "approvalPolicy": approval_policy(req),
        "approvalsReviewer": "user",
        "sandboxPolicy": sandbox_policy(req)
    });
    if req.model != "default" && !req.model.is_empty() {
        turn_params["model"] = json!(req.model);
    }
    if let Some(effort) = req.effort {
        turn_params["effort"] = json!(effort.as_str());
    }
    if req.aside {
        turn_params["environments"] = json!([]);
    }

    let turn_res = send_request_and_wait(stdin, lines, "turn/start", turn_params).await?;
    let mut st = CodexSessionState {
        native_thread_id,
        reported_session_id,
        current_turn_id: turn_res
            .pointer("/turn/id")
            .and_then(Value::as_str)
            .map(str::to_string),
        cwd_str: req.cwd.to_string_lossy().into_owned(),
        answer: String::new(),
        streamed_by_item: HashMap::new(),
        sent_steers: HashSet::new(),
        items_by_id: HashMap::new(),
        last_usage: None,
    };

    loop {
        tokio::select! {
            _ = cancel_rx.changed() => {
                if *cancel_rx.borrow() {
                    if let Some(ref tid) = st.current_turn_id {
                        let _ = write_json_line(stdin, &json!({
                            "id": Uuid::new_v4().to_string(),
                            "method": "turn/interrupt",
                            "params": { "threadId": st.native_thread_id, "turnId": tid }
                        })).await;
                    }
                    let _ = write_json_line(stdin, &json!({
                        "id": Uuid::new_v4().to_string(),
                        "method": "thread/backgroundTerminals/clean",
                        "params": { "threadId": st.native_thread_id }
                    })).await;
                    return Ok(TurnOutcome {
                        session_id: st.reported_session_id,
                        text: st.answer,
                        usage: st.last_usage,
                        interrupted: true,
                    });
                }
            }
            Some(steer) = steer_rx.recv() => {
                if let Some(ref tid) = st.current_turn_id {
                    st.sent_steers.insert(steer.id.clone());
                    let _ = write_json_line(stdin, &json!({
                        "id": Uuid::new_v4().to_string(),
                        "method": "turn/steer",
                        "params": {
                            "threadId": st.native_thread_id,
                            "expectedTurnId": tid,
                            "clientUserMessageId": steer.id,
                            "input": [{ "type": "text", "text": steer.text, "text_elements": [] }]
                        }
                    })).await;
                }
            }
            line_res = lines.next_line() => {
                let Some(line) = line_res? else {
                    return Err(anyhow!("Codex exited before completing the turn"));
                };
                if line.trim().is_empty() {
                    continue;
                }
                let Ok(msg) = serde_json::from_str::<Value>(&line) else {
                    continue;
                };
                if let Some(outcome) = handle_codex_message(&msg, req, sink, stdin, &mut st).await? {
                    return Ok(outcome);
                }
            }
        }
    }
}
