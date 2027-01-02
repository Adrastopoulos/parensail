use std::collections::HashMap;
use std::sync::Arc;

use agent_client_protocol::schema::ProtocolVersion;
use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use tokio::io::{AsyncBufReadExt, BufReader};
use tokio::sync::{mpsc, watch};
use trimarun_protocol::{ContextUsage, PermissionMode, TokenUsage, ToolStatus};
use uuid::Uuid;

use super::acp_client::{handle_client_method, is_read_only, send_rpc_wait, write_jsonrpc};
use super::driver::{SteerCommand, ToolEvent, TurnOutcome, TurnRequest, TurnSink};
use super::process_group::{spawn_in_process_group, terminate_process_group};

pub async fn run_turn(
    req: TurnRequest,
    sink: Arc<dyn TurnSink>,
    mut steer_rx: mpsc::UnboundedReceiver<SteerCommand>,
    mut cancel_rx: watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    let args = if req.args.is_empty() {
        vec!["acp".to_string()]
    } else {
        req.args.clone()
    };
    let env = HashMap::new();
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
        .ok_or_else(|| anyhow!("ACP agent stdin unavailable"))?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| anyhow!("ACP agent stdout unavailable"))?;
    let mut lines = BufReader::new(stdout).lines();

    let result = run_acp_session(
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

async fn open_acp_session(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    init: &Value,
) -> Result<(Value, String)> {
    let caps = init
        .get("agentCapabilities")
        .cloned()
        .unwrap_or(Value::Null);
    let scaps = caps
        .get("sessionCapabilities")
        .or_else(|| caps.get("session_capabilities"))
        .cloned()
        .unwrap_or(Value::Null);
    let can_fork = scaps.get("fork").is_some_and(|v| !v.is_null());
    let can_resume = scaps.get("resume").is_some_and(|v| !v.is_null());
    let can_load = caps
        .get("loadSession")
        .or_else(|| caps.get("load_session"))
        .and_then(Value::as_bool)
        .unwrap_or(false)
        || scaps.get("load").is_some_and(|v| !v.is_null());

    let cwd_str = req.cwd.to_string_lossy().into_owned();
    if let Some(ref resume_id) = req.resume_session_id {
        if req.aside && can_fork {
            let res = send_rpc_wait(
                req,
                sink,
                stdin,
                lines,
                "session/fork",
                json!({ "sessionId": resume_id, "cwd": cwd_str, "mcpServers": [] }),
            )
            .await?;
            let sid = res
                .get("sessionId")
                .and_then(Value::as_str)
                .unwrap_or(resume_id)
                .to_string();
            return Ok((res, sid));
        }
        if !req.aside && can_resume {
            let res = send_rpc_wait(
                req,
                sink,
                stdin,
                lines,
                "session/resume",
                json!({ "sessionId": resume_id, "cwd": cwd_str, "mcpServers": [] }),
            )
            .await?;
            return Ok((res, resume_id.clone()));
        }
        if !req.aside && can_load {
            let res = send_rpc_wait(
                req,
                sink,
                stdin,
                lines,
                "session/load",
                json!({ "sessionId": resume_id, "cwd": cwd_str, "mcpServers": [] }),
            )
            .await?;
            return Ok((res, resume_id.clone()));
        }
    }

    let res = send_rpc_wait(
        req,
        sink,
        stdin,
        lines,
        "session/new",
        json!({ "cwd": cwd_str, "mcpServers": [] }),
    )
    .await?;
    let sid = res
        .get("sessionId")
        .and_then(Value::as_str)
        .ok_or_else(|| anyhow!("ACP agent returned no sessionId"))?
        .to_string();
    Ok((res, sid))
}

async fn configure_session(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    opened: &Value,
    native_sid: &str,
) {
    if let Some(avail) = opened
        .pointer("/modes/availableModes")
        .and_then(Value::as_array)
    {
        let wanted = if req.aside {
            "plan"
        } else {
            match req.mode {
                PermissionMode::ReadOnly => "plan",
                PermissionMode::Ask | PermissionMode::Symbolic => "default",
                PermissionMode::Workspace => "accept-edits",
                PermissionMode::Auto => "auto",
            }
        };
        let current = opened
            .pointer("/modes/currentModeId")
            .and_then(Value::as_str);
        if current != Some(wanted)
            && avail
                .iter()
                .any(|m| m.get("id").and_then(Value::as_str) == Some(wanted))
        {
            let _ = send_rpc_wait(
                req,
                sink,
                stdin,
                lines,
                "session/set_mode",
                json!({ "sessionId": native_sid, "modeId": wanted }),
            )
            .await;
        }
    }

    if req.model != "default" && !req.model.is_empty() {
        let has_config_model = opened
            .get("configOptions")
            .and_then(Value::as_array)
            .is_some_and(|opts| {
                opts.iter().any(|o| {
                    o.get("id").and_then(Value::as_str) == Some("model")
                        && o.get("options")
                            .and_then(Value::as_array)
                            .is_some_and(|vals| {
                                vals.iter().any(|v| {
                                    v.get("value").and_then(Value::as_str) == Some(&req.model)
                                })
                            })
                })
            });
        if has_config_model {
            let _ = send_rpc_wait(
                req,
                sink,
                stdin,
                lines,
                "session/set_config_option",
                json!({ "sessionId": native_sid, "configId": "model", "value": req.model }),
            )
            .await;
        }
    }
}

async fn run_acp_session(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    steer_rx: &mut mpsc::UnboundedReceiver<SteerCommand>,
    cancel_rx: &mut watch::Receiver<bool>,
) -> Result<TurnOutcome> {
    let proto_v1 = serde_json::to_value(ProtocolVersion::V1)?;
    let ro = is_read_only(req);

    let init = send_rpc_wait(
        req,
        sink,
        stdin,
        lines,
        "initialize",
        json!({
            "protocolVersion": proto_v1,
            "clientInfo": { "name": "trimarun", "title": "Trimarun", "version": "2.0.0" },
            "clientCapabilities": {
                "fs": { "readTextFile": !req.aside, "writeTextFile": !ro },
                "terminal": false
            }
        }),
    )
    .await?;

    let (opened, native_sid) = open_acp_session(req, sink, stdin, lines, &init).await?;
    let reported_sid = if req.aside {
        req.resume_session_id
            .clone()
            .unwrap_or_else(|| native_sid.clone())
    } else {
        native_sid.clone()
    };
    sink.on_session_id(reported_sid.clone());
    configure_session(req, sink, stdin, lines, &opened, &native_sid).await;

    let prompt_text = match &req.instructions {
        Some(instr) if !instr.trim().is_empty() => format!("{instr}\n\n{}", req.prompt),
        _ => req.prompt.clone(),
    };

    let prompt_req_id = Uuid::new_v4().to_string();
    write_jsonrpc(
        stdin,
        json!({
            "id": prompt_req_id,
            "method": "session/prompt",
            "params": {
                "sessionId": native_sid,
                "prompt": [{ "type": "text", "text": prompt_text }]
            }
        }),
    )
    .await?;

    let mut answer = String::new();
    let mut active_tools: HashMap<String, String> = HashMap::new();

    loop {
        tokio::select! {
            _ = cancel_rx.changed() => {
                if *cancel_rx.borrow() {
                    let _ = write_jsonrpc(stdin, json!({
                        "method": "session/cancel",
                        "params": { "sessionId": native_sid }
                    })).await;
                    return Ok(TurnOutcome {
                        session_id: reported_sid,
                        text: answer,
                        usage: None,
                        interrupted: true,
                    });
                }
            }
            Some(_steer) = steer_rx.recv() => {}
            line_res = lines.next_line() => {
                let Some(line) = line_res? else {
                    return Err(anyhow!("ACP agent exited before finishing the turn"));
                };
                if line.trim().is_empty() {
                    continue;
                }
                let Ok(msg) = serde_json::from_str::<Value>(&line) else {
                    continue;
                };
                if let (Some(req_id), Some(method)) = (msg.get("id"), msg.get("method").and_then(Value::as_str)) {
                    let params = msg.get("params").cloned().unwrap_or(Value::Null);
                    let reply = match handle_client_method(req, sink, method, &params).await {
                        Ok(result) => json!({ "id": req_id, "result": result }),
                        Err((code, message)) => json!({ "id": req_id, "error": { "code": code, "message": message } }),
                    };
                    write_jsonrpc(stdin, reply).await?;
                    continue;
                }
                if msg.get("id").and_then(Value::as_str) == Some(prompt_req_id.as_str())
                    && msg.get("method").is_none()
                {
                    if let Some(err) = msg.get("error") {
                        let err_msg = err.get("message").and_then(Value::as_str).unwrap_or("ACP turn failed");
                        return Err(anyhow!("{err_msg}"));
                    }
                    let res = msg.get("result").cloned().unwrap_or(Value::Null);
                    let stop_reason = res.get("stopReason").and_then(Value::as_str).unwrap_or("end_turn");
                    let usage = res.get("usage").map(|u| TokenUsage {
                        input: u.get("inputTokens").and_then(Value::as_u64).unwrap_or(0),
                        output: u.get("outputTokens").and_then(Value::as_u64).unwrap_or(0),
                        cache_read: u.get("cachedReadTokens").and_then(Value::as_u64).unwrap_or(0),
                        cache_write: u.get("cachedWriteTokens").and_then(Value::as_u64).unwrap_or(0),
                    });
                    return Ok(TurnOutcome {
                        session_id: reported_sid,
                        text: answer,
                        usage,
                        interrupted: stop_reason == "cancelled",
                    });
                }
                if msg.get("method").and_then(Value::as_str) == Some("session/update")
                    && let Some(upd) = msg.pointer("/params/update")
                {
                    apply_acp_update(upd, sink, &mut answer, &mut active_tools);
                }
            }
        }
    }
}

fn apply_acp_update(
    upd: &Value,
    sink: &Arc<dyn TurnSink>,
    answer: &mut String,
    active_tools: &mut HashMap<String, String>,
) {
    match upd.get("sessionUpdate").and_then(Value::as_str) {
        Some("agent_message_chunk") => {
            if let Some(text) = upd.pointer("/content/text").and_then(Value::as_str)
                && !text.is_empty()
            {
                answer.push_str(text);
                sink.on_delta(text.to_string());
            }
        }
        Some("agent_thought_chunk") => sink.on_status("Thinking".to_string()),
        Some("tool_call") => {
            let id = upd
                .get("toolCallId")
                .and_then(Value::as_str)
                .unwrap_or("")
                .to_string();
            let title = upd
                .get("title")
                .or_else(|| upd.get("name"))
                .and_then(Value::as_str)
                .unwrap_or("Tool")
                .to_string();
            active_tools.insert(id.clone(), title.clone());
            sink.on_tool(ToolEvent {
                id,
                name: upd
                    .get("name")
                    .and_then(Value::as_str)
                    .unwrap_or("tool")
                    .to_string(),
                title,
                status: ToolStatus::Running,
                input_summary: String::new(),
                output_summary: String::new(),
            });
        }
        Some("tool_call_update") => {
            let id = upd
                .get("toolCallId")
                .and_then(Value::as_str)
                .unwrap_or("")
                .to_string();
            let status_str = upd.get("status").and_then(Value::as_str).unwrap_or("");
            if matches!(status_str, "completed" | "failed") {
                let title = upd
                    .get("title")
                    .and_then(Value::as_str)
                    .map(str::to_string)
                    .or_else(|| active_tools.remove(&id))
                    .unwrap_or_else(|| "Tool".to_string());
                sink.on_tool(ToolEvent {
                    id,
                    name: "tool".to_string(),
                    title,
                    status: if status_str == "failed" {
                        ToolStatus::Failed
                    } else {
                        ToolStatus::Completed
                    },
                    input_summary: String::new(),
                    output_summary: String::new(),
                });
            }
        }
        Some("usage_update") => {
            let used = upd
                .get("used")
                .or_else(|| upd.pointer("/usage/totalTokens"))
                .and_then(Value::as_u64);
            let limit = upd
                .get("size")
                .or_else(|| upd.get("contextWindow"))
                .and_then(Value::as_u64);
            if let (Some(u), Some(l)) = (used, limit)
                && l > 0
            {
                sink.on_context(ContextUsage { used: u, limit: l });
            }
        }
        _ => {}
    }
}
