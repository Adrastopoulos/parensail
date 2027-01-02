use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use tokio::io::{AsyncWriteExt, BufReader};
use trimarun_protocol::{ApprovalKind, PermissionMode};
use uuid::Uuid;

use super::driver::{ApprovalPrompt, TurnRequest, TurnSink};

pub(crate) fn is_read_only(req: &TurnRequest) -> bool {
    req.aside || req.mode == PermissionMode::ReadOnly
}

pub(crate) async fn write_jsonrpc(
    stdin: &mut tokio::process::ChildStdin,
    mut msg: Value,
) -> Result<()> {
    msg["jsonrpc"] = json!("2.0");
    let mut line = serde_json::to_string(&msg)?;
    line.push('\n');
    stdin.write_all(line.as_bytes()).await?;
    stdin.flush().await?;
    Ok(())
}

pub(crate) async fn handle_client_method(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    method: &str,
    params: &Value,
) -> std::result::Result<Value, (i64, String)> {
    match method {
        "session/request_permission" => {
            let options = params
                .get("options")
                .and_then(Value::as_array)
                .cloned()
                .unwrap_or_default();
            let tool_name = params
                .pointer("/toolCall/name")
                .and_then(Value::as_str)
                .unwrap_or("Tool")
                .to_string();
            let title = params
                .pointer("/toolCall/title")
                .or_else(|| params.pointer("/toolCall/name"))
                .and_then(Value::as_str)
                .unwrap_or("Agent action")
                .to_string();
            let allow = if is_read_only(req) {
                false
            } else if req.mode == PermissionMode::Auto {
                true
            } else {
                sink.request_approval(ApprovalPrompt {
                    kind: ApprovalKind::Tool,
                    tool_name,
                    title,
                    detail: serde_json::to_string_pretty(params).unwrap_or_default(),
                    cwd: Some(req.cwd.to_string_lossy().into_owned()),
                })
                .await
            };
            let wanted: &[&str] = if allow {
                &["allow_once", "allow_always"]
            } else {
                &["reject_once", "reject_always"]
            };
            let chosen = options
                .iter()
                .find(|o| {
                    o.get("kind")
                        .and_then(Value::as_str)
                        .is_some_and(|k| wanted.contains(&k))
                })
                .or_else(|| if !allow { options.last() } else { None })
                .and_then(|o| o.get("optionId"))
                .and_then(Value::as_str);

            if let Some(opt_id) = chosen {
                Ok(json!({ "outcome": { "outcome": "selected", "optionId": opt_id } }))
            } else {
                Ok(json!({ "outcome": { "outcome": "cancelled" } }))
            }
        }
        "fs/read_text_file" => {
            if req.aside {
                return Err((
                    -32000,
                    "File access is disabled in a side question.".to_string(),
                ));
            }
            let path = params
                .get("path")
                .and_then(Value::as_str)
                .ok_or((-32602, "Missing path".to_string()))?;
            let line = params
                .get("line")
                .and_then(Value::as_u64)
                .map(|n| n as usize);
            let limit = params
                .get("limit")
                .and_then(Value::as_u64)
                .map(|n| n as usize);
            let content = crate::fs::read_workspace_file(&req.cwd, path, line, limit)
                .map_err(|e| (-32002, e.to_string()))?;
            Ok(json!({ "content": content.content }))
        }
        "fs/write_text_file" => {
            if is_read_only(req) {
                return Err((-32000, "Workspace is read-only.".to_string()));
            }
            let path = params
                .get("path")
                .and_then(Value::as_str)
                .ok_or((-32602, "Missing path".to_string()))?;
            let content = params
                .get("content")
                .and_then(Value::as_str)
                .ok_or((-32602, "Missing content".to_string()))?;
            if matches!(req.mode, PermissionMode::Ask | PermissionMode::Symbolic) {
                let allowed = sink
                    .request_approval(ApprovalPrompt {
                        kind: ApprovalKind::File,
                        tool_name: "Write".to_string(),
                        title: format!("Write {path}"),
                        detail: format!("Write {} bytes to {path}", content.len()),
                        cwd: Some(req.cwd.to_string_lossy().into_owned()),
                    })
                    .await;
                if !allowed {
                    return Err((-32000, "The user declined writing this file.".to_string()));
                }
            }
            crate::fs::write_workspace_file(&req.cwd, path, content)
                .map_err(|e| (-32000, e.to_string()))?;
            Ok(json!({}))
        }
        _ => Err((-32601, format!("Unsupported ACP client method: {method}"))),
    }
}

pub(crate) async fn send_rpc_wait(
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    lines: &mut tokio::io::Lines<BufReader<tokio::process::ChildStdout>>,
    method: &str,
    params: Value,
) -> Result<Value> {
    let id = Uuid::new_v4().to_string();
    write_jsonrpc(
        stdin,
        json!({ "id": id, "method": method, "params": params }),
    )
    .await?;

    while let Some(line) = lines.next_line().await? {
        if line.trim().is_empty() {
            continue;
        }
        let Ok(msg) = serde_json::from_str::<Value>(&line) else {
            continue;
        };
        if let (Some(req_id), Some(m)) = (msg.get("id"), msg.get("method").and_then(Value::as_str))
        {
            let p = msg.get("params").cloned().unwrap_or(Value::Null);
            let reply = match handle_client_method(req, sink, m, &p).await {
                Ok(result) => json!({ "id": req_id, "result": result }),
                Err((code, message)) => {
                    json!({ "id": req_id, "error": { "code": code, "message": message } })
                }
            };
            write_jsonrpc(stdin, reply).await?;
            continue;
        }
        if msg.get("id").and_then(Value::as_str) == Some(id.as_str()) && msg.get("method").is_none()
        {
            if let Some(err) = msg.get("error") {
                let err_msg = err
                    .get("message")
                    .and_then(Value::as_str)
                    .unwrap_or("ACP error");
                return Err(anyhow!("ACP `{method}` failed: {err_msg}"));
            }
            return Ok(msg.get("result").cloned().unwrap_or(Value::Null));
        }
    }
    Err(anyhow!("ACP agent exited during `{method}`"))
}
