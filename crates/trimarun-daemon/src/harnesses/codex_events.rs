use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_protocol::{ApprovalKind, ContextUsage, PermissionMode, TokenUsage, ToolStatus};
use uuid::Uuid;

use super::codex::{is_read_only, write_json_line};
use super::driver::{ApprovalPrompt, ToolEvent, TurnOutcome, TurnRequest, TurnSink};

pub(crate) struct CodexSessionState {
    pub native_thread_id: String,
    pub reported_session_id: String,
    pub current_turn_id: Option<String>,
    pub cwd_str: String,
    pub answer: String,
    pub streamed_by_item: HashMap<String, usize>,
    pub sent_steers: HashSet<String>,
    pub items_by_id: HashMap<String, Value>,
    pub last_usage: Option<TokenUsage>,
}

fn item_title(item: &Value, cwd: &str) -> Option<String> {
    let kind = item.get("type")?.as_str()?;
    let raw = match kind {
        "commandExecution" => item.get("command").and_then(Value::as_str)?.to_string(),
        "fileChange" => {
            let changes = item.get("changes").and_then(Value::as_array)?;
            let names: Vec<String> = changes
                .iter()
                .filter_map(|c| c.get("path").and_then(Value::as_str))
                .map(|p| p.strip_prefix(&format!("{cwd}/")).unwrap_or(p).to_string())
                .collect();
            format!("Files: {}", names.join(", "))
        }
        "mcpToolCall" => format!(
            "{}: {}",
            item.get("server").and_then(Value::as_str).unwrap_or("mcp"),
            item.get("tool").and_then(Value::as_str).unwrap_or("tool")
        ),
        "webSearch" => format!(
            "Search: {}",
            item.get("query").and_then(Value::as_str).unwrap_or("")
        ),
        _ => return None,
    };
    let clean = raw.split_whitespace().collect::<Vec<_>>().join(" ");
    if clean.len() > 140 {
        Some(format!("{}…", &clean[..139]))
    } else {
        Some(clean)
    }
}

pub(crate) async fn handle_codex_message(
    msg: &Value,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    st: &mut CodexSessionState,
) -> Result<Option<TurnOutcome>> {
    if let (Some(req_id), Some(method)) = (msg.get("id"), msg.get("method").and_then(Value::as_str))
    {
        handle_server_request(req_id, method, msg.get("params"), req, sink, stdin, st).await?;
        return Ok(None);
    }

    let Some(method) = msg.get("method").and_then(Value::as_str) else {
        return Ok(None);
    };
    let params = msg.get("params").cloned().unwrap_or(Value::Null);
    let msg_thread = params.get("threadId").and_then(Value::as_str);
    if msg_thread.is_some() && msg_thread != Some(st.native_thread_id.as_str()) {
        return Ok(None);
    }

    match method {
        "turn/started" => {
            if let Some(tid) = params.pointer("/turn/id").and_then(Value::as_str) {
                st.current_turn_id = Some(tid.to_string());
            }
        }
        "item/agentMessage/delta" => {
            let item_id = params
                .get("itemId")
                .and_then(Value::as_str)
                .unwrap_or("")
                .to_string();
            if let Some(delta) = params.get("delta").and_then(Value::as_str)
                && !delta.is_empty()
            {
                *st.streamed_by_item.entry(item_id).or_insert(0) += delta.len();
                st.answer.push_str(delta);
                sink.on_delta(delta.to_string());
            }
        }
        "item/started" | "item/completed" => {
            handle_item_event(method == "item/completed", &params, sink, st);
        }
        "thread/tokenUsage/updated" => {
            if let Some(tu) = params.get("tokenUsage")
                && let Some(last) = tu.get("last")
            {
                st.last_usage = Some(TokenUsage {
                    input: last.get("inputTokens").and_then(Value::as_u64).unwrap_or(0),
                    output: last
                        .get("outputTokens")
                        .and_then(Value::as_u64)
                        .unwrap_or(0),
                    cache_read: last
                        .get("cachedInputTokens")
                        .and_then(Value::as_u64)
                        .unwrap_or(0),
                    cache_write: last
                        .get("cacheWriteInputTokens")
                        .and_then(Value::as_u64)
                        .unwrap_or(0),
                });
                if let (Some(used), Some(limit)) = (
                    last.get("totalTokens").and_then(Value::as_u64),
                    tu.get("modelContextWindow").and_then(Value::as_u64),
                ) && limit > 0
                {
                    sink.on_context(ContextUsage { used, limit });
                }
            }
        }
        "turn/completed" => {
            let status = params
                .pointer("/turn/status")
                .and_then(Value::as_str)
                .unwrap_or("completed");
            let _ = write_json_line(
                stdin,
                &json!({
                    "id": Uuid::new_v4().to_string(),
                    "method": "thread/backgroundTerminals/clean",
                    "params": { "threadId": st.native_thread_id }
                }),
            )
            .await;

            return match status {
                "completed" => Ok(Some(TurnOutcome {
                    session_id: st.reported_session_id.clone(),
                    text: st.answer.clone(),
                    usage: st.last_usage.clone(),
                    interrupted: false,
                })),
                "interrupted" => Ok(Some(TurnOutcome {
                    session_id: st.reported_session_id.clone(),
                    text: st.answer.clone(),
                    usage: st.last_usage.clone(),
                    interrupted: true,
                })),
                _ => {
                    let err_msg = params
                        .pointer("/turn/error/message")
                        .and_then(Value::as_str)
                        .unwrap_or("Codex failed to complete the turn");
                    Err(anyhow!("{err_msg}"))
                }
            };
        }
        _ => {}
    }
    Ok(None)
}

async fn handle_server_request(
    req_id: &Value,
    method: &str,
    params_opt: Option<&Value>,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    st: &CodexSessionState,
) -> Result<()> {
    let params = params_opt.cloned().unwrap_or(Value::Null);
    let reply = match method {
        "item/commandExecution/requestApproval" | "item/fileChange/requestApproval" => {
            let allow = if is_read_only(req) {
                false
            } else if req.mode == PermissionMode::Auto {
                true
            } else {
                let item_id = params.get("itemId").and_then(Value::as_str).unwrap_or("");
                let item = st.items_by_id.get(item_id);
                let is_cmd = method == "item/commandExecution/requestApproval";
                let title = if is_cmd {
                    params
                        .get("command")
                        .and_then(Value::as_str)
                        .map(|c| format!("Run command: {c}"))
                        .unwrap_or_else(|| "Run shell command".to_string())
                } else {
                    item.and_then(|it| item_title(it, &st.cwd_str))
                        .unwrap_or_else(|| "Apply file changes".to_string())
                };
                sink.request_approval(ApprovalPrompt {
                    kind: if is_cmd {
                        ApprovalKind::Command
                    } else {
                        ApprovalKind::File
                    },
                    tool_name: if is_cmd {
                        "Bash".to_string()
                    } else {
                        "Edit".to_string()
                    },
                    title,
                    detail: serde_json::to_string_pretty(&params).unwrap_or_default(),
                    cwd: params
                        .get("cwd")
                        .and_then(Value::as_str)
                        .map(str::to_string),
                })
                .await
            };
            json!({ "id": req_id, "result": { "decision": if allow { "accept" } else { "decline" } } })
        }
        "item/permissions/requestApproval" => {
            json!({ "id": req_id, "result": { "permissions": {}, "scope": "turn" } })
        }
        "item/tool/requestUserInput" => json!({ "id": req_id, "result": { "answers": {} } }),
        "mcpServer/elicitation/request" => {
            json!({ "id": req_id, "result": { "action": "decline", "content": null, "_meta": null } })
        }
        _ => {
            json!({ "id": req_id, "error": { "code": -32601, "message": "Unsupported request" } })
        }
    };
    write_json_line(stdin, &reply).await
}

fn handle_item_event(
    ended: bool,
    params: &Value,
    sink: &Arc<dyn TurnSink>,
    st: &mut CodexSessionState,
) {
    let Some(item) = params.get("item") else {
        return;
    };
    let item_id = item
        .get("id")
        .and_then(Value::as_str)
        .unwrap_or("")
        .to_string();
    let item_type = item.get("type").and_then(Value::as_str).unwrap_or("");
    st.items_by_id.insert(item_id.clone(), item.clone());

    match item_type {
        "userMessage" => {
            if let Some(cid) = item.get("clientId").and_then(Value::as_str)
                && st.sent_steers.remove(cid)
            {
                sink.on_steer_delivered(cid.to_string());
            }
        }
        "agentMessage" => {
            if ended && let Some(full) = item.get("text").and_then(Value::as_str) {
                let already = st.streamed_by_item.get(&item_id).copied().unwrap_or(0);
                if full.len() > already {
                    let tail = &full[already..];
                    st.answer.push_str(tail);
                    sink.on_delta(tail.to_string());
                }
            }
        }
        "reasoning" if !ended => sink.on_status("Codex is thinking".to_string()),
        "contextCompaction" if !ended => sink.on_status("Codex is compacting context".to_string()),
        _ => {
            if let Some(title) = item_title(item, &st.cwd_str) {
                let status = if !ended {
                    ToolStatus::Running
                } else {
                    match item.get("status").and_then(Value::as_str) {
                        Some("declined") => ToolStatus::Declined,
                        Some("failed") => ToolStatus::Failed,
                        _ => ToolStatus::Completed,
                    }
                };
                let out = item
                    .get("aggregatedOutput")
                    .and_then(Value::as_str)
                    .unwrap_or("")
                    .trim()
                    .chars()
                    .take(400)
                    .collect();
                sink.on_tool(ToolEvent {
                    id: item_id,
                    name: item_type.to_string(),
                    title,
                    status,
                    input_summary: String::new(),
                    output_summary: out,
                });
            }
        }
    }
}
