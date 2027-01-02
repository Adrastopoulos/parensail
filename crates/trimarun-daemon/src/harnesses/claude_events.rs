use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Result, anyhow};
use serde_json::{Value, json};
use trimarun_protocol::{ApprovalKind, ContextUsage, PermissionMode, TokenUsage, ToolStatus};

use super::claude::{is_strict, write_json_line};
use super::driver::{ApprovalPrompt, ToolEvent, TurnOutcome, TurnRequest, TurnSink};

pub(crate) struct ClaudeSessionState {
    pub session_id: String,
    pub answer: String,
    pub streamed_msg_ids: HashSet<String>,
    pub waiting_steers: HashSet<String>,
    pub tool_titles: HashMap<String, (String, String)>,
    pub total_usage: TokenUsage,
    pub has_usage: bool,
}

fn tool_title(tool: &str, input: &Value) -> String {
    let raw = match tool {
        "Bash" => input
            .get("command")
            .and_then(Value::as_str)
            .map(|c| format!("Run {c}")),
        "Read" => input
            .get("file_path")
            .and_then(Value::as_str)
            .map(|p| format!("Read {p}")),
        "Write" => input
            .get("file_path")
            .and_then(Value::as_str)
            .map(|p| format!("Write {p}")),
        "Edit" => input
            .get("file_path")
            .and_then(Value::as_str)
            .map(|p| format!("Edit {p}")),
        "Grep" | "Glob" => input
            .get("pattern")
            .and_then(Value::as_str)
            .map(|p| format!("Search {p}")),
        _ => None,
    }
    .unwrap_or_else(|| format!("Use {tool}"));
    let clean = raw.split_whitespace().collect::<Vec<_>>().join(" ");
    if clean.len() > 120 {
        format!("{}…", &clean[..119])
    } else {
        clean
    }
}

pub(crate) async fn handle_claude_message(
    msg: &Value,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
    st: &mut ClaudeSessionState,
) -> Result<Option<TurnOutcome>> {
    let msg_type = msg.get("type").and_then(Value::as_str).unwrap_or("");
    match msg_type {
        "system" => handle_system(msg, req, sink, st),
        "control_request" => handle_control_request(msg, req, sink, stdin).await?,
        "stream_event" => handle_stream_event(msg, sink, st),
        "assistant" => handle_assistant(msg, sink, st),
        "user" => handle_user(msg, sink, st),
        "result" => return handle_result(msg, req, sink, st),
        _ => {}
    }
    Ok(None)
}

fn handle_system(
    msg: &Value,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    st: &mut ClaudeSessionState,
) {
    match msg.get("subtype").and_then(Value::as_str).unwrap_or("") {
        "init" => {
            if let Some(sid) = msg.get("session_id").and_then(Value::as_str) {
                let effective = if req.aside {
                    req.resume_session_id
                        .clone()
                        .unwrap_or_else(|| sid.to_string())
                } else {
                    sid.to_string()
                };
                if effective != st.session_id {
                    st.session_id = effective.clone();
                    sink.on_session_id(effective);
                }
            }
        }
        "status" => {
            if msg.get("status").and_then(Value::as_str) == Some("compacting") {
                sink.on_status("Claude Code is compacting context".to_string());
            }
        }
        "api_retry" => sink.on_status("Retrying connection to model".to_string()),
        _ => {}
    }
}

async fn handle_control_request(
    msg: &Value,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    stdin: &mut tokio::process::ChildStdin,
) -> Result<()> {
    let rid = msg.get("request_id").and_then(Value::as_str).unwrap_or("");
    let sub = msg
        .pointer("/request/subtype")
        .and_then(Value::as_str)
        .unwrap_or("");
    if sub == "can_use_tool" {
        let tool_name = msg
            .pointer("/request/tool_name")
            .and_then(Value::as_str)
            .unwrap_or("Tool");
        let input = msg
            .pointer("/request/input")
            .cloned()
            .unwrap_or_else(|| json!({}));
        let allow = if is_strict(req) {
            false
        } else if req.mode == PermissionMode::Auto {
            true
        } else {
            let kind = if tool_name == "Bash" {
                ApprovalKind::Command
            } else if matches!(tool_name, "Write" | "Edit" | "NotebookEdit") {
                ApprovalKind::File
            } else {
                ApprovalKind::Tool
            };
            sink.request_approval(ApprovalPrompt {
                kind,
                tool_name: tool_name.to_string(),
                title: tool_title(tool_name, &input),
                detail: serde_json::to_string_pretty(&input).unwrap_or_default(),
                cwd: Some(req.cwd.to_string_lossy().into_owned()),
            })
            .await
        };
        let response = if allow {
            json!({ "behavior": "allow", "updatedInput": input })
        } else {
            json!({ "behavior": "deny", "message": "The user declined this action." })
        };
        write_json_line(
            stdin,
            &json!({
                "type": "control_response",
                "response": { "subtype": "success", "request_id": rid, "response": response }
            }),
        )
        .await?;
    } else {
        write_json_line(
            stdin,
            &json!({
                "type": "control_response",
                "response": { "subtype": "error", "request_id": rid, "error": format!("Unsupported control request: {sub}") }
            }),
        )
        .await?;
    }
    Ok(())
}

fn handle_stream_event(msg: &Value, sink: &Arc<dyn TurnSink>, st: &mut ClaudeSessionState) {
    if msg.get("parent_tool_use_id").is_some_and(|v| !v.is_null()) {
        return;
    }
    let Some(ev) = msg.get("event") else {
        return;
    };
    match ev.get("type").and_then(Value::as_str) {
        Some("message_start") => {
            if let Some(mid) = ev.pointer("/message/id").and_then(Value::as_str) {
                st.streamed_msg_ids.insert(mid.to_string());
            }
            sink.on_status("Thinking".to_string());
        }
        Some("content_block_start") => {
            if ev.pointer("/content_block/type").and_then(Value::as_str) == Some("text")
                && let Some(t) = ev.pointer("/content_block/text").and_then(Value::as_str)
                && !t.is_empty()
            {
                st.answer.push_str(t);
                sink.on_delta(t.to_string());
            }
        }
        Some("content_block_delta") => {
            if ev.pointer("/delta/type").and_then(Value::as_str) == Some("text_delta")
                && let Some(t) = ev.pointer("/delta/text").and_then(Value::as_str)
                && !t.is_empty()
            {
                st.answer.push_str(t);
                sink.on_delta(t.to_string());
            }
        }
        _ => {}
    }
}

fn handle_assistant(msg: &Value, sink: &Arc<dyn TurnSink>, st: &mut ClaudeSessionState) {
    let main = msg
        .get("parent_tool_use_id")
        .map(Value::is_null)
        .unwrap_or(true);
    let mid = msg
        .pointer("/message/id")
        .and_then(Value::as_str)
        .unwrap_or("");
    let Some(blocks) = msg.pointer("/message/content").and_then(Value::as_array) else {
        return;
    };
    for block in blocks {
        match block.get("type").and_then(Value::as_str) {
            Some("tool_use") => {
                let id = block
                    .get("id")
                    .and_then(Value::as_str)
                    .unwrap_or("")
                    .to_string();
                let name = block
                    .get("name")
                    .and_then(Value::as_str)
                    .unwrap_or("Tool")
                    .to_string();
                let input = block.get("input").cloned().unwrap_or(Value::Null);
                let title = tool_title(&name, &input);
                st.tool_titles
                    .insert(id.clone(), (name.clone(), title.clone()));
                sink.on_tool(ToolEvent {
                    id,
                    name,
                    title,
                    status: ToolStatus::Running,
                    input_summary: serde_json::to_string(&input)
                        .unwrap_or_default()
                        .chars()
                        .take(240)
                        .collect(),
                    output_summary: String::new(),
                });
            }
            Some("text") => {
                if main
                    && !st.streamed_msg_ids.contains(mid)
                    && msg.get("error").is_none()
                    && let Some(t) = block.get("text").and_then(Value::as_str)
                    && !t.is_empty()
                {
                    st.answer.push_str(t);
                    sink.on_delta(t.to_string());
                }
            }
            _ => {}
        }
    }
}

fn handle_user(msg: &Value, sink: &Arc<dyn TurnSink>, st: &mut ClaudeSessionState) {
    let uid = msg.get("uuid").and_then(Value::as_str).unwrap_or("");
    let is_replay = msg
        .get("isReplay")
        .and_then(Value::as_bool)
        .unwrap_or(false);
    if (is_replay || st.waiting_steers.contains(uid)) && st.waiting_steers.remove(uid) {
        sink.on_steer_delivered(uid.to_string());
    }
    let Some(blocks) = msg.pointer("/message/content").and_then(Value::as_array) else {
        return;
    };
    for block in blocks {
        if block.get("type").and_then(Value::as_str) != Some("tool_result") {
            continue;
        }
        let tid = block
            .get("tool_use_id")
            .and_then(Value::as_str)
            .unwrap_or("");
        if let Some((name, title)) = st.tool_titles.remove(tid) {
            let is_err = block
                .get("is_error")
                .and_then(Value::as_bool)
                .unwrap_or(false);
            let text = match block.get("content") {
                Some(Value::String(s)) => s.clone(),
                Some(Value::Array(arr)) => arr
                    .iter()
                    .filter_map(|p| {
                        (p.get("type").and_then(Value::as_str) == Some("text"))
                            .then(|| p.get("text").and_then(Value::as_str))
                            .flatten()
                    })
                    .collect::<Vec<_>>()
                    .join("\n"),
                _ => String::new(),
            };
            sink.on_tool(ToolEvent {
                id: tid.to_string(),
                name,
                title,
                status: if is_err {
                    ToolStatus::Failed
                } else {
                    ToolStatus::Completed
                },
                input_summary: String::new(),
                output_summary: text.chars().take(400).collect(),
            });
        }
    }
}

fn handle_result(
    msg: &Value,
    req: &TurnRequest,
    sink: &Arc<dyn TurnSink>,
    st: &mut ClaudeSessionState,
) -> Result<Option<TurnOutcome>> {
    if let Some(u) = msg.get("usage") {
        let inp = u.get("input_tokens").and_then(Value::as_u64).unwrap_or(0);
        let out = u.get("output_tokens").and_then(Value::as_u64).unwrap_or(0);
        let cr = u
            .get("cache_read_input_tokens")
            .and_then(Value::as_u64)
            .unwrap_or(0);
        let cw = u
            .get("cache_creation_input_tokens")
            .and_then(Value::as_u64)
            .unwrap_or(0);
        st.total_usage.input += inp + cr + cw;
        st.total_usage.output += out;
        st.total_usage.cache_read += cr;
        st.total_usage.cache_write += cw;
        st.has_usage = true;
    }
    if let Some(uids) = msg.get("user_message_uuids").and_then(Value::as_array) {
        for uid in uids.iter().filter_map(Value::as_str) {
            if st.waiting_steers.remove(uid) {
                sink.on_steer_delivered(uid.to_string());
            }
        }
    }
    let subtype = msg
        .get("subtype")
        .and_then(Value::as_str)
        .unwrap_or("error");
    let failed = subtype != "success"
        || msg
            .get("is_error")
            .and_then(Value::as_bool)
            .unwrap_or(false);
    if !failed && !st.waiting_steers.is_empty() {
        return Ok(None);
    }
    if failed {
        let reason = msg
            .get("startup_failure_reason")
            .or_else(|| msg.get("terminal_reason"))
            .or_else(|| msg.get("subtype"))
            .and_then(Value::as_str)
            .unwrap_or("unknown");
        return Err(anyhow!("Claude Code failed ({reason})"));
    }
    if !req.aside
        && let Some(mu) = msg.get("modelUsage").and_then(Value::as_object)
        && let Some(first) = mu.values().next()
        && let Some(limit) = first.get("contextWindow").and_then(Value::as_u64)
        && limit > 0
    {
        sink.on_context(ContextUsage {
            used: st.total_usage.input,
            limit,
        });
    }
    let final_text = msg
        .get("result")
        .and_then(Value::as_str)
        .map(str::to_string)
        .filter(|s| !s.is_empty())
        .unwrap_or_else(|| st.answer.clone());
    if st.session_id.is_empty()
        && let Some(sid) = msg.get("session_id").and_then(Value::as_str)
    {
        st.session_id = sid.to_string();
        sink.on_session_id(st.session_id.clone());
    }
    Ok(Some(TurnOutcome {
        session_id: st.session_id.clone(),
        text: final_text,
        usage: if st.has_usage {
            Some(st.total_usage.clone())
        } else {
            None
        },
        interrupted: false,
    }))
}
